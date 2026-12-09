const assert = require('node:assert/strict');
const { test } = require('node:test');
const { processTransaction } = require('../dist/transaction/processor.js');

const universeEpoch = 'perspectives-universe-2';
const causalEpoch = 'perspectives-causal-1';
const roleType = 'model://example#Model$Role';
const propertyType = 'model://example#Model$Role$Name';

function propertyDelta(id, resourceVersion, overrides = {}) {
  return {
    deltaFormatVersion: 5,
    minReaderVersion: 5,
    deltaFamily: 'RolePropertyDelta',
    universeEpoch,
    causal: {
      epoch: causalEpoch,
      dot: {
        actor: JSON.stringify(['author', 'installation']),
        counter: resourceVersion,
      },
      context: [],
    },
    subject: 'model://example#Model$User',
    subjectKind: 'ENR',
    resourceKey: `${id}$name`,
    resourceVersion,
    id,
    roleType: `${roleType}@7.0`,
    property: `${propertyType}@7.0`,
    values: [`value-${resourceVersion}`],
    deltaType: 'SetProperty',
    ...overrides,
  };
}

function transaction(deltas) {
  return {
    author: 'author',
    timeStamp: '2026-12-09T00:00:00.000Z',
    publicKeys: {},
    deltas: deltas.map((delta) => ({
      author: 'author',
      encryptedDelta: JSON.stringify(delta),
      signature: null,
    })),
  };
}

function transactionalDatabase(failOnId) {
  const state = { committed: [], resourceVersions: new Map(), rolledBack: false };
  const db = {
    async transaction(work) {
      const pending = [];
      const pendingVersions = new Map();
      const transactionDb = {
        async getResourceVersion(resourceKey) {
          return pendingVersions.get(resourceKey) ?? state.resourceVersions.get(resourceKey) ?? null;
        },
        async setResourceVersion(resourceKey, version) {
          pendingVersions.set(resourceKey, version);
        },
        async updateRow(table, id, data) {
          if (id === failOnId) throw new Error('simulated SQL failure');
          pending.push({ table, id, data });
        },
      };
      try {
        const result = await work(transactionDb);
        state.committed.push(...pending);
        for (const [resourceKey, version] of pendingVersions) {
          state.resourceVersions.set(resourceKey, version);
        }
        return result;
      } catch (error) {
        state.rolledBack = true;
        throw error;
      }
    },
  };
  return { db, state };
}

const options = {
  verifySignatures: false,
  tables: [
    {
      name: 'roles',
      roleType,
      columns: [{ name: 'name', type: 'text', propertyType }],
    },
  ],
  nameMap: {},
  universeEpoch,
  causalEpoch,
};

test('commits projection writes after the complete message succeeds', async () => {
  const { db, state } = transactionalDatabase();

  await processTransaction(transaction([propertyDelta('role-1', 1)]), db, options);

  assert.equal(state.rolledBack, false);
  assert.equal(state.committed.length, 1);
  assert.equal(state.committed[0].id, 'role-1');
  assert.equal(
    state.resourceVersions.get(JSON.stringify([universeEpoch, 'role-1$name'])),
    1,
  );
});

test('skips redelivered and stale resource versions', async () => {
  const { db, state } = transactionalDatabase();
  const latest = transaction([propertyDelta('role-1', 2)]);

  await processTransaction(latest, db, options);
  await processTransaction(latest, db, options);
  await processTransaction(
    transaction([propertyDelta('role-1', 1)]),
    db,
    options,
  );

  assert.equal(state.committed.length, 1);
  assert.equal(
    state.resourceVersions.get(JSON.stringify([universeEpoch, 'role-1$name'])),
    2,
  );
});

test('tracks resource versions separately for each universe epoch', async () => {
  const { db, state } = transactionalDatabase();
  await processTransaction(
    transaction([propertyDelta('role-1', 2)]),
    db,
    options,
  );
  const nextUniverseOptions = {
    ...options,
    universeEpoch: 'perspectives-universe-3',
  };
  await processTransaction(
    transaction([
      propertyDelta('role-1', 1, {
        universeEpoch: 'perspectives-universe-3',
      }),
    ]),
    db,
    nextUniverseOptions,
  );

  assert.equal(state.committed.length, 2);
  assert.equal(
    state.resourceVersions.get(
      JSON.stringify(['perspectives-universe-3', 'role-1$name']),
    ),
    1,
  );
});

test('propagates SQL errors so the complete message can be rolled back', async () => {
  const { db, state } = transactionalDatabase('role-2');

  await assert.rejects(
    processTransaction(
      transaction([propertyDelta('role-1', 1), propertyDelta('role-2', 2)]),
      db,
      options,
    ),
    /simulated SQL failure/,
  );

  assert.equal(state.rolledBack, true);
  assert.deepEqual(state.committed, []);
  assert.equal(state.resourceVersions.size, 0);
});
