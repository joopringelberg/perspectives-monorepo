const assert = require('node:assert/strict');
const { test } = require('node:test');
const { processTransaction } = require('../dist/transaction/processor.js');
const pdrCheckpoint = require('./fixtures/pdr-property-checkpoint.json');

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
  const state = {
    committed: [],
    resourceVersions: new Map(),
    propertyValues: new Map(),
    processedMessages: new Set(),
    failOnId,
    rolledBack: false,
  };
  const db = {
    async transaction(work) {
      const pending = [];
      const pendingVersions = new Map();
      const pendingPropertyValues = new Map();
      const pendingProcessedMessages = new Set();
      const transactionDb = {
        async getResourceVersion(resourceKey) {
          return pendingVersions.get(resourceKey) ?? state.resourceVersions.get(resourceKey) ?? null;
        },
        async setResourceVersion(resourceKey, version) {
          pendingVersions.set(resourceKey, version);
        },
        async getPropertyValues(resourceKey) {
          if (pendingPropertyValues.has(resourceKey)) {
            return pendingPropertyValues.get(resourceKey);
          }
          return state.propertyValues.get(resourceKey) ?? null;
        },
        async setPropertyValues(resourceKey, values) {
          pendingPropertyValues.set(resourceKey, [...values]);
        },
        async hasProcessedMessage(messageId) {
          return pendingProcessedMessages.has(messageId) ||
            state.processedMessages.has(messageId);
        },
        async markMessageProcessed(messageId) {
          pendingProcessedMessages.add(messageId);
        },
        async updateRow(table, id, data) {
          if (id === state.failOnId) throw new Error('simulated SQL failure');
          pending.push({ table, id, data });
        },
        async deleteRow(table, id) {
          pending.push({ table, id, operation: 'delete' });
        },
      };
      try {
        const result = await work(transactionDb);
        state.committed.push(...pending);
        for (const [resourceKey, version] of pendingVersions) {
          state.resourceVersions.set(resourceKey, version);
        }
        for (const [resourceKey, values] of pendingPropertyValues) {
          state.propertyValues.set(resourceKey, values);
        }
        for (const messageId of pendingProcessedMessages) {
          state.processedMessages.add(messageId);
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

test('projects checkpoint state and applies later remove and add operations', async () => {
  const { db, state } = transactionalDatabase();
  const key = JSON.stringify([universeEpoch, 'role-1$name']);

  await processTransaction(transaction([pdrCheckpoint]), db, options);
  assert.deepEqual(state.propertyValues.get(key), ['value-1']);
  assert.deepEqual(state.committed[0].data, { name: 'value-1' });

  await processTransaction(
    transaction([
      propertyDelta('role-1', 2, {
        deltaType: 'RemoveProperty',
        values: ['value-1'],
      }),
    ]),
    db,
    options,
  );
  assert.deepEqual(state.propertyValues.get(key), []);
  assert.deepEqual(state.committed[1].data, { name: null });

  await processTransaction(
    transaction([
      propertyDelta('role-1', 3, {
        deltaType: 'AddProperty',
        values: ['after-checkpoint'],
      }),
    ]),
    db,
    options,
  );
  assert.deepEqual(state.propertyValues.get(key), ['after-checkpoint']);
  assert.deepEqual(state.committed[2].data, { name: 'after-checkpoint' });
});

test('rejects a multi-valued property mapped to one SQL column atomically', async () => {
  const { db, state } = transactionalDatabase();

  await assert.rejects(
    processTransaction(
      transaction([
        propertyDelta('role-1', 1, {
          deltaType: 'SetProperty',
          values: ['first', 'second'],
        }),
      ]),
      db,
      options,
    ),
    /Cannot project multi-valued property/,
  );

  assert.equal(state.rolledBack, true);
  assert.deepEqual(state.committed, []);
  assert.equal(state.resourceVersions.size, 0);
  assert.equal(state.propertyValues.size, 0);
});

test('projects RetractRoleInstance as a role deletion', async () => {
  const { db, state } = transactionalDatabase();
  const retract = {
    deltaFormatVersion: 5,
    minReaderVersion: 5,
    deltaFamily: 'UniverseRoleDelta',
    universeEpoch,
    causal: {
      epoch: causalEpoch,
      dot: {
        actor: JSON.stringify(['author', 'installation']),
        counter: 1,
      },
      context: [],
    },
    subject: 'model://example#Model$User',
    subjectKind: 'ENR',
    resourceKey: 'role-1',
    resourceVersion: 1,
    id: 'context-1',
    contextType: 'model://example#Model',
    roleType,
    roleInstance: 'role-1',
    authorizedRole: 'model://example#Model$ContextRole',
    deltaType: 'RetractRoleInstance',
  };

  await processTransaction(transaction([retract]), db, options);

  assert.deepEqual(state.committed, [
    { table: 'roles', id: 'role-1', operation: 'delete' },
  ]);
});

test('redelivery after commit is idempotent across processor restart', async () => {
  const { db, state } = transactionalDatabase();
  const delivery = transaction([propertyDelta('role-1', 1)]);
  const messageId = 'a'.repeat(64);

  await processTransaction(delivery, db, options, messageId);
  const committedProjection = structuredClone(state.committed);
  const committedVersion = new Map(state.resourceVersions);

  await processTransaction(delivery, db, options, messageId);

  assert.deepEqual(state.committed, committedProjection);
  assert.deepEqual(state.resourceVersions, committedVersion);
  assert.equal(state.processedMessages.size, 1);
});

test('a failed SQL transaction does not mark its message processed and can retry', async () => {
  const { db, state } = transactionalDatabase('role-1');
  const delivery = transaction([propertyDelta('role-1', 1)]);
  const messageId = 'b'.repeat(64);

  await assert.rejects(
    processTransaction(delivery, db, options, messageId),
    /simulated SQL failure/,
  );
  assert.equal(state.processedMessages.size, 0);

  state.failOnId = null;
  await processTransaction(delivery, db, options, messageId);

  assert.equal(state.processedMessages.size, 1);
  assert.equal(state.committed.length, 1);
});
