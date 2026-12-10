const assert = require('node:assert/strict');
const { test } = require('node:test');
const { parseDelta } = require('../dist/transaction/deltaParser.js');
const pdrCheckpoint = require('./fixtures/pdr-property-checkpoint.json');

const universeEpoch = 'perspectives-universe-2';
const causalEpoch = 'perspectives-causal-1';

function parseFixture(delta, expectedUniverseEpoch = universeEpoch) {
  return parseDelta(
    JSON.stringify(delta),
    expectedUniverseEpoch,
    causalEpoch,
    'author',
  );
}

function propertyDelta(overrides = {}) {
  return {
    deltaFormatVersion: 5,
    minReaderVersion: 5,
    deltaFamily: 'RolePropertyDelta',
    universeEpoch,
    causal: {
      epoch: causalEpoch,
      dot: { actor: JSON.stringify(['author', 'installation']), counter: 1 },
      context: [],
    },
    subject: 'model://example#Model$User@7.0',
    subjectKind: 'ENR',
    resourceKey: 'role-id$property-id',
    resourceVersion: 1,
    id: 'role-id',
    roleType: 'model://example#Model$Role@7.0',
    property: 'model://example#Model$Role$Name@7.0',
    values: ['Alice'],
    deltaType: 'SetProperty',
    provenance: {
      subjectInstance: 'user-id',
      subjectInstanceType: 'model://example#Model$User@7.0',
      evaluationContext: 'context-id',
      evaluationContextType: 'model://example#Model@7.0',
      objectInstance: 'role-id',
      objectInstanceType: 'model://example#Model$Role@7.0',
    },
    ...overrides,
  };
}

test('parses modern deltas, strips type revisions, and retains ignored provenance', () => {
  const parsed = parseFixture(propertyDelta());

  assert.equal(parsed.kind, 'RolePropertyDelta');
  assert.equal(parsed.delta.roleType, 'model://example#Model$Role');
  assert.equal(parsed.delta.property, 'model://example#Model$Role$Name');
  assert.equal(parsed.delta.provenance.subjectInstanceType, 'model://example#Model$User');
});

test('accepts a future format when its minimum reader version is supported', () => {
  const parsed = parseFixture(
    propertyDelta({ deltaFormatVersion: 6, minReaderVersion: 5 }),
  );

  assert.equal(parsed.kind, 'RolePropertyDelta');
});

test('parses each declared current delta family', () => {
  const common = {
    deltaFormatVersion: 5,
    minReaderVersion: 5,
    universeEpoch,
    subject: 'model://example#Model$User@7.0',
    subjectKind: 'ENR',
    resourceKey: 'resource-key',
    resourceVersion: 1,
  };
  const causal = {
    epoch: 'perspectives-causal-1',
    dot: { actor: JSON.stringify(['author', 'installation']), counter: 1 },
    context: [],
  };
  const deltas = [
    {
      ...common,
      deltaFamily: 'UniverseContextDelta',
      id: 'context-id',
      contextType: 'model://example#Model@7.0',
      deltaType: 'ConstructEmptyContext',
    },
    {
      ...common,
      deltaFamily: 'UniverseRoleDelta',
      causal,
      id: 'context-id',
      contextType: 'model://example#Model@7.0',
      roleType: 'model://example#Model$Role@7.0',
      roleInstance: 'role-id',
      authorizedRole: null,
      deltaType: 'ConstructEmptyRole',
    },
    {
      ...common,
      deltaFamily: 'UniverseRoleDelta',
      causal,
      id: 'context-id',
      contextType: 'model://example#Model@7.0',
      roleType: 'model://example#Model$Role@7.0',
      roleInstance: 'role-id',
      authorizedRole: 'model://example#Model$ContextRole@7.0',
      deltaType: 'RetractRoleInstance',
    },
    {
      ...common,
      deltaFamily: 'ContextDelta',
      causal,
      contextInstance: 'context-id',
      contextType: 'model://example#Model@7.0',
      roleType: 'model://example#Model$Role@7.0',
      roleInstance: 'role-id',
      destinationContext: null,
      destinationContextType: null,
      deltaType: 'AddRoleInstancesToContext',
    },
    {
      ...common,
      deltaFamily: 'RoleBindingDelta',
      causal,
      filled: 'role-id',
      filledType: 'model://example#Model$Role@7.0',
      filler: 'filler-id',
      fillerType: 'model://example#Model$User@7.0',
      oldFiller: null,
      oldFillerType: null,
      deltaType: 'SetFirstBinding',
    },
  ];

  assert.deepEqual(
    deltas.map((delta) =>
      parseFixture(delta)?.kind,
    ),
    [
      'UniverseContextDelta',
      'UniverseRoleDelta',
      'UniverseRoleDelta',
      'ContextDelta',
      'RoleBindingDelta',
    ],
  );
});

test('rejects unknown delta families, unsupported reader requirements, and other epochs', () => {
  assert.equal(
    parseFixture(propertyDelta({ deltaFamily: 'UnknownDelta' })),
    null,
  );
  assert.equal(
    parseFixture(propertyDelta({ minReaderVersion: 6 })),
    null,
  );
  assert.equal(
    parseFixture(propertyDelta({ minReaderVersion: undefined })),
    null,
  );
  assert.equal(
    parseFixture(propertyDelta({ universeEpoch: 'old-universe' })),
    null,
  );
  assert.equal(
    parseFixture(
      propertyDelta({
        causal: {
          epoch: 'old-causal-epoch',
          dot: { actor: JSON.stringify(['author', 'installation']), counter: 1 },
          context: [],
        },
      }),
    ),
    null,
  );
  assert.equal(
    parseDelta(
      JSON.stringify(propertyDelta()),
      universeEpoch,
      causalEpoch,
      'different-author',
    ),
    null,
  );
});

test('accepts a format 3 property checkpoint with its family marker', () => {
  assert.equal(parseFixture(pdrCheckpoint).kind, 'RolePropertyDelta');
});

test('rejects unmarked legacy deltas and malformed checkpoints', () => {
  assert.equal(
    parseFixture(propertyDelta({ deltaFormatVersion: 4 })),
    null,
  );
  assert.equal(
    parseFixture(propertyDelta({ deltaFormatVersion: 3 })),
    null,
  );
  assert.equal(
    parseFixture(
      propertyDelta({
        deltaFormatVersion: 3,
        historyCheckpoint: { beforeValues: [], winner: {} },
      }),
    ),
    null,
  );
  assert.equal(
    parseFixture(propertyDelta({ deltaType: 'UnknownPropertyOperation' })),
    null,
  );
  assert.equal(
    parseFixture(propertyDelta({ values: ['valid', 42] })),
    null,
  );
  assert.equal(
    parseFixture({
      ...propertyDelta(),
      deltaFamily: 'ContextDelta',
      contextInstance: 'context-id',
      contextType: 'model://example#Model@7.0',
      roleInstance: 'role-id',
      destinationContext: null,
      destinationContextType: null,
      deltaType: 'MoveRoleInstancesToAnotherContext',
    }),
    null,
  );
});
