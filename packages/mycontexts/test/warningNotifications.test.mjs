import test from 'node:test';
import assert from 'node:assert/strict';
import { summarizeProvenanceWarnings } from '../src/warningNotifications.ts';

const summary = 'See the ARC editor for provenance warnings.';

test('groups every provenance warning type without changing other warnings or the input', () => {
  const ordinary = { message: '(ExternalFunctionError) Failed', error: 'Details' };
  const restoration = { message: 'Restored', error: '', externalRoleId: 'external-id', contextName: 'Context' };
  const provenance = [
    'PropertyProvenanceUnverifiable',
    'PropertyProvenanceBindingUnverifiable',
    'PropertyProvenanceInstallationContext',
    'PropertyProvenanceIndexedContext',
    'CalculatedRoleAuthorityUnverifiable',
  ].map(code => Object.freeze({ message: `(${code}) Detailed diagnostic`, error: 'Diagnostic details' }));
  const warnings = Object.freeze([ordinary, provenance[0], restoration, ...provenance.slice(1)]);

  assert.deepEqual(summarizeProvenanceWarnings(warnings, summary), [
    ordinary, { message: summary, error: '' }, restoration,
  ]);
  assert.equal(warnings.length, 7);
  assert.equal(provenance[0].error, 'Diagnostic details');
});

test('leaves non-provenance warnings and restoration links intact', () => {
  const warnings = [
    { message: '(PropertySynchronizationIncomplete) Details', error: 'Details' },
    { message: '(PeerPerspectiveOnIndexedRootContext) Details', error: '' },
    { message: 'An error mentioning (CalculatedRoleAuthorityUnverifiable)', error: 'Details' },
    { message: '(CalculatedRoleAuthorityUnverifiable) Restored', error: '', externalRoleId: 'external-id' },
  ];

  assert.deepEqual(summarizeProvenanceWarnings(warnings, summary), warnings);
  assert.deepEqual(summarizeProvenanceWarnings([], summary), []);
});

test('reports provenance again in a later batch rather than hiding future problems', () => {
  const warnings = [{ message: '(CalculatedRoleAuthorityUnverifiable) Details', error: '' }];
  const expected = [{ message: summary, error: '' }];

  assert.deepEqual(summarizeProvenanceWarnings(warnings, summary), expected);
  assert.deepEqual(summarizeProvenanceWarnings(warnings, summary), expected);
});
