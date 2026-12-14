import assert from "node:assert/strict";
import { test } from "node:test";

globalThis.self ??= globalThis;
const { identitySafetyErrors } = await import("../output/Perspectives.Sidecar.IdentitySafety/index.js");
const { emptyStableIdMapping } = await import("../output/Perspectives.Sidecar.StableIdMapping/index.js");
const { Just, Nothing } = await import("../output/Data.Maybe/index.js");

const current = (previous, changes = {}) => ({
  contexts: previous.contextKeys,
  roles: previous.roleKeys,
  properties: previous.propertyKeys,
  views: previous.viewKeys,
  states: previous.stateKeys,
  actions: previous.actionKeys,
  contextIndividualKeys: previous.contextIndividualKeys,
  roleIndividualKeys: previous.roleIndividualKeys,
  ...changes,
});
const role = (fqn, declarationKind = Nothing.value) => ({
  fqn, roleKind: Nothing.value, declarationKind,
});

test("unchanged declarations and legacy unknown role kinds remain accepted", () => {
  const name = "model://example.org#Model$Role";
  const previous = { ...emptyStableIdMapping, roleKeys: { [name]: role(name) }, roleCuids: { [name]: "old" } };
  assert.deepEqual(identitySafetyErrors(current(previous))(previous), []);
  const next = current(previous, { roles: { [name]: role(name, Just.create("enumerated")) } });
  assert.deepEqual(identitySafetyErrors(next)(previous), []);
});

test("a removed enumerated role is rejected instead of mapping to an existing calculated role", () => {
  const old = "model://example.org#Model$Regisseur";
  const existing = "model://example.org#Model$DeelnemersMetOntzegging";
  const added = "model://example.org#Model$Groepswerker";
  const previous = {
    ...emptyStableIdMapping,
    roleKeys: { [old]: role(old), [existing]: role(existing) },
    roleCuids: { [old]: "old-id", [existing]: "existing-id" },
  };
  const errors = identitySafetyErrors(current(previous, { roles: { [existing]: role(existing), [added]: role(added) } }))(previous);
  assert.equal(errors.length, 1);
  assert.match(errors[0], /Regisseur/);
  assert.match(errors[0], /Groepswerker/);
  assert.doesNotMatch(errors[0], /DeelnemersMetOntzegging/);
});

for (const [kind, keys, field, cuids] of [
  ["context", "contextKeys", "contexts", "contextCuids"],
  ["role", "roleKeys", "roles", "roleCuids"],
  ["property", "propertyKeys", "properties", "propertyCuids"],
  ["view", "viewKeys", "views", "viewCuids"],
  ["state", "stateKeys", "states", "stateCuids"],
  ["action", "actionKeys", "actions", "actionCuids"],
]) {
  test(`allows ordinary ${kind} deletion but rejects a simultaneous addition`, () => {
    const previous = { ...emptyStableIdMapping, [keys]: { old: {} }, [cuids]: { old: "id" } };
    const deletion = identitySafetyErrors(current(previous, { [field]: {} }))(previous);
    assert.deepEqual(deletion, []);

    const errors = identitySafetyErrors(current(previous, { [field]: { fresh: {} } }))(previous);
    assert.ok(errors.some(e => e.includes(`${kind} identity: old disappeared`)));
    assert.ok(errors.some(e => e.includes("fresh")));
  });

  test(`rejects ${kind} historical name reuse`, () => {
    const previous = { ...emptyStableIdMapping, [keys]: { old: {} }, [cuids]: { old: "id", historic: "other" } };
    const errors = identitySafetyErrors(current(previous, { [field]: { historic: {} } }))(previous);
    assert.ok(errors.some(e => e.includes(`${kind} identity: historic reuses`)));
  });
}

test("does not infer legacy canonical keys from CUID entries", () => {
  const previous = { ...emptyStableIdMapping, actionCuids: { historical: "id" } };
  const errors = identitySafetyErrors(current(previous, { actions: { fresh: {} } }))(previous);
  assert.ok(errors.some(e => e.includes("no canonical snapshots")));
});

test("allows indexed-name deletion and rejects indexed-name changes and known role-kind changes", () => {
  const name = "model://example.org#Model$Role";
  const previous = {
    ...emptyStableIdMapping,
    roleKeys: { [name]: role(name, Just.create("enumerated")) },
    roleIndividualKeys: { [name]: { name: "Old" } },
  };
  const next = current(previous, {
    roles: { [name]: role(name, Just.create("calculated")) },
    roleIndividualKeys: { [name]: { name: "New" } },
  });
  const errors = identitySafetyErrors(next)(previous);
  assert.ok(errors.some(e => e.includes("changed role or declaration kind")));

  const deletion = current(previous, { roleIndividualKeys: {} });
  assert.deepEqual(identitySafetyErrors(deletion)(previous), []);
});
