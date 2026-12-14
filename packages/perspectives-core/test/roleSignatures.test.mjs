import assert from "node:assert/strict";
import { test } from "node:test";

globalThis.self ??= globalThis;
const D = await import("../output/Perspectives.DomeinFile/index.js");
const E = await import("../output/Perspectives.Representation.EnumeratedRole/index.js");
const C = await import("../output/Perspectives.Representation.CalculatedRole/index.js");
const T = await import("../output/Perspectives.Representation.TypeIdentifiers/index.js");
const A = await import("../output/Perspectives.Representation.ADT/index.js");
const M = await import("../output/Data.Maybe/index.js");
const U = await import("../output/Perspectives.Sidecar.UniqueTypeNames/index.js");
const S = await import("../output/Perspectives.Sidecar.StableIdMapping/index.js");

const context = "model://example.org#Model$Kamer";
const roleName = name => `${context}$${name}`;
const roleInContext = name => ({ context, role: roleName(name) });

function role(name, binding, aspects = []) {
  const fqn = roleName(name);
  return {
    ...E.defaultEnumeratedRole(fqn)(name)(T.UserRole.value)(context)({ line: 1, column: 1 }),
    binding,
    roleAspects: aspects.map(roleInContext),
  };
}

function snapshots(roles) {
  return U.extractKeysFromDfr({
    ...D.defaultDomeinFileRecord,
    enumeratedRoles: Object.fromEntries(roles.map(r => [r.id, r])),
  }).roles;
}

test("role signatures include declared binding alternatives and aspects", () => {
  const binding = M.Just.create(A.SUM.create([
    A.ST.create(roleInContext("Employees")),
    A.ST.create(roleInContext("Volunteers")),
  ]));
  const result = snapshots([role("Regisseur", binding, ["Coordinator"])])[roleName("Regisseur")];
  assert.deepEqual(result.bindingTypes, [roleName("Employees"), roleName("Volunteers")]);
  assert.deepEqual(result.aspects, [roleName("Coordinator")]);
  assert.equal(result.roleKind.value0, "UserRole");
  assert.equal(result.declarationKind.value0, "enumerated");
  assert.deepEqual(snapshots([role("Other", M.Nothing.value)])[roleName("Other")].bindingTypes, []);
});

test("calculated roles are distinguished from enumerated roles", () => {
  const fqn = roleName("Calculated");
  const calculated = C.defaultCalculatedRole(fqn)("Calculated")(T.UserRole.value)(context)({ line: 1, column: 1 });
  const keys = U.extractKeysFromDfr({
    ...D.defaultDomeinFileRecord,
    calculatedRoles: { [fqn]: calculated },
  }).roles;
  assert.equal(keys[fqn].roleKind.value0, "UserRole");
  assert.equal(keys[fqn].declarationKind.value0, "calculated");
});

test("a public role and its enumerated proxy form one public signature", () => {
  const fqn = roleName("Public");
  const proxy = E.defaultEnumeratedRole(fqn)("Public")(T.PublicProxy.value)(context)({ line: 1, column: 1 });
  const calculated = C.defaultCalculatedRole(fqn)("Public")(T.Public.value)(context)({ line: 1, column: 1 });
  const keys = U.extractKeysFromDfr({
    ...D.defaultDomeinFileRecord,
    enumeratedRoles: { [fqn]: proxy },
    calculatedRoles: { [fqn]: calculated },
  }).roles;
  assert.equal(keys[fqn].fqn, fqn);
  assert.equal(keys[fqn].roleKind.value0, "Public");
  assert.equal(keys[fqn].declarationKind.value0, "public");
});

test("shared binding evidence improves the score for the renamed role", () => {
  const binding = M.Just.create(A.ST.create(roleInContext("Employees")));
  const keys = snapshots([role("Regisseur", binding), role("Groepswerker", binding)]);
  const score = U.score(U.heuristicRole)(U.defaultRoleWeights);
  const old = keys[roleName("Regisseur")];
  const renamed = keys[roleName("Groepswerker")];
  const withoutBinding = { ...old, bindingTypes: [] };
  assert.equal(score(old)(renamed) - score(withoutBinding)(renamed), 3);
  assert.equal(score(withoutBinding)(renamed), 52.5);
});

test("shared aspect evidence contributes to role matching", () => {
  const keys = snapshots([
    role("Before", M.Nothing.value, ["Coordinator"]),
    role("After", M.Nothing.value, ["Coordinator"]),
  ]);
  const score = U.score(U.heuristicRole)(U.defaultRoleWeights);
  const old = keys[roleName("Before")];
  const renamed = keys[roleName("After")];
  assert.equal(score(old)(renamed) - score({ ...old, aspects: [] })(renamed), 1);
});

test("deleting a role does not alias it to an already assigned sibling", () => {
  const oldFqn = roleName("Removed");
  const existingFqn = roleName("Existing");
  const oldSnapshot = {
    fqn: oldFqn,
    declaringContextFqn: context,
    roleKind: M.Just.create("UserRole"),
    declarationKind: M.Just.create("enumerated"),
    properties: [],
    bindingTypes: [],
    aspects: [],
  };
  const existingSnapshot = { ...oldSnapshot, fqn: existingFqn };
  const previous = {
    ...S.emptyStableIdMapping,
    roleKeys: { [oldFqn]: oldSnapshot, [existingFqn]: existingSnapshot },
    roleCuids: { [oldFqn]: "old-id", [existingFqn]: "existing-id" },
  };
  const current = {
    contexts: {},
    roles: { [existingFqn]: existingSnapshot },
    properties: {},
    views: {},
    states: {},
    actions: {},
    contextIndividuals: [],
    roleIndividuals: [],
    contextIndividualKeys: {},
    roleIndividualKeys: {},
  };
  const planned = U.planCuidAssignments(current)(previous);
  assert.equal(planned.mappingWithAliases.roles[oldFqn], undefined);
  assert.deepEqual(planned.needCuids.roles, []);

  const record = {
    ...D.defaultDomeinFileRecord,
    enumeratedRoles: {
      [existingFqn]: E.defaultEnumeratedRole(existingFqn)("Existing")(T.UserRole.value)(context)({ line: 1, column: 1 }),
    },
  };
  const merged = U.applyStableIdMappingWith(previous)(record).value1;
  assert.equal(merged.roles[oldFqn], undefined);
});

test("adding declarations never aliases existing identities to the new names", () => {
  const existingRole = roleName("Existing");
  const newRole = roleName("New");
  const existingContext = context;
  const newContext = "model://example.org#Model$NewRoom";
  const oldNames = {
    contexts: existingContext,
    roles: existingRole,
    properties: `${existingRole}$OldProp`,
    views: `${existingRole}$OldView`,
    states: `${existingRole}$OldState`,
    actions: `${existingRole}$OldAction`,
  };
  const newNames = {
    contexts: newContext,
    roles: newRole,
    properties: `${existingRole}$NewProp`,
    views: `${existingRole}$NewView`,
    states: `${existingRole}$NewState`,
    actions: `${existingRole}$NewAction`,
  };
  const snapshot = (kind, fqn) => ({
    contexts: () => ({ fqn, declaringContextFqn: "model://example.org#Model", roles: [], properties: [], aspects: [] }),
    roles: () => ({ fqn, declaringContextFqn: context, roleKind: M.Just.create("UserRole"), declarationKind: M.Just.create("enumerated"), properties: [], bindingTypes: [], aspects: [] }),
    properties: () => ({ fqn, declaringRoleFqn: existingRole, valueType: "String", facets: [], aspects: [] }),
    views: () => ({ fqn, declaringRoleFqn: existingRole, properties: [] }),
    states: () => ({ fqn, queryHash: "same" }),
    actions: () => ({ fqn, declaringRoleFqn: existingRole, localName: fqn.split("$").at(-1), qfdHash: "same" }),
  }[kind]());
  const current = {
    contextIndividuals: [], roleIndividuals: [], contextIndividualKeys: {}, roleIndividualKeys: {},
  };
  const previous = { ...S.emptyStableIdMapping };
  for (const kind of Object.keys(oldNames)) {
    current[kind] = {
      [oldNames[kind]]: snapshot(kind, oldNames[kind]),
      [newNames[kind]]: snapshot(kind, newNames[kind]),
    };
    const keyField = kind === "properties" ? "propertyKeys" : `${kind.slice(0, -1)}Keys`;
    const cuidField = kind === "properties" ? "propertyCuids" : `${kind.slice(0, -1)}Cuids`;
    previous[keyField] = { [oldNames[kind]]: current[kind][oldNames[kind]] };
    previous[cuidField] = { [oldNames[kind]]: `${kind}-id` };
  }
  const planned = U.planCuidAssignments(current)(previous);
  for (const kind of Object.keys(oldNames)) {
    assert.equal(planned.mappingWithAliases[kind][oldNames[kind]], undefined, kind);
    assert.deepEqual(planned.needCuids[kind], [newNames[kind]], kind);
  }

  const record = {
    ...D.defaultDomeinFileRecord,
    enumeratedRoles: {
      [existingRole]: role("Existing", M.Nothing.value),
      [newRole]: role("New", M.Nothing.value),
    },
  };
  const merged = U.applyStableIdMappingWith(previous)(record).value1;
  assert.equal(merged.roles[existingRole], undefined);
  assert.equal(merged.roleCuids[newRole], undefined);
});
