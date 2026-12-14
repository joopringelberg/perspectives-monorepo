import assert from "node:assert/strict";
import { test } from "node:test";

globalThis.self ??= globalThis;
const { decideIdentities } = await import("../output/Perspectives.Sidecar.IdentityDecisions/index.js");
const { planCuidAssignmentsWith } = await import("../output/Perspectives.Sidecar.UniqueTypeNames/index.js");
const { emptyStableIdMapping } = await import("../output/Perspectives.Sidecar.StableIdMapping/index.js");
const { PreviouslyNamed, NewIdentity } = await import("../output/Perspectives.Parsing.Arc.AST/index.js");
const { Just, Nothing } = await import("../output/Data.Maybe/index.js");
const E = await import("../output/Data.Either/index.js");

const M = "model://example.org#Stadskamers";
const at = line => ({ line, column: 1 });
const position = () => at(1);
const ctx = (fqn, roles = [], parent = M) => ({ fqn, declaringContextFqn: parent, roles, properties: [], aspects: [] });
const role = (fqn, { kind = "UserRole", declaration = "enumerated", properties = [], binding = [] } = {}) => ({
  fqn,
  declaringContextFqn: fqn.slice(0, fqn.lastIndexOf("$")),
  roleKind: Just.create(kind),
  declarationKind: Just.create(declaration),
  properties,
  bindingTypes: binding,
  aspects: [],
});
const prop = fqn => ({ fqn, valueType: "PString", facets: [], aspects: [], declaringRoleFqn: fqn.slice(0, fqn.lastIndexOf("$")) });
const keyed = items => Object.fromEntries(items.map(item => [item.fqn, item]));
const current = (changes = {}) => ({
  contexts: {}, roles: {}, properties: {}, views: {}, states: {}, actions: {},
  contextIndividualKeys: {}, roleIndividualKeys: {}, ...changes,
});
const baseline = (changes = {}) => ({ ...emptyStableIdMapping, ...changes });
const previously = (category, fqn, name, line = 5) =>
  ({ category, fqn, annotation: PreviouslyNamed.create(name), start: at(line), end: at(line) });
const fresh = (category, fqn, line = 5) => ({ category, fqn, annotation: NewIdentity.value, start: at(line), end: at(line) });
const decide = (cur, prev, annotations = []) => decideIdentities(cur)(prev)(M)(annotations)(position);
const problems = result => {
  assert.ok(E.isLeft(result), "expected identity problems");
  return result.value0.map(p => p.message);
};
const decisions = result => {
  assert.ok(E.isRight(result), E.isLeft(result) ? result.value0.map(p => p.message).join("\n") : "");
  return result.value0;
};

const kamer = `${M}$Kamer`;
const regisseur = `${kamer}$Regisseur`;
const groepswerker = `${kamer}$Groepswerker`;
const ontzegging = `${kamer}$DeelnemersMetOntzegging`;
const contexts = keyed([ctx(kamer)]);
const contextCuids = { [kamer]: "kamer-id" };

test("an unannotated rename without structural evidence is rejected and lists the candidate", () => {
  const prev = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(regisseur), role(ontzegging, { declaration: "calculated" })]),
    roleCuids: { [regisseur]: "regisseur-id", [ontzegging]: "ontzegging-id" },
  });
  const cur = current({ contexts, roles: keyed([role(groepswerker), role(ontzegging, { declaration: "calculated" })]) });
  const [message, ...rest] = problems(decide(cur, prev));
  assert.equal(rest.length, 0);
  assert.match(message, /Kamer\$Regisseur/);
  assert.match(message, /Kamer\$Groepswerker/);
  assert.match(message, /<previously: Regisseur>/);
  assert.doesNotMatch(message, /DeelnemersMetOntzegging/);
});

test("<previously: …> continues the old identity, and stays valid after the rename is stored", () => {
  const prev = baseline({ contextKeys: contexts, contextCuids, roleKeys: keyed([role(regisseur)]), roleCuids: { [regisseur]: "regisseur-id" } });
  const cur = current({ contexts, roles: keyed([role(groepswerker)]) });
  const renamed = decisions(decide(cur, prev, [previously("role", groepswerker, "Regisseur")]));
  assert.deepEqual(renamed.aliases.roles, { [regisseur]: groepswerker });
  assert.deepEqual(renamed.assigned.roles, { [groepswerker]: "regisseur-id" });

  const stored = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(groepswerker)]),
    roleCuids: { [regisseur]: "regisseur-id", [groepswerker]: "regisseur-id" },
    roles: { [regisseur]: groepswerker },
  });
  const confirmed = decisions(decide(cur, stored, [previously("role", groepswerker, "Regisseur")]));
  assert.deepEqual(confirmed.aliases.roles, {});
  assert.deepEqual(confirmed.assigned.roles, {});
  assert.deepEqual(decisions(decide(cur, stored)).aliases.roles, {});
});

test("<<new>> declares a new type, so the unmatched old type is simply deleted", () => {
  const prev = baseline({ contextKeys: contexts, contextCuids, roleKeys: keyed([role(regisseur)]), roleCuids: { [regisseur]: "regisseur-id" } });
  const cur = current({ contexts, roles: keyed([role(groepswerker)]) });
  const result = decisions(decide(cur, prev, [fresh("role", groepswerker)]));
  assert.deepEqual(result.aliases.roles, {});
  assert.deepEqual(result.assigned.roles, {});
});

test("invalid and conflicting annotations are rejected with an explanation", () => {
  const other = `${kamer}$Other`;
  const prev = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(regisseur), role(other)]),
    roleCuids: { [regisseur]: "regisseur-id", [other]: "other-id" },
  });
  const second = `${kamer}$Second`;
  const cur = current({ contexts, roles: keyed([role(groepswerker), role(other), role(second)]) });
  assert.match(problems(decide(cur, prev, [previously("role", groepswerker, "Nobody")]))[0], /has no role Kamer\$Nobody/);
  assert.match(problems(decide(cur, prev, [previously("role", groepswerker, "Other")]))[0], /still declared/);
  const twice = problems(decide(cur, prev, [previously("role", groepswerker, "Regisseur", 5), previously("role", second, "Regisseur", 6)]));
  assert.ok(twice.some(m => /already continues the identity of Kamer\$Regisseur/.test(m)));
  assert.match(problems(decide(cur, prev, [previously("role", other, "Regisseur")]))[0], /different stable identity/);
});

test("a context rename carries nested roles, properties and the External role without annotations", () => {
  const ruimte = `${M}$Ruimte`;
  const oldRoles = [role(regisseur, { properties: [`${regisseur}$Naam`] }), role(`${kamer}$External`, { kind: "ExternalRole" })];
  const prev = baseline({
    contextKeys: keyed([ctx(kamer, oldRoles.map(r => r.fqn))]),
    contextCuids,
    roleKeys: keyed(oldRoles),
    roleCuids: { [regisseur]: "regisseur-id", [`${kamer}$External`]: "External" },
    propertyKeys: keyed([prop(`${regisseur}$Naam`)]),
    propertyCuids: { [`${regisseur}$Naam`]: "naam-id" },
  });
  const newRole = `${ruimte}$Regisseur`;
  const cur = current({
    contexts: keyed([ctx(ruimte, [newRole, `${ruimte}$External`])]),
    roles: keyed([role(newRole, { properties: [`${newRole}$Naam`] }), role(`${ruimte}$External`, { kind: "ExternalRole" })]),
    properties: keyed([prop(`${newRole}$Naam`)]),
  });
  const result = decisions(decide(cur, prev, [previously("context", ruimte, "Kamer")]));
  assert.deepEqual(result.aliases.contexts, { [kamer]: ruimte });
  assert.equal(result.aliases.roles[regisseur], newRole);
  assert.equal(result.aliases.roles[`${kamer}$External`], `${ruimte}$External`);
  assert.deepEqual(result.aliases.properties, { [`${regisseur}$Naam`]: `${newRole}$Naam` });
  assert.equal(result.assigned.properties[`${newRole}$Naam`], "naam-id");
});

test("an in-place role rename with the same properties and filler is inferred", () => {
  const props = r => [`${r}$Naam`, `${r}$Email`];
  const prev = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(regisseur, { properties: props(regisseur), binding: [`${M}$Employees`] })]),
    roleCuids: { [regisseur]: "regisseur-id" },
  });
  const cur = current({ contexts, roles: keyed([role(groepswerker, { properties: props(groepswerker), binding: [`${M}$Employees`] })]) });
  assert.deepEqual(decisions(decide(cur, prev)).aliases.roles, { [regisseur]: groepswerker });
});

test("a role kind change under the same name requires <<new>>, which forgets the old identity", () => {
  const prev = baseline({ contextKeys: contexts, contextCuids, roleKeys: keyed([role(regisseur)]), roleCuids: { [regisseur]: "regisseur-id" } });
  const cur = current({ contexts, roles: keyed([role(regisseur, { declaration: "calculated" })]) });
  assert.match(problems(decide(cur, prev))[0], /keeps its name.*<<new>>/);
  assert.deepEqual(decisions(decide(cur, prev, [fresh("role", regisseur)])).fresh.roles, [regisseur]);
});

test("reusing a historical name requires a decision", () => {
  const prev = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(ontzegging)]),
    roleCuids: { [regisseur]: "regisseur-id", [ontzegging]: "ontzegging-id" },
  });
  const cur = current({ contexts, roles: keyed([role(regisseur), role(ontzegging)]) });
  assert.match(problems(decide(cur, prev))[0], /reuses the name.*<previously: Regisseur>/);
  assert.deepEqual(decisions(decide(cur, prev, [fresh("role", regisseur)])).fresh.roles, [regisseur]);
  assert.deepEqual(decisions(decide(cur, prev, [previously("role", regisseur, "Regisseur")])).assigned.roles, { [regisseur]: "regisseur-id" });

  const renamedAway = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(groepswerker)]),
    roleCuids: { [regisseur]: "regisseur-id", [groepswerker]: "regisseur-id" },
    roles: { [regisseur]: groepswerker },
  });
  const both = current({ contexts, roles: keyed([role(regisseur), role(groepswerker)]) });
  assert.doesNotMatch(problems(decide(both, renamedAway))[0], /<previously:/);
  assert.match(problems(decide(both, renamedAway, [previously("role", regisseur, "Regisseur")]))[0], /now belongs to Kamer\$Groepswerker/);
});

test("ordinary deletions and additions in unrelated places need no annotation", () => {
  const elders = `${M}$Elders`;
  const prev = baseline({
    contextKeys: keyed([ctx(kamer), ctx(elders)]), contextCuids: { ...contextCuids, [elders]: "elders-id" },
    roleKeys: keyed([role(regisseur)]), roleCuids: { [regisseur]: "regisseur-id" },
  });
  const cur = current({ contexts: keyed([ctx(kamer), ctx(elders)]), roles: keyed([role(`${elders}$Groepswerker`)]) });
  const result = decisions(decide(cur, prev));
  assert.deepEqual(result.aliases.roles, {});
});

test("an unmatched state change is rejected; a rename with the same condition is inferred", () => {
  const state = (fqn, queryHash) => ({ fqn, queryHash });
  const prev = baseline({
    contextKeys: contexts, contextCuids,
    stateKeys: keyed([state(`${kamer}$Open`, "h1")]), stateCuids: { [`${kamer}$Open`]: "open-id" },
  });
  const renamed = current({ contexts, states: keyed([state(`${kamer}$Geopend`, "h1")]) });
  assert.deepEqual(decisions(decide(renamed, prev)).aliases.states, { [`${kamer}$Open`]: `${kamer}$Geopend` });
  const changed = current({ contexts, states: keyed([state(`${kamer}$Geopend`, "h2")]) });
  assert.match(problems(decide(changed, prev))[0], /separate saves/);
});

test("the planner applies decisions: assigned identities, fresh identities and aliases", () => {
  const prev = baseline({
    contextKeys: contexts, contextCuids,
    roleKeys: keyed([role(regisseur), role(ontzegging)]),
    roleCuids: { [regisseur]: "regisseur-id", [ontzegging]: "ontzegging-id" },
  });
  const cur = {
    ...current({ contexts, roles: keyed([role(groepswerker), role(ontzegging, { declaration: "calculated" })]) }),
    contextIndividuals: [], roleIndividuals: [],
  };
  const result = decisions(decide(cur, prev, [previously("role", groepswerker, "Regisseur"), fresh("role", ontzegging, 6)]));
  const planned = planCuidAssignmentsWith(result)(cur)(prev);
  assert.equal(planned.mappingWithAliases.roleCuids[groepswerker], "regisseur-id");
  assert.equal(planned.mappingWithAliases.roles[regisseur], groepswerker);
  assert.equal(planned.mappingWithAliases.roleCuids[ontzegging], undefined);
  assert.deepEqual(planned.needCuids.roles, [ontzegging]);
});

test("confirmed renames of a context and its role are accepted again on recompilation", () => {
  const ruimte = `${M}$Ruimte`;
  const oldRole = `${kamer}$Regisseur`;
  const newRole = `${ruimte}$Groepswerker`;
  const stored = baseline({
    contextKeys: keyed([ctx(ruimte)]),
    contextCuids: { [kamer]: "kamer-id", [ruimte]: "kamer-id" },
    contexts: { [kamer]: ruimte },
    roleKeys: keyed([role(newRole)]),
    roleCuids: { [oldRole]: "regisseur-id", [newRole]: "regisseur-id" },
    roles: { [oldRole]: newRole },
  });
  const cur = current({ contexts: keyed([ctx(ruimte)]), roles: keyed([role(newRole)]) });
  const both = decisions(decide(cur, stored, [previously("context", ruimte, "Kamer", 2), previously("role", newRole, "Regisseur", 3)]));
  assert.deepEqual([both.aliases.contexts, both.aliases.roles, both.assigned.roles], [{}, {}, {}]);
  const roleOnly = decisions(decide(cur, stored, [previously("role", newRole, "Regisseur", 3)]));
  assert.deepEqual(roleOnly.aliases.roles, {});
});
