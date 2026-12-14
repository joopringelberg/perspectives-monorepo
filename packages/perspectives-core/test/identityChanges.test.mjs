import test from "node:test";
import assert from "node:assert/strict";

globalThis.self ??= globalThis;
const { identityReport } = await import("../output/Perspectives.Sidecar.IdentityChanges/index.js");
const { emptyStableIdMapping } = await import("../output/Perspectives.Sidecar.StableIdMapping/index.js");
const { Just, Nothing } = await import("../output/Data.Maybe/index.js");
const { isRegeneratedAttachment } = await import("../output/Perspectives.Extern.Parsing/index.js");

const root = "model://example.org#Model";
const modelId = "model://example.org#modelid";
const role = name => `${root}$${name}`;
const mapping = (roles, properties = {}) => ({
  ...emptyStableIdMapping,
  modelIdentifier: modelId,
  contextKeys: { [root]: { fqn: root } },
  contextCuids: { [root]: "modelid" },
  roleKeys: Object.fromEntries(Object.keys(roles).map(name => [name, { fqn: name }])),
  roleCuids: roles,
  propertyKeys: Object.fromEntries(Object.keys(properties).map(name => [name, { fqn: name }])),
  propertyCuids: properties,
});
const report = (old, current) => identityReport("report")("revision")("source")(Just.create(old))(current);

test("reports actual identity continuity, additions, and removals, not historical aliases", () => {
  const old = mapping({ [role("Chair")]: "one", [role("Gone")]: "two" });
  const next = {
    ...mapping({ [role("Facilitator")]: "one", [role("New")]: "three" }),
    roles: { [role("Chair")]: role("Facilitator"), [role("Ancient")]: role("Facilitator") },
    roleCuids: { [role("Chair")]: "one", [role("Ancient")]: "one", [role("Facilitator")]: "one", [role("New")]: "three" },
  };
  const changes = report(old, next).changes.filter(change => change.kind === "Role");
  assert.deepEqual(changes.map(({ previous, current, result }) => ({ previous, current, result })), [
    { previous: role("Chair"), current: role("Facilitator"), result: "renamed" },
    { previous: role("Gone"), current: "", result: "removed" },
    { previous: "", current: role("New"), result: "added" },
  ]);
});

test("full stable paths distinguish the same local CUID under different roles", () => {
  const a = role("A"), b = role("B");
  const before = mapping({ [a]: "a", [b]: "b" }, { [`${a}$P`]: "p", [`${b}$P`]: "p" });
  const after = mapping({ [a]: "a", [b]: "b" }, { [`${a}$Q`]: "p", [`${b}$P`]: "p" });
  const changes = report(before, after).changes.filter(change => change.kind === "Property");
  assert.equal(changes.find(change => change.previous === `${a}$P`).current, `${a}$Q`);
  assert.equal(changes.find(change => change.previous === `${b}$P`).result, "unchanged");
});

test("a reused readable name with a new identity is not reported as unchanged", () => {
  const before = mapping({ [role("Chair")]: "old" });
  const after = mapping({ [role("Chair")]: "new" });
  const changes = report(before, after).changes.filter(change => change.kind === "Role");
  assert.deepEqual(changes.map(change => change.result), ["removed", "added"]);
});

test("flags duplicate or missing identity assignments rather than claiming a rename", () => {
  const before = mapping({ [role("A")]: "same" });
  const after = mapping({ [role("B")]: "same", [role("C")]: "same", [role("Missing")]: undefined });
  delete after.roleCuids[role("Missing")];
  const changes = report(before, after).changes.filter(change => change.kind === "Role");
  assert.ok(changes.every(change => change.result === "ambiguous"));
});

test("flags competing canonical aliases even when only one identity was reused", () => {
  const before = mapping({ [role("A")]: "a", [role("B")]: "b" });
  const after = {
    ...mapping({ [role("C")]: "a" }),
    roles: { [role("A")]: role("C"), [role("B")]: role("C") },
  };
  const changes = report(before, after).changes.filter(change => change.kind === "Role");
  assert.ok(changes.every(change => change.result === "ambiguous"));
  assert.equal(changes.length, 3);
});

test("keeps every current name visible when a competing match affects another identity", () => {
  const before = mapping({ [role("A")]: "a", [role("B")]: "b" });
  const after = {
    ...mapping({ [role("B")]: "a", [role("C")]: "b" }),
    roles: { [role("A")]: role("B"), [role("B")]: role("C") },
  };
  const changes = report(before, after).changes.filter(change => change.kind === "Role");
  assert.ok(changes.some(change => change.current === role("C") && change.result === "ambiguous"));
  assert.ok(changes.some(change => change.current === role("B") && change.result === "ambiguous"));
});

test("without a baseline it does not claim additions or renames", () => {
  const result = identityReport("report")("revision")("source")(Nothing.value)(mapping({ [role("A")]: "a" }));
  assert.equal(result.baselineAvailable, false);
  assert.deepEqual(result.changes, []);
  const emptySnapshot = report(emptyStableIdMapping, mapping({ [role("A")]: "a" }));
  assert.equal(emptySnapshot.baselineAvailable, false);
  assert.deepEqual(emptySnapshot.changes, []);
});

test("compares indexed individuals by stable instance identity", () => {
  const before = {
    ...mapping({ [role("A")]: "a" }),
    roleIndividualKeys: { [role("A")]: { roleFqn: role("A"), name: "Old" } },
    roleIndividuals: { Old: `${modelId}$a$instance` },
  };
  const after = {
    ...mapping({ [role("A")]: "a" }),
    roleIndividualKeys: { [role("A")]: { roleFqn: role("A"), name: "New" } },
    roleIndividuals: { Old: `${modelId}$a$instance`, New: `${modelId}$a$instance` },
  };
  const changes = report(before, after).changes.filter(change => change.kind === "Indexed role");
  assert.equal(changes.length, 1);
  assert.deepEqual([changes[0].previous, changes[0].current, changes[0].result], ["Old", "New", "renamed"]);
});

test("unchanged names keep their assigned identities even if their definitions are swapped", () => {
  const before = mapping({ [role("A")]: "a", [role("B")]: "b" });
  const after = mapping({ [role("A")]: "a", [role("B")]: "b" });
  after.roleKeys[role("A")].properties = ["formerly B"];
  after.roleKeys[role("B")].properties = ["formerly A"];
  assert.ok(report(before, after).changes.filter(change => change.kind === "Role")
    .every(change => change.result === "unchanged"));
});

test("re-upload does not retain a stale identity report", () => {
  assert.equal(isRegeneratedAttachment("identityChanges.json"), true);
  assert.equal(isRegeneratedAttachment("translationtable.json"), false);
});
