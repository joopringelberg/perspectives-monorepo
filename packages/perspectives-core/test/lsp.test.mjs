// Unit tests for the pure parts of the PDR Language Server (Perspectives.Lsp.Diagnostics, Perspectives.Lsp.Resolve).
// Run with `pnpm run test:lsp` (requires a prior `spago build`).
import test from "node:test";
import assert from "node:assert/strict";

// The module graph reaches browser-only dependencies (pouchdb-browser) that expect `self`.
globalThis.self ??= globalThis;
const D = await import("../output/Perspectives.Lsp.Diagnostics/index.js");
const R = await import("../output/Perspectives.Lsp.Resolve/index.js");
const M = await import("../output/Perspectives.Parsing.Messages/index.js");
const Maybe = await import("../output/Data.Maybe/index.js");
const Obj = await import("../output/Foreign.Object/index.js");
const T = await import("../output/Perspectives.Representation.TypeIdentifiers/index.js");
const Names = await import("../output/Perspectives.Names/index.js");
const W = await import("../output/Perspectives.Warning/index.js");
const Server = await import("../output/Perspectives.Lsp.Server/index.js");
const Identity = await import("../output/Perspectives.Sidecar.IdentityChanges/index.js");
const Either = await import("../output/Data.Either/index.js");

test("resolves bundled identity reports to the verified containing revision", () => {
  const report = { id: "report", revision: Identity.bundledRevision, source: "source", baselineAvailable: false, changes: [] };
  const resolve = (arc, value) => Server.resolveRepositoryIdentityReport("3-current")(arc)(value);
  const result = resolve("source\n", JSON.stringify(report));
  assert.ok(result instanceof Either.Right);
  assert.equal(JSON.parse(result.value0).revision, "3-current");
  assert.ok(resolve("different\n", JSON.stringify(report)) instanceof Either.Left);
  assert.ok(resolve("source\n", "invalid") instanceof Either.Left);
  const legacy = JSON.stringify({ ...report, revision: "1-previous" });
  assert.equal(resolve("different\n", legacy).value0, legacy);
});

const pos = (line, column) => ({ line, column });
const fromMaybe = (m) => (m instanceof Maybe.Just ? m.value0 : null);

test("origin filter warnings retain their perspective location", () => {
  const warning = W.OriginFilterSynchronizationIncomplete.create(
    T.ENR.create("model://x#M$Peer"),
  )("Selection")(Maybe.Just.create(pos(6, 7)));
  const d = D.originFilterWarning2Diagnostic(warning);
  assert.equal(d.code, "OriginFilterSynchronizationIncomplete");
  assert.equal(d.severity, 2);
  assert.deepEqual(d.range.start, { line: 5, character: 6 });
  assert.match(d.message, /Peer.*Selection.*may not synchronize/);
});

test("provenance diagnostics retain full warnings and remove only classified Onlooker readers", () => {
  const reader = T.ENR.create("model://x#M$Route$Reader");
  const onlooker = T.ENR.create("model://x#M$Route$Reporting");
  const writer = T.CR.create("model://x#M$Activity$Organizer");
  const warning = W.PropertyProvenanceBindingUnverifiable.create(writer)("External")(["model://x#M$Activity$External$Name"])("the calculation identifying the writer")("model://x#M$Kamer$Activities")([
    { role: reader, perspectiveObjects: ["MyActivities"] },
    { role: onlooker, perspectiveObjects: ["Reports"] },
  ]);
  const d = D.provenanceWarning2Diagnostic(warning)([onlooker]);
  assert.equal(d.severity, 2);
  assert.match(d.message, /Route\$Reporting/);
  assert.equal(d.data.provenance.informational, false);
  assert.match(d.data.provenance.withoutOnlookers, /Route\$Reader \(perspective on 'MyActivities'\)/);
  assert.doesNotMatch(d.data.provenance.withoutOnlookers, /Route\$Reporting|Reports/);
  assert.equal(D.provenanceWarning2Diagnostic(warning)([reader, onlooker]).data.provenance.withoutOnlookers, null);
});

test("all provenance categories support Onlooker filtering without changing severity", () => {
  const author = T.ENR.create("model://x#M$Author");
  const reader = T.ENR.create("model://x#M$Reader");
  const warnings = [
    W.PropertyProvenanceUnverifiable.create(author)("Data")(["P"])("Role")([reader]),
    W.PropertyProvenanceInstallationContext.create(author)("Data")(["P"])("Context")([reader]),
    W.PropertyProvenanceIndexedContext.create(author)("Data")(["P"])("Context")([reader]),
    W.CalculatedRoleAuthorityUnverifiable.create(author)("Data")("binding")("Role")([reader]),
  ];
  for (const [index, warning] of warnings.entries()) {
    const d = D.provenanceWarning2Diagnostic(warning)([reader]);
    assert.equal(d.severity, 2);
    assert.equal(d.data.provenance.withoutOnlookers, null);
    assert.equal(d.data.provenance.informational, index === 3);
    assert.equal(D.provenanceWarning2Diagnostic(warning)([]).data.provenance.withoutOnlookers, d.message);
  }
  assert.equal(D.warning2Diagnostic("(PropertyProvenanceBindingUnverifiable) legacy").data.provenance, null);
});

test("diagnostic code is the data constructor name; range spans start..end (0-based)", () => {
  const d = D.error2Diagnostic(M.UnknownVariable.create(pos(3, 5))(pos(3, 5))("x"));
  assert.equal(d.code, "UnknownVariable");
  assert.equal(d.severity, 1);
  assert.deepEqual(d.range, { start: { line: 2, character: 4 }, end: { line: 2, character: 4 } });

  const d2 = D.error2Diagnostic(M.NotFunctional.create(pos(2, 3))(pos(2, 9))(null));
  assert.equal(d2.code, "NotFunctional");
  assert.deepEqual(d2.range, { start: { line: 1, character: 2 }, end: { line: 1, character: 8 } });
  assert.deepEqual(d2.data.positions, [pos(2, 3), pos(2, 9)]);
});

test("positions inside Maybe are collected; errors without positions go to 0:0", () => {
  const d = D.error2Diagnostic(M.Custom.create("boom"));
  assert.equal(d.code, "Custom");
  assert.deepEqual(d.range, { start: { line: 0, character: 0 }, end: { line: 0, character: 0 } });
  const u = D.error2Diagnostic(
    M.UnauthorizedForRole.create("Author")(T.ENR.create("model://x#M$U"))(T.ENR.create("model://x#M$T"))([])(Maybe.Just.create(pos(4, 2)))(Maybe.Just.create(pos(5, 7))),
  );
  assert.equal(u.code, "UnauthorizedForRole");
  assert.deepEqual(u.range, { start: { line: 3, character: 1 }, end: { line: 4, character: 6 } });
});

test("nameAt takes the name under the cursor and trims trailing separators", () => {
  assert.equal(fromMaybe(R.nameAt("    filledBy sys:PerspectivesSystem$User.")(20)), "sys:PerspectivesSystem$User");
  assert.equal(fromMaybe(R.nameAt("  thing Foo")(11)), "Foo");
  assert.equal(fromMaybe(R.nameAt("  a   b")(4)), null);
});

const defs = [
  { name: "model://x#M", kind: "context", line: 1, column: 1 },
  { name: "model://x#M$A", kind: "context", line: 3, column: 3 },
  { name: "model://x#M$A$Thing", kind: "enumeratedRole", line: 4, column: 5 },
  { name: "model://x#M$B", kind: "context", line: 7, column: 3 },
  { name: "model://x#M$B$Thing", kind: "enumeratedRole", line: 8, column: 5 },
];
const lines = [
  "domain model://x#M@1.0",
  "",
  "  case A",
  "    thing Thing",
  "      property P",
  "",
  "  case B",
  "    thing Thing",
  "      filledBy Thing",
];

test("enclosingScope finds the lexically enclosing definition", () => {
  assert.equal(fromMaybe(R.enclosingScope(defs)(lines)(5)), "model://x#M$A$Thing");
  assert.equal(fromMaybe(R.enclosingScope(defs)(lines)(9)), "model://x#M$B$Thing");
});

test("resolve prefers the candidate that shares most of the enclosing scope", () => {
  const r = R.resolve(defs)(Obj.empty)(Maybe.Just.create("model://x#M$B$Thing"))("Thing");
  assert.ok(r instanceof R.Local);
  assert.deepEqual(r.value0.map((d) => d.name), ["model://x#M$B$Thing"]);
});

test("resolve: qualified names match exactly or are external", () => {
  const local = R.resolve(defs)(Obj.empty)(Maybe.Nothing.value)("model://x#M$A");
  assert.ok(local instanceof R.Local);
  const ext = R.resolve(defs)(Names.defaultReadableNamespaces)(Maybe.Nothing.value)("sys:PerspectivesSystem");
  assert.ok(ext instanceof R.External);
  assert.equal(ext.value0, "model://perspectives.domains#System$PerspectivesSystem");
  assert.ok(R.resolve(defs)(Obj.empty)(Maybe.Nothing.value)("Nope") instanceof R.Unresolved);
});

test("resolve: the keyword `external` denotes the enclosing context's External role", () => {
  const extDefs = defs.concat([
    { name: "model://x#M$A$External", kind: "enumeratedRole", line: 5, column: 5 },
    { name: "model://x#M$B$External", kind: "enumeratedRole", line: 9, column: 5 },
  ]);
  const r = R.resolve(extDefs)(Obj.empty)(Maybe.Just.create("model://x#M$B$External"))("external");
  assert.ok(r instanceof R.Local);
  assert.deepEqual(r.value0.map((d) => d.name), ["model://x#M$B$External"]);
});

test("selectionRange covers the local name on the declaration line", () => {
  assert.deepEqual(R.selectionRange(lines)(defs[2]), { start: { line: 3, character: 10 }, end: { line: 3, character: 15 } });
});

test("namesInLine lists names with their start column and skips comments", () => {
  assert.deepEqual(R.namesInLine("    filledBy sys:Foo$Bar -- Thing"), [
    { start: 4, name: "filledBy" },
    { start: 13, name: "sys:Foo$Bar" },
  ]);
});

test("references finds declarations and uses that resolve to the target", () => {
  const ranges = R.references(defs)(Obj.empty)(lines)(["model://x#M$B$Thing"]);
  assert.deepEqual(ranges, [
    { start: { line: 7, character: 10 }, end: { line: 7, character: 15 } },
    { start: { line: 8, character: 15 }, end: { line: 8, character: 20 } },
  ]);
  assert.deepEqual(R.references(defs)(Obj.empty)(lines)(["model://x#M$A$Thing"]).map((r) => r.start.line), [3]);
});

test("propertyListObjectAt finds the object of the perspective whose property list holds the cursor", () => {
  const src = [
    "  case A",
    "    user U",
    "      perspective on Thing",
    "        props (Name, ",
    "        in state S",
    "          props (",
    "        props (Name) verbs (Consult)",
    "    thing Other",
    "      perspective of U",
    "        props (",
  ];
  const at = (line, character) => fromMaybe(R.propertyListObjectAt(src)(line)(character));
  assert.deepEqual(at(3, src[3].length), { name: "Thing", line: 3 });
  assert.deepEqual(at(5, src[5].length), { name: "Thing", line: 3 });
  assert.equal(at(6, src[6].length), null);
  assert.equal(at(2, src[2].length), null);
  assert.deepEqual(at(9, src[9].length), { name: "Other", line: 8 });
});

test("propertyListObjectAt finds the role of a table, form or master/detail section in a screen", () => {
  const src = [
    "    user U",
    "      screen",
    "        who",
    "          Members",
    "            master",
    "              with props (",
    "            detail",
    "              props (Name, ",
    "        what",
    "          form \"Some title\" External",
    "            props (",
    "          table Things",
    "            without props (",
  ];
  const at = (line) => fromMaybe(R.propertyListObjectAt(src)(line)(src[line].length));
  assert.deepEqual(at(5), { name: "Members", line: 4 });
  assert.deepEqual(at(7), { name: "Members", line: 4 });
  assert.deepEqual(at(10), { name: "External", line: 10 });
  assert.deepEqual(at(12), { name: "Things", line: 12 });
});

test("indexedDeclaration finds the name in an `indexed` declaration", () => {
  const src = ["  case MyBrokers", "    indexed bs:Other", "    indexed bs:MyBrokers"];
  assert.deepEqual(fromMaybe(R.indexedDeclaration(src)(0)("model://x#MyBrokers")), { start: { line: 2, character: 12 }, end: { line: 2, character: 24 } });
  assert.equal(fromMaybe(R.indexedDeclaration(src)(0)("model://x#Nope")), null);
});
