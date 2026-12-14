import { strict as assert } from "node:assert";
import { test } from "node:test";
import { annotationRemovals, annotationsConfirmed, isNewReport, parseIdentityReport, parseSavePreflight, preflightSourceSave } from "../src/identityChanges.ts";

test("accepts only a newer report for the saved source", () => {
  const report = parseIdentityReport(JSON.stringify({
    id: "new", revision: "1-abc", source: "source", baselineAvailable: true,
    changes: [{ kind: "Role", previous: "A", current: "B", identity: "id", result: "renamed" }],
  }));
  assert.equal(isNewReport(report, "old", "source"), true);
  assert.equal(isNewReport(report, "new", "source"), false);
  assert.equal(isNewReport(report, "old", "different"), false);
  assert.equal(isNewReport(null, "old", "source"), false);
});

test("rejects malformed or unknown reports", () => {
  assert.throws(() => parseIdentityReport("{}"), /Invalid identity report/);
  assert.throws(() => parseIdentityReport(JSON.stringify({
    id: "new", revision: "1-abc", source: "source", baselineAvailable: true,
    changes: [{ kind: "Role", previous: "A", current: "B", identity: "id", result: "unexpected" }],
  })), /Invalid identity report entry/);
});

test("save validation accepts only explicit compiler diagnostics", () => {
  assert.deepEqual(parseSavePreflight({ errors: [] }), []);
  assert.deepEqual(parseSavePreflight({ errors: ["Role X requires a mapping"] }), ["Role X requires a mapping"]);
  for (const response of [null, {}, { errors: "failed" }, { errors: [null] }]) {
    assert.throws(() => parseSavePreflight(response), /Invalid save validation response/);
  }
});

test("compiler errors and edits during validation prevent saving", async () => {
  let saves = 0;
  let current = true;
  const save = async (result: unknown) => {
    await preflightSourceSave(async () => result, () => current);
    saves++;
  };
  await assert.rejects(save({ errors: ["Role X cannot be mapped"] }), /Role X cannot be mapped/);
  current = false;
  await assert.rejects(save({ errors: [] }), /changed during validation/);
  assert.equal(saves, 0);
  current = true;
  await save({ errors: [] });
  assert.equal(saves, 1);
});

test("positioned preflight diagnostics are reported before the save is refused", async () => {
  const diagnostic = { range: { start: { line: 2, character: 4 }, end: { line: 2, character: 4 } }, severity: 1, code: "IdentityDecisionRequired", source: "pdr", message: "Uncertain identity" };
  let shown: unknown[] = [];
  await assert.rejects(
    preflightSourceSave(async () => ({ errors: ["Uncertain identity"], diagnostics: [diagnostic] }), () => true, d => { shown = d; }),
    /Uncertain identity/);
  assert.deepEqual(shown, [diagnostic]);
});

test("annotations are confirmed only for the exact stored source and are removed with their separating spaces", () => {
  const report = parseIdentityReport(JSON.stringify({ id: "r", revision: "1-a", source: "text", baselineAvailable: true, changes: [] }));
  assert.equal(annotationsConfirmed(report, "text"), true);
  assert.equal(annotationsConfirmed(report, "edited"), false);
  assert.equal(annotationsConfirmed(undefined, "text"), false);

  const lines = ["    user Groepswerker <previously: Regisseur> (relational)", "    thing Notitie  <<new>>"];
  const removals = annotationRemovals(lines, [
    { start: { line: 0, character: 22 }, end: { line: 0, character: 45 } },
    { start: { line: 1, character: 19 }, end: { line: 1, character: 26 } },
  ]);
  const remove = (line: string, { start, end }: { start: { character: number }; end: { character: number } }) =>
    line.slice(0, start.character) + line.slice(end.character);
  assert.equal(remove(lines[0], removals[0]), "    user Groepswerker (relational)");
  assert.equal(remove(lines[1], removals[1]), "    thing Notitie");
});
