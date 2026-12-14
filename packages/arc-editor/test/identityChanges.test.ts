import { strict as assert } from "node:assert";
import { test } from "node:test";
import { isNewReport, parseIdentityReport, parseSavePreflight, preflightSourceSave } from "../src/identityChanges.ts";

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
