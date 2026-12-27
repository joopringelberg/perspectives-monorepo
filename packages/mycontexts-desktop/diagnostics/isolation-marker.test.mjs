import assert from "node:assert/strict";
import test from "node:test";
import { markerResult } from "./probe/isolation-marker.mjs";

test("a missing marker is written and the same profile recognizes it on restart", () => {
  assert.equal(markerResult("A", undefined), "written");
  assert.equal(markerResult("A", "A"), "found");
});

test("a different or corrupt marker is reported instead of overwritten", () => {
  assert.throws(() => markerResult("B", "A"), /profile collision/);
  assert.throws(() => markerResult("A", null), /profile collision/);
});
