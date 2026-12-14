import assert from "node:assert/strict";
import { test } from "node:test";

globalThis.self ??= globalThis;
const S = await import("../output/Perspectives.Sidecar.StableIdMapping/index.js");
const E = await import("../output/Data.Either/index.js");

test("decodes current, legacy-without-individuals, and v4 sidecars", () => {
  const current = S.emptyStableIdMapping;
  assert.ok(E.isRight(S.decodeStableMapping(JSON.stringify(current))));

  const legacy = { ...current };
  delete legacy.contextIndividualKeys;
  delete legacy.roleIndividualKeys;
  delete legacy.contextIndividuals;
  delete legacy.roleIndividuals;
  assert.ok(E.isRight(S.decodeStableMapping(JSON.stringify(legacy))));

  const v4 = {
    ...current,
    version: 4,
    actionKeys: {
      "model://example.org#Model$Role$Action": {
        fqn: "model://example.org#Model$Role$Action",
        declaringRoleFqn: "model://example.org#Model$Role",
        declaringStateFqn: "model://example.org#Model$Role$State",
      },
    },
  };
  const result = S.decodeStableMapping(JSON.stringify(v4));
  assert.ok(E.isRight(result));
  assert.equal(result.value0.version, 5);
  assert.equal(
    result.value0.actionKeys["model://example.org#Model$Role$Action"].localName,
    "Action",
  );
});

test("rejects malformed present sidecars instead of treating them as absent", () => {
  const result = S.decodeStableMapping("{");
  assert.ok(E.isLeft(result));
  assert.match(result.value0, /Could not decode stableIdMapping\.json/);

  const unsupported = S.decodeStableMapping(
    JSON.stringify({ ...S.emptyStableIdMapping, version: 6 }),
  );
  assert.ok(E.isLeft(unsupported));
  assert.match(unsupported.value0, /unsupported sidecar version/);
});
