import assert from "node:assert/strict";
import test from "node:test";
import { runBinaryProbe } from "./probe/binary-check.mjs";

const limit = 64 * 1024;

async function echo(command, input) {
  assert.equal(command, "binary_probe_echo");
  if (!(input instanceof Uint8Array) || input.length > limit) throw new Error("Rejected");
  return input.slice().buffer;
}

test("the webview probe sends bounded synthetic chunks and checks each response", async () => {
  let calls = 0;
  let active = 0;
  const total = await runBinaryProbe(async (command, input) => {
    calls++;
    active++;
    assert.equal(active, 1);
    try { return await echo(command, input); } finally { active--; }
  });
  assert.equal(total, 32 * 1024 * 1024 + 17);
  assert.equal(calls, 516);
});

test("the sidecar probe addresses the sidecar command", async () => {
  const total = await runBinaryProbe(async (command, input) => {
    assert.equal(command, "binary_sidecar_echo");
    return echo("binary_probe_echo", input);
  }, "binary_sidecar_echo");
  assert.equal(total, 32 * 1024 * 1024 + 17);
});

test("the webview probe reports corruption and rejected-input failures", async () => {
  await assert.rejects(runBinaryProbe(async (command, input) => {
    const result = await echo(command, input);
    if (input.length) {
      input[0] ^= 1;
      new Uint8Array(result)[0] ^= 1;
    }
    return result;
  }), /Corrupt binary response/);

  await assert.rejects(runBinaryProbe(async (_command, input) =>
    input instanceof Uint8Array ? input.slice().buffer : new ArrayBuffer(0)
  ), /Oversized input was not rejected/);

  await assert.rejects(runBinaryProbe(async (command, input) =>
    input instanceof Uint8Array ? echo(command, input) : new ArrayBuffer(0)
  ), /JSON input was not rejected/);

  await assert.rejects(runBinaryProbe(async () => []), /Incorrect binary response/);
});
