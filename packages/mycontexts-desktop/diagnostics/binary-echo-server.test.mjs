import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { spawn } from "node:child_process";
import { once } from "node:events";
import process from "node:process";
import test from "node:test";
import { setImmediate } from "node:timers";
import { fileURLToPath, URL } from "node:url";

const script = fileURLToPath(new URL("./sidecar/binary-echo-server.mjs", import.meta.url));

async function run(chunks) {
  const child = spawn(process.execPath, [script], { stdio: ["pipe", "pipe", "pipe"] });
  const output = [];
  const errors = [];
  child.stdout.on("data", chunk => output.push(chunk));
  child.stderr.on("data", chunk => errors.push(chunk));
  const exited = once(child, "close");
  for (const chunk of chunks) {
    child.stdin.write(chunk);
    await new Promise(resolve => setImmediate(resolve));
  }
  child.stdin.end();
  const [code] = await exited;
  return { code, output: Buffer.concat(output), error: Buffer.concat(errors).toString() };
}

test("the echo child handles empty and fragmented frames", async () => {
  const input = Buffer.from([0, 0, 0, 0, 0, 0, 0, 3, 0, 128, 255]);
  const result = await run(Array.from(input, byte => Buffer.from([byte])));
  assert.equal(result.code, 0);
  assert.deepEqual(result.output, input);
});

test("the echo child rejects truncated and oversized frames", async () => {
  const truncated = await run([Buffer.from([0, 0, 0, 2, 1])]);
  assert.notEqual(truncated.code, 0);
  assert.match(truncated.error, /Truncated binary diagnostic frame/);
  const oversized = await run([Buffer.from([0, 1, 0, 1])]);
  assert.notEqual(oversized.code, 0);
  assert.match(oversized.error, /Binary diagnostic chunk exceeds limit/);
});
