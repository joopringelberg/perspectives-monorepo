import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { PassThrough } from "node:stream";
import test from "node:test";
import { IdentityPipe } from "./sidecar/identity-ipc.mjs";

function frame(value) {
  const data = Buffer.from(JSON.stringify(value));
  const result = Buffer.alloc(data.length + 4);
  result.writeUInt32BE(data.length);
  data.copy(result, 4);
  return result;
}

test("the host-selected account is checked before any bundle is sent", async () => {
  const input = new PassThrough();
  const output = new PassThrough();
  const sent = [];
  output.on("data", chunk => {
    sent.push(chunk);
    input.write(frame({ ok: true, account: "different-account" }));
  });
  const pipe = new IdentityPipe(input, output, "expected-account");
  await assert.rejects(pipe.writeOnce("expected-account", Buffer.from("synthetic-secret")), /account mismatch/);
  await assert.rejects(pipe.read("expected-account"), /account mismatch/);
  assert.equal(sent.length, 1);
  assert.equal(sent[0].includes("synthetic-secret"), false);
  input.destroy();
  output.destroy();
});

test("disconnect rejects queued operations without exposing response contents", async () => {
  const input = new PassThrough();
  const output = new PassThrough();
  output.once("data", () => {
    input.write(frame({ ok: true, account: "account" }));
    output.once("data", () => input.end(Buffer.from([0, 0, 0, 30, 115, 101, 99, 114, 101, 116])));
  });
  const pipe = new IdentityPipe(input, output, "account");
  const results = await Promise.allSettled([pipe.read("account"), pipe.read("account")]);
  for (const result of results) {
    assert.equal(result.status, "rejected");
    assert.match(result.reason.message, /failed or disconnected/);
    assert.doesNotMatch(result.reason.message, /secret/);
  }
  output.destroy();
});

test("malformed vault responses stop queued operations", async () => {
  const input = new PassThrough();
  const output = new PassThrough();
  let requests = 0;
  output.on("data", () => {
    requests++;
    input.write(frame(requests === 1
      ? { ok: true, account: "account" }
      : { ok: true, bundle: "not-base64!" }));
  });
  const pipe = new IdentityPipe(input, output, "account");
  const results = await Promise.allSettled([pipe.read("account"), pipe.read("account")]);
  assert.ok(results.every(result => result.status === "rejected" && /Invalid identity vault response/.test(result.reason.message)));
  assert.equal(requests, 2);
  input.destroy();
  output.destroy();
});
