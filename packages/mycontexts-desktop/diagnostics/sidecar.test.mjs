import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { fork, spawn } from "node:child_process";
import { once } from "node:events";
import { access, mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { createInterface } from "node:readline";
import test from "node:test";
import { clearTimeout, setTimeout } from "node:timers";
import { fileURLToPath, URL } from "node:url";
import { MessageChannel } from "node:worker_threads";
import { listenForSidecarMessages } from "./probe/sidecar-events.mjs";

const script = fileURLToPath(new URL("./sidecar/sidecar.mjs", import.meta.url));

test("sidecar window listeners target their window and reject misrouted responses", async () => {
  const listeners = [];
  const received = { a: [], b: [] };
  const errors = [];
  const event = {
    listen(name, handler, options) {
      listeners.push({ name, handler, target: options.target });
    },
  };
  await listenForSidecarMessages(event, "sidecar-a", { postMessage: value => received.a.push(value) }, value => errors.push(value));
  await listenForSidecarMessages(event, "sidecar-b", { postMessage: value => received.b.push(value) }, value => errors.push(value));
  assert.deepEqual(listeners.map(({ name, target }) => ({ name, target })), [
    { name: "sidecar-probe", target: { kind: "WebviewWindow", label: "sidecar-a" } },
    { name: "sidecar-probe", target: { kind: "WebviewWindow", label: "sidecar-b" } },
  ]);
  listeners[0].handler({ payload: { type: "message", client: "sidecar-a", message: { channelId: 1 } } });
  listeners[1].handler({ payload: { type: "message", client: "sidecar-b", message: { channelId: 2 } } });
  listeners[0].handler({ payload: { type: "message", client: "sidecar-b", message: { channelId: 2 } } });
  listeners[1].handler({ payload: { type: "error", id: "sidecar-b", error: "request failed" } });
  assert.deepEqual(received, { a: [{ channelId: 1 }], b: [{ channelId: 2 }] });
  assert.deepEqual(errors, ["response belongs to another window", "request failed"]);
});

function waitFor(child, predicate) {
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => finish(new Error("Timed out waiting for sidecar")), 10000);
    function finish(error, message) {
      clearTimeout(timer);
      child.off("message", onMessage);
      child.off("exit", onExit);
      child.off("error", onError);
      if (error) reject(error);
      else resolve(message);
    }
    function onMessage(message) {
      if (predicate(message)) finish(null, message);
    }
    function onExit(code, signal) {
      finish(new Error(`Sidecar exited before responding (${code ?? signal})`));
    }
    function onError(error) { finish(error); }
    child.on("message", onMessage);
    child.once("exit", onExit);
    child.once("error", onError);
  });
}

async function start(profile, options = {}) {
  const child = fork(script, [], {
    env: { ...process.env, MYCONTEXTS_SIDECAR_TEST_PROFILE: profile, PERSPECTIVES_KEYVAL_STORE: "" },
    stdio: ["ignore", "ignore", "inherit", "ipc"],
    ...options,
  });
  await waitFor(child, message => message.type === "ready");
  let nextId = 0;
  return {
    child,
    async command(command) {
      const id = ++nextId;
      const result = waitFor(child, message => message.id === id);
      child.send({ ...command, id });
      const response = await result;
      if (response.type === "error") throw new Error(response.error);
      return response.result;
    },
    async close() {
      const exited = once(child, "exit");
      child.disconnect();
      const [code, signal] = await exited;
      assert.equal(code, 0);
      assert.equal(signal, null);
    },
  };
}

test("PDR attachment persistence preserves empty and large binary files across restart", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-attachments-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  let sidecar = await start(profile, { serialization: "advanced" });
  t.after(() => { if (sidecar.child.connected) sidecar.child.disconnect(); });

  const large = new Uint8Array(32 * 1024 * 1024 + 17);
  for (let i = 0; i < large.length; i++) large[i] = i % 251;
  await assert.rejects(sidecar.command({ type: "readSyntheticAttachmentThroughPDR", name: "large" }), /missing|not.found/i);
  await assert.rejects(sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "invalid", content: new ArrayBuffer(0) }), /invalid synthetic/i);
  await assert.rejects(sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "large", content: Buffer.alloc(0) }), /invalid synthetic/i);
  await assert.rejects(sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "large", content: new ArrayBuffer(large.length + 1) }), /invalid synthetic/i);
  const emptyRevision = await sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "empty", content: new ArrayBuffer(0) });
  const largeRevision = await sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "large", content: large.buffer });
  await assert.rejects(sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "large", content: large.buffer }), /conflict/i);
  await sidecar.close();

  sidecar = await start(profile, { serialization: "advanced" });
  for (const [name, content, revision] of [["empty", Buffer.alloc(0), emptyRevision], ["large", Buffer.from(large.buffer), largeRevision]]) {
    const stored = await sidecar.command({ type: "readSyntheticAttachmentThroughPDR", name });
    assert.equal(stored.fileName, "synthetic.bin");
    assert.equal(stored.mimeType, "application/octet-stream");
    assert.equal(stored.attachmentMimeType, "application/octet-stream");
    assert.equal(stored.attachmentLength, content.length);
    assert.equal(stored.revision, revision);
    assert.deepEqual(stored.content, content);
  }
  await sidecar.close();
});

test("one PDR process serves two clients and reopens its synthetic database after restart", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  let sidecar = await start(profile);
  t.after(() => { if (sidecar.child.connected) sidecar.child.disconnect(); });

  const firstHandshake = waitFor(sidecar.child, message => message.type === "message" && message.client === "first");
  await sidecar.command({ type: "connect", client: "first" });
  const firstId = (await firstHandshake).message.channelId;
  const secondHandshake = waitFor(sidecar.child, message => message.type === "message" && message.client === "second");
  await sidecar.command({ type: "connect", client: "second" });
  const secondId = (await secondHandshake).message.channelId;
  assert.notEqual(firstId, secondId);

  const firstStatus = waitFor(sidecar.child, message => message.type === "message" && message.client === "first");
  const secondStatus = waitFor(sidecar.child, message => message.type === "message" && message.client === "second");
  await Promise.all([
    sidecar.command({ type: "request", client: "first", message: { proxyRequest: "pdrStarted", channelId: firstId } }),
    sidecar.command({ type: "request", client: "second", message: { proxyRequest: "pdrStarted", channelId: secondId } }),
  ]);
  for (const response of [await firstStatus, await secondStatus]) {
    assert.equal(response.message.serviceWorkerMessage, "pdrStarted");
    assert.equal(response.message.pdrStarted, false);
  }
  await assert.rejects(sidecar.command({
    type: "request", client: "first", message: { proxyRequest: "pdrStarted", channelId: secondId },
  }), /misrouted/i);
  await assert.rejects(sidecar.command({
    type: "request", client: "first", message: { proxyRequest: "createAccount", channelId: firstId },
  }), /only the client's own/i);
  await sidecar.command({ type: "disconnect", client: "first" });
  await assert.rejects(sidecar.command({
    type: "request", client: "first", message: { proxyRequest: "pdrStarted", channelId: firstId },
  }), /unknown client/i);
  const reconnectedHandshake = waitFor(sidecar.child, message => message.type === "message" && message.client === "first");
  await sidecar.command({ type: "connect", client: "first" });
  const reconnectedId = (await reconnectedHandshake).message.channelId;
  assert.notEqual(reconnectedId, firstId);
  await assert.rejects(sidecar.command({
    type: "request", client: "first", message: { proxyRequest: "pdrStarted", channelId: firstId },
  }), /misrouted/i);
  const reconnectedStatus = waitFor(sidecar.child, message => message.type === "message" && message.client === "first");
  await sidecar.command({
    type: "request", client: "first", message: { proxyRequest: "pdrStarted", channelId: reconnectedId },
  });
  assert.equal((await reconnectedStatus).message.pdrStarted, false);

  await sidecar.command({ type: "writeSynthetic" });
  const before = await sidecar.command({ type: "readSynthetic" });
  assert.equal(before.value, "sidecar-diagnostic-v1");
  assert.equal(before.attachment, "synthetic attachment");
  assert.deepEqual(before.viewKeys, ["sidecar-diagnostic-v1"]);
  assert.match(before.revision, /^1-/);
  assert.deepEqual(await sidecar.command({ type: "replicateSynthetic" }), {
    revision: before.revision, attachment: before.attachment,
  });
  await sidecar.command({ type: "writeSyntheticThroughPDR" });
  await sidecar.command({ type: "writeSyntheticKeyValue" });
  await assert.rejects(sidecar.command({ type: "writeSyntheticCryptoKey" }), /CryptoKeys are not supported/);
  assert.equal(await sidecar.command({ type: "readSyntheticKeyValue" }), "synthetic-value");
  await assert.rejects(sidecar.command({ type: "writeSynthetic" }), /conflict/i);
  await sidecar.close();

  sidecar = await start(profile);
  assert.deepEqual(await sidecar.command({ type: "readSynthetic" }), before);
  assert.equal(await sidecar.command({ type: "readSyntheticThroughPDR" }), "written-through-pdr");
  assert.equal(await sidecar.command({ type: "readSyntheticKeyValue" }), "synthetic-value");
  await sidecar.command({ type: "deleteSyntheticKeyValue" });
  await assert.rejects(sidecar.command({ type: "readSyntheticKeyValue" }), /missing synthetic/i);
  await sidecar.close();
});

test("reports a disk failure instead of falling back to memory", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-failure-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  const blockedPath = join(profile, `db-${Buffer.from("sidecar-synthetic").toString("base64url")}`);
  const blockedAttachments = join(profile, `db-${Buffer.from("sidecar-pdr-attachments").toString("base64url")}`);
  await writeFile(blockedPath, "not a database");
  await writeFile(blockedAttachments, "not an attachment database");
  await writeFile(join(profile, "synthetic-keyval.pending"), "blocked");
  const sidecar = await start(profile, { serialization: "advanced" });
  t.after(() => { if (sidecar.child.connected) sidecar.child.disconnect(); });
  await assert.rejects(sidecar.command({ type: "writeSynthetic" }));
  await assert.rejects(sidecar.command({ type: "writeSyntheticAttachmentThroughPDR", name: "empty", content: new ArrayBuffer(0) }));
  await assert.rejects(sidecar.command({ type: "writeSyntheticKeyValue" }), /EEXIST/);
  await assert.rejects(sidecar.command({ type: "clearSyntheticKeyValue" }), /not supported/i);
  assert.equal(await readFile(blockedPath, "utf8"), "not a database");
  assert.equal(await readFile(blockedAttachments, "utf8"), "not an attachment database");
  await sidecar.close();
});

test("existing-only PDR storage reopens data and refuses missing or empty databases", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-existing-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  const existingEnvironment = {
    ...process.env, MYCONTEXTS_SIDECAR_TEST_PROFILE: profile, MYCONTEXTS_SIDECAR_EXISTING_ONLY: "1",
  };
  let sidecar = await start(profile, { env: existingEnvironment });
  t.after(() => { if (sidecar.child.connected) sidecar.child.disconnect(); });
  await assert.rejects(sidecar.command({ type: "readSyntheticThroughPDR" }), /ENOENT|no such file/i);
  const pdrPath = join(profile, `db-${Buffer.from("sidecar-pdr-synthetic").toString("base64url")}`);
  await assert.rejects(access(pdrPath), { code: "ENOENT" });
  await sidecar.close();

  sidecar = await start(profile);
  await sidecar.command({ type: "writeSyntheticThroughPDR" });
  const interrupted = once(sidecar.child, "exit");
  assert.equal(sidecar.child.kill("SIGKILL"), true);
  const [exitCode, signal] = await interrupted;
  assert.equal(exitCode, null);
  assert.equal(signal, "SIGKILL");

  sidecar = await start(profile, { env: existingEnvironment });
  assert.equal(await sidecar.command({ type: "readSyntheticThroughPDR" }), "written-through-pdr");
  await assert.rejects(sidecar.command({ type: "readSynthetic" }), /ENOENT|no such file/i);
  const missingPath = join(profile, `db-${Buffer.from("sidecar-synthetic").toString("base64url")}`);
  await assert.rejects(access(missingPath), { code: "ENOENT" });
  await mkdir(missingPath);
  await assert.rejects(sidecar.command({ type: "readSynthetic" }), /does not exist|not.found/i);
  await assert.rejects(access(join(missingPath, "CURRENT")), { code: "ENOENT" });
  await sidecar.close();
});

test("stdio transport carries the PDR handshake without mixing logs into protocol messages", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-stdio-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  const child = spawn(process.execPath, [script, "--stdio"], {
    env: { ...process.env, MYCONTEXTS_SIDECAR_TEST_PROFILE: profile },
    stdio: ["pipe", "pipe", "inherit"],
  });
  t.after(() => { if (!child.killed && child.exitCode === null) child.kill(); });
  const lines = createInterface({ input: child.stdout });
  lines.on("line", line => child.emit("message", JSON.parse(line)));
  await waitFor(child, message => message.type === "ready");
  const handshake = waitFor(child, message => message.type === "message");
  const result = waitFor(child, message => message.id === 1);
  child.stdin.write(`${JSON.stringify({ id: 1, type: "connect", client: "window" })}\n`);
  assert.equal((await handshake).message.channelId, 1000000);
  assert.equal((await result).type, "result");
  const status = waitFor(child, message => message.type === "message");
  const statusResult = waitFor(child, message => message.id === 2);
  child.stdin.write(`${JSON.stringify({
    id: 2, type: "request", client: "window",
    message: { proxyRequest: "pdrStarted", channelId: 1000000 },
  })}\n`);
  assert.equal((await status).message.pdrStarted, false);
  assert.equal((await statusResult).type, "result");
  const denied = waitFor(child, message => message.id === 3);
  child.stdin.write(`${JSON.stringify({ id: 3, type: "readSyntheticAttachmentThroughPDR", name: "empty" })}\n`);
  assert.match((await denied).error, /invalid synthetic/i);
  const exited = once(child, "exit");
  child.stdin.end();
  assert.deepEqual(await exited, [0, null]);
});

test("the compiled sidecar can use synthetic local persistence with outbound networking denied", {
  skip: process.platform !== "darwin",
}, async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-sandbox-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  const policy = "(version 1)(allow default)(deny network-outbound)";
  const child = spawn("/usr/bin/sandbox-exec", ["-p", policy, process.execPath, script, "--stdio"], {
    env: { MYCONTEXTS_SIDECAR_TEST_PROFILE: profile },
    stdio: ["pipe", "pipe", "inherit"],
  });
  t.after(() => { if (!child.killed && child.exitCode === null) child.kill(); });
  const lines = createInterface({ input: child.stdout });
  lines.on("line", line => child.emit("message", JSON.parse(line)));
  await waitFor(child, message => message.type === "ready");
  const written = waitFor(child, message => message.id === 1);
  child.stdin.write(`${JSON.stringify({ id: 1, type: "writeSyntheticThroughPDR" })}\n`);
  assert.equal((await written).type, "result");
  const read = waitFor(child, message => message.id === 2);
  child.stdin.write(`${JSON.stringify({ id: 2, type: "readSyntheticThroughPDR" })}\n`);
  assert.equal((await read).result, "written-through-pdr");
  const exited = once(child, "exit");
  child.stdin.end();
  assert.deepEqual(await exited, [0, null]);
});

test("the actual proxy uses a supplied MessagePort to reach the sidecar", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-sidecar-proxy-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  await writeFile(join(profile, "mycontexts-sidecar-diagnostic"), "disposable-v1\n", { flag: "wx" });
  const child = spawn(process.execPath, [script, "--stdio"], {
    env: { ...process.env, MYCONTEXTS_SIDECAR_TEST_PROFILE: profile },
    stdio: ["pipe", "pipe", "inherit"],
  });
  t.after(() => { if (!child.killed && child.exitCode === null) child.kill(); });
  const lines = createInterface({ input: child.stdout });
  lines.on("line", line => child.emit("message", JSON.parse(line)));
  await waitFor(child, message => message.type === "ready");
  globalThis.document = {
    createElement: () => ({ style: {} }),
    body: { appendChild() {} },
    head: { appendChild() {} },
  };
  t.after(() => { delete globalThis.document; });
  const proxy = await import("../../perspectives-proxy/dist/perspectives-proxy.js");
  const ports = new MessageChannel();
  t.after(() => { ports.port1.close(); ports.port2.close(); });
  child.on("message", response => {
    if (response.type === "message") ports.port2.postMessage(response.message);
  });
  ports.port2.onmessage = ({ data }) => {
    child.stdin.write(`${JSON.stringify({ type: "request", client: "window", message: data })}\n`);
  };
  proxy.configurePDRproxy("messagePortChannel", { messagePort: ports.port1 });
  const connected = waitFor(child, message => message.id === 1);
  child.stdin.write(`${JSON.stringify({ id: 1, type: "connect", client: "window" })}\n`);
  await connected;
  const channel = await proxy.SharedWorkerChannelPromise;
  assert.equal(await channel.channelId, 1000000);
  assert.equal(await channel.pdrStarted(), false);
  const exited = once(child, "exit");
  child.stdin.end();
  assert.deepEqual(await exited, [0, null]);
});
