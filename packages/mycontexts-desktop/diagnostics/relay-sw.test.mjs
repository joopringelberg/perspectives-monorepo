import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import test from "node:test";
import { URL } from "node:url";
import vm from "node:vm";

const source = await readFile(new URL("./public/probe/relay-sw.js", import.meta.url), "utf8");

function worker(client) {
  const handlers = {};
  const self = {
    addEventListener: (type, handler) => { handlers[type] = handler; },
    clients: { get: async (id) => { assert.equal(id, "diagnostic"); return client; } },
  };
  vm.runInNewContext(source, { self });
  return handlers;
}

test("relays a diagnostic port to its originating client", async () => {
  let received;
  const handlers = worker({ postMessage: (message, transfer) => { received = { message, transfer }; } });
  const port = {};
  let pending;
  handlers.message({
    data: { messageType: "relayPort", port },
    source: { id: "diagnostic" },
    waitUntil: (promise) => { pending = promise; },
  });
  await pending;
  assert.equal(received.message.messageType, "youHost");
  assert.equal(received.message.port, port);
  assert.equal(received.transfer[0], port);
});

test("ignores unrelated messages", () => {
  const handlers = worker(null);
  handlers.message({ data: { messageType: "other" }, waitUntil: () => assert.fail("unexpected relay") });
});

test("reports a missing diagnostic client", async () => {
  const handlers = worker(null);
  let pending;
  handlers.message({
    data: { messageType: "relayPort", port: {} },
    source: { id: "diagnostic" },
    waitUntil: (promise) => { pending = promise; },
  });
  await assert.rejects(pending, /Diagnostic client is no longer available/);
});
