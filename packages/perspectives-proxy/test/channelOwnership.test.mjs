import assert from "node:assert/strict";
import { once } from "node:events";
import test from "node:test";
import { MessageChannel } from "node:worker_threads";
import { configurePDRproxy } from "../dist/perspectives-proxy.js";

test("correlation IDs cannot cross channels, including after exhaustion", async t => {
  globalThis.window = {};
  globalThis.document = {
    createElement: () => ({ style: {} }),
    body: { appendChild() {} },
    head: { appendChild() {} },
  };
  const { port1, port2 } = new MessageChannel();
  t.after(() => {
    port1.close();
    port2.close();
    delete globalThis.window;
    delete globalThis.document;
  });
  configurePDRproxy("messagePortChannel", { messagePort: port1 });
  port2.postMessage({ responseType: "WorkerResponse", serviceWorkerMessage: "channelId", channelId: 1000000 });
  const channel = globalThis.window.pdr.channel;
  await channel.channelId;
  channel.requestId = 999998;
  assert.equal(await channel.nextRequestId(), 1999999);
  await assert.rejects(channel.nextRequestId(), /exhausted/);
  await assert.rejects(channel.send({ request: "Unsubscribe", corrId: 2000000 }), /does not belong/);
  const received = once(port2, "message");
  await channel.send({ request: "Unsubscribe", corrId: 1000000 });
  assert.equal((await received)[0].corrId, 1000000);
});
