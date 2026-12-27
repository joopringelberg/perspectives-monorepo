import assert from "node:assert/strict";
import test from "node:test";
import { createRequestEmitterImpl, handleClientRequest } from "../src/core/proxy.js";

test("unsubscribe retains the subscription's correlation ID, including zero", async () => {
  const emitted = [];
  createRequestEmitterImpl(value => value, value => value, value => () => emitted.push(value));

  for (const corrId of [0, 1000007]) {
    handleClientRequest({}, {}, {
      data: { proxyRequest: "unsubscribe", request: { subject: "synthetic", corrId } },
    });
  }
  await Promise.resolve();
  assert.deepEqual(emitted.map(({ request, corrId }) => ({ request, corrId })), [
    { request: "Unsubscribe", corrId: 0 },
    { request: "Unsubscribe", corrId: 1000007 },
  ]);
});
