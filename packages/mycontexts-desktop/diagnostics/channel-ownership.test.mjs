import assert from "node:assert/strict";
import test from "node:test";
import { ChannelOwnership } from "./sidecar/channel-ownership.mjs";

test("clients can address only their own channel and correlation IDs", () => {
  const ownership = new ChannelOwnership();
  const first = ownership.connect("first");
  const second = ownership.connect("second");
  assert.throws(() => ownership.connect("first"), /duplicate/);
  assert.doesNotThrow(() => ownership.validate("first", { proxyRequest: "pdrStarted", channelId: first }));
  assert.doesNotThrow(() => ownership.validate("first", { request: "SaveFile", corrId: first + 999_999 }));
  assert.doesNotThrow(() => ownership.validate("first", { proxyRequest: "unsubscribe", request: { corrId: first } }));
  assert.throws(() => ownership.validate("first", { proxyRequest: "pdrStarted", channelId: second }), /misrouted/);
  assert.throws(() => ownership.validate("first", { request: "SaveFile", corrId: second }), /misrouted/);
  assert.throws(() => ownership.validate("first", { proxyRequest: "unsubscribe", request: { corrId: second } }), /misrouted/);
  assert.throws(() => ownership.validate("first", { request: "SaveFile", corrId: 1.5 }), /misrouted/);
  assert.throws(() => ownership.validate("first", { proxyRequest: "close" }), /misrouted/);
  ownership.disconnect("first");
  assert.throws(() => ownership.validate("first", { proxyRequest: "pdrStarted", channelId: first }), /Unknown client/);
  assert.notEqual(ownership.connect("first"), first);
});

test("channel allocation stops before exceeding PureScript's Int range", () => {
  const ownership = new ChannelOwnership();
  ownership.nextIndex = 2146;
  assert.equal(ownership.connect("last"), 2146000000);
  assert.throws(() => ownership.connect("overflow"), /exhausted/);
});
