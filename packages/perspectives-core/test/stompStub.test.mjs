// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import test from "node:test";
import { createInProcessBus, makeStompClientFactory } from "../src/core/amqpTransport/stompStub.js";

test("a user topic reaches both live installation queues until each disconnects", async () => {
  const bus = createInProcessBus();
  const factory = makeStompClientFactory(bus);
  const laptop = factory("test")();
  const phone = factory("test")();
  const laptopMessages = [];
  const phoneMessages = [];
  laptop.subscribe("/topic/alice", message => laptopMessages.push(message.body), { "x-queue-name": "laptop" });
  phone.subscribe("/topic/alice", message => phoneMessages.push(message.body), { "x-queue-name": "phone" });

  bus.publish(null, "alice", "", "first");
  assert.deepEqual(laptopMessages, ["first"]);
  assert.deepEqual(phoneMessages, ["first"]);
  await laptop.deactivate();
  bus.publish(null, "alice", "", "second");
  assert.deepEqual(laptopMessages, ["first"]);
  assert.deepEqual(phoneMessages, ["first", "second"]);
  await phone.deactivate();
});

test("disconnecting one client removes only that client's subscription", async () => {
  const bus = createInProcessBus();
  const factory = makeStompClientFactory(bus);
  const first = factory("test")();
  const second = factory("test")();
  const received = [];
  first.subscribe("/topic/alice", () => received.push("first"), { "x-queue-name": "shared-id" });
  second.subscribe("/topic/alice", () => received.push("second"), { "x-queue-name": "shared-id" });
  first.unsubscribe("shared-id");
  bus.publish(null, "alice", "", "message");
  assert.deepEqual(received, ["second"]);
  await second.deactivate();
});
