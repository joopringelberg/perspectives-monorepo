// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Run against an isolated RabbitMQ vhost with the web-stomp and management plugins:
// PDR_TEST_STOMP_URL=ws://localhost:15674/ws PDR_TEST_RABBITMQ_URL=http://localhost:15672 \
// PDR_TEST_RABBITMQ_USER=... PDR_TEST_RABBITMQ_PASSWORD=... node --test test/stompBroker.integration.mjs
import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import { test } from "node:test";
import { Client } from "@stomp/stompjs";
import { connectAndSubscribeImpl, sendImpl } from "../src/core/amqpTransport/perspectives-stomp.js";

const { PDR_TEST_STOMP_URL: brokerURL, PDR_TEST_RABBITMQ_URL: managementURL,
  PDR_TEST_RABBITMQ_USER: login, PDR_TEST_RABBITMQ_PASSWORD: passcode } = process.env;
const vhost = process.env.PDR_TEST_RABBITMQ_VHOST ?? "/";

test("RabbitMQ redelivers only unacknowledged messages after reconnect", { timeout: 30000 }, async t => {
  assert.ok(brokerURL && managementURL && login && passcode, "Set the PDR_TEST_STOMP_URL, PDR_TEST_RABBITMQ_URL, PDR_TEST_RABBITMQ_USER and PDR_TEST_RABBITMQ_PASSWORD environment variables");
  const queueId = `pdr-ack-test-${randomUUID()}`;
  const topic = queueId;
  const messages = [];
  let wake;
  const events = [];
  const emit = message => () => {
    events.push(message);
    if (wake) {
      wake();
      wake = undefined;
    }
  };
  const waitFor = async predicate => {
    const deadline = Date.now() + 10000;
    while (true) {
      const index = events.findIndex(predicate);
      if (index >= 0) return events.splice(index, 1)[0];
      const remaining = deadline - Date.now();
      if (remaining <= 0) throw new Error("Timed out waiting for broker event");
      await new Promise((resolve, reject) => {
        const timer = setTimeout(() => {
          wake = undefined;
          reject(new Error("Timed out waiting for broker event"));
        }, remaining);
        wake = () => {
          clearTimeout(timer);
          resolve();
        };
      });
    }
  };
  let client;
  t.after(async () => {
    if (client) await client.deactivate({ force: true });
    const url = `${managementURL.replace(/\/$/, "")}/api/queues/${encodeURIComponent(vhost)}/${encodeURIComponent(queueId)}`;
    const response = await fetch(url, {
      method: "DELETE",
      headers: { Authorization: `Basic ${Buffer.from(`${login}:${passcode}`).toString("base64")}` }
    });
    if (!response.ok && response.status !== 404) throw new Error(`Queue cleanup failed: ${response.status}`);
  });
  const connect = async () => {
    client = new Client({ brokerURL, reconnectDelay: 0 });
    connectAndSubscribeImpl(client, { topic, queueId, login, passcode, vhost }, x => x, () => {}, emit);
    await waitFor(message => message.body === "connection");
  };
  const receive = async body => {
    const message = await waitFor(event => event.body === body);
    messages.push(message);
    return message;
  };

  await connect();
  sendImpl(client, `/topic/${topic}`, "pending", "not-yet-settled");
  sendImpl(client, `/topic/${topic}`, "settled", "durably-settled");
  const pending = await receive("not-yet-settled");
  const settled = await receive("durably-settled");
  settled.ack();
  settled.markHandled();
  pending.markHandled();

  // An acknowledgement of the second delivery must not acknowledge the first.
  await client.deactivate();
  await connect();
  const redelivered = await receive("not-yet-settled");
  redelivered.ack();
  redelivered.markHandled();
  await new Promise(resolve => setTimeout(resolve, 500));
  assert.equal(events.filter(event => event.body === "durably-settled").length, 0);
  assert.equal(messages.length, 3);
});
