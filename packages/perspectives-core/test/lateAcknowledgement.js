// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { execFile } from "node:child_process";
import { randomUUID } from "node:crypto";
import process from "node:process";
import { promisify } from "node:util";
import { setTimeout as pause } from "node:timers/promises";
import { Client } from "@stomp/stompjs";
import { get, set, del } from "idb-keyval";

const exec = promisify(execFile);
const deadlineMs = 30000;

async function ctl(args) {
  try {
    await exec("rabbitmqctl", args, { timeout: deadlineMs });
  } catch (error) {
    // Do not include execFile's command line: add_user contains a password.
    throw new Error(`rabbitmqctl ${args[0]} failed: ${error.stderr || error.code}`);
  }
}

async function until(description, check) {
  const deadline = Date.now() + deadlineMs;
  while (Date.now() < deadline) {
    const result = await check();
    if (result) return result;
    await pause(25);
  }
  throw new Error(`Timed out waiting for ${description}`);
}

async function queue(h) {
  const response = await globalThis.fetch(
    `${h.managementURL}/api/queues/${encodeURIComponent(h.config.vhost)}/${encodeURIComponent(h.config.queueId)}`,
    {
      headers: { Authorization: `Basic ${Buffer.from(`${h.config.login}:${h.config.passcode}`).toString("base64")}` },
      signal: globalThis.AbortSignal.timeout(5000)
    }
  );
  assert.equal(response.status, 200, "The test-owned queue must exist");
  return response.json();
}

async function counts(h, ready, unacknowledged) {
  return until(`broker counts ready=${ready}, unacknowledged=${unacknowledged}`, async () => {
    const state = await queue(h);
    return state.messages_ready === ready && state.messages_unacknowledged === unacknowledged;
  });
}

async function document(db, id) {
  try {
    return await db.get(id);
  } catch (error) {
    if (error.status === 404) return undefined;
    throw error;
  }
}

async function cleanup(h) {
  const errors = [];
  h.gate?.release();
  for (const restore of h.restores.splice(0)) restore();
  for (const client of h.clients) {
    try {
      await client.deactivate({ force: true });
    } catch (error) {
      errors.push(error);
    }
  }
  if (h.vhostCreated) {
    try {
      await ctl(["delete_vhost", h.config.vhost]);
    } catch (error) {
      errors.push(error);
    }
  }
  if (h.userCreated) {
    try {
      await ctl(["delete_user", h.config.login]);
    } catch (error) {
      errors.push(error);
    }
  }
  if (errors.length) throw new AggregateError(errors, "Late-ack test cleanup failed");
}

export const openBroker = () => (async () => {
  assert.equal(process.env.PERSPECTIVES_KEYVAL_STORE, "",
    "Run with PERSPECTIVES_KEYVAL_STORE='' to keep restored snapshot keys memory-only");
  const name = `pdr-late-ack-${randomUUID()}`;
  const h = {
    config: {
      topic: name, queueId: name, login: name, passcode: randomUUID(),
      vhost: name, url: "ws://localhost:15674/ws"
    },
    managementURL: "http://localhost:15672",
    clients: [], restores: [], deliveries: [], subscriptions: 0, dbs: {}
  };
  try {
    await ctl(["add_vhost", name]);
    h.vhostCreated = true;
    await ctl(["add_user", name, h.config.passcode]);
    h.userCreated = true;
    await ctl(["set_user_tags", name, "management"]);
    await ctl(["set_permissions", "-p", name, name, ".*", ".*", ".*"]);
    return h;
  } catch (error) {
    await cleanup(h);
    throw error;
  }
})();

export const closeBroker = h => () => cleanup(h);
export const brokerService = h => h.config;

export const clientFactory = h => url => () => {
  const client = new Client({ brokerURL: url, reconnectDelay: 0 });
  const subscribe = client.subscribe.bind(client);
  client.subscribe = (destination, callback, headers) => {
    if (!client.observingHandling) {
      const emit = client.emitToPurescript;
      client.emitToPurescript = message => {
        const delivery = h.deliveries.findLast(d => d.body === message.body && !d.observed);
        if (delivery) {
          delivery.observed = true;
          const markHandled = message.markHandled;
          message = { ...message, markHandled: headers => {
            const remaining = markHandled(headers);
            delivery.handled = true;
            return remaining;
          } };
        }
        return emit(message);
      };
      client.observingHandling = true;
    }
    const receipt = randomUUID();
    client.watchForReceipt(receipt, () => { h.subscriptions += 1; });
    return subscribe(destination, message => {
      const delivery = {
        body: message.body, redelivered: message.headers.redelivered === "true", acked: false
      };
      h.deliveries.push(delivery);
      const acknowledge = message.ack.bind(message);
      message.ack = headers => {
        assert.equal(delivery.acked, false, "A delivery must not be acknowledged twice");
        delivery.acked = true;
        acknowledge(headers);
      };
      callback(message);
    }, { ...headers, receipt });
  };
  h.clients.push(client);
  h.client = client;
  return client;
};

// Wrap only connectors belonging to this in-memory PDR; the real persistence
// implementation and real RabbitMQ acknowledgement path remain in use.
export const attachDatabase = h => name => db => () => {
  h.dbs[name] = db;
  const put = db.put;
  db.put = function (doc, options, callback) {
    if (name === "pending" && h.failId === doc._id) {
      h.storageFailures = (h.storageFailures ?? 0) + 1;
      callback(Object.assign(new Error("Injected pending settlement storage failure"), {
        status: 500, error: true, reason: "Injected pending settlement storage failure"
      }));
      return;
    }
    if (h.gate && h.gate.database === name && h.gate.id === doc._id) {
      const gate = h.gate;
      gate.hit = true;
      gate.release = () => {
        h.gate = undefined;
        put.call(db, doc, options, callback);
      };
      return;
    }
    return put.call(db, doc, options, callback);
  };
  h.restores.push(() => { db.put = put; });
};

function arm(h, database, id) {
  assert.equal(h.gate, undefined);
  h.gate = { database, id, hit: false, release() { h.gate = undefined; } };
  return h.gate;
}

function publish(h, body) {
  h.client.publish({ destination: `/topic/${h.config.topic}`, body });
}

function deliveries(h, body) {
  return h.deliveries.filter(delivery => delivery.body === body);
}

async function acknowledged(h, body, count = 1) {
  await until(`acknowledgement ${count}`, () =>
    deliveries(h, body).filter(delivery => delivery.acked).length === count);
}

async function handled(h, body, count = 1) {
  await until(`consumer handling delivery ${count}`, () =>
    deliveries(h, body).length === count && deliveries(h, body).at(-1).handled);
}

async function reconnect(h) {
  const before = h.subscriptions;
  await h.client.deactivate();
  await h.client.activate();
  await until("renewed broker subscription receipt", () => h.subscriptions > before);
}

async function fence(h) {
  // A malformed envelope is acknowledged by the real decoder. Queue emptiness
  // and a broker subscription receipt bound negative redelivery assertions.
  const marker = `malformed fence ${randomUUID()}`;
  publish(h, marker);
  await acknowledged(h, marker);
  await counts(h, 0, 0);
}

export const checkDeliveries = h => packets => readState => () => (async () => {
  const keyName = "bob_transportPrivateKey";
  const key = await get(keyName);
  assert.ok(key, "The read-only snapshot must restore a transport private key");
  try {
    await until("initial broker subscription receipt", () => h.subscriptions === 1);
    await until("PDR connection-state transaction", () => h.client.getPendingIncomingMessageCount() === 0);
    await counts(h, 0, 0);

    // Executed: hold the actual version-store write before durable completion.
    const executionGate = arm(h, "versions", packets.versionId);
    publish(h, packets.executed);
    await until("version-store settlement barrier", () => executionGate.hit);
    assert.equal(deliveries(h, packets.executed)[0].acked, false);
    await counts(h, 0, 1);
    executionGate.release();
    await acknowledged(h, packets.executed);
    await handled(h, packets.executed);
    assert.equal((await document(h.dbs.versions, packets.versionId)).resourceVersion, packets.initialVersion + 1);
    assert.deepEqual((await readState()).values, ["late-ack-executed"]);
    await reconnect(h);
    await fence(h);
    assert.equal(deliveries(h, packets.executed).length, 1, "Executed transaction was redelivered");
    console.log("PASS executed: durable version write precedes ack; no redelivery");

    // Blocked: a successful settlement returning false must nevertheless ack.
    const pendingGate = arm(h, "pending", packets.blockedId);
    publish(h, packets.blocked);
    await until("pending-store settlement barrier", () => pendingGate.hit);
    assert.equal(await document(h.dbs.pending, packets.blockedId), undefined);
    assert.equal(deliveries(h, packets.blocked)[0].acked, false);
    await counts(h, 0, 1);
    pendingGate.release();
    await acknowledged(h, packets.blocked);
    await handled(h, packets.blocked);
    const pending = await document(h.dbs.pending, packets.blockedId);
    assert.equal(pending.status, "Blocked");
    assert.ok(pending.missingDeltas.length > 0, "The transaction must be blocked by a real version gap");
    await reconnect(h);
    await fence(h);
    assert.equal(deliveries(h, packets.blocked).length, 1, "Durably pending transaction was redelivered");
    console.log("PASS pending: durable gap record precedes ack; no redelivery");

    // Both the gap write and the execution-error fallback write must fail.
    h.failId = packets.failureId;
    publish(h, packets.storageFailure);
    await handled(h, packets.storageFailure);
    assert.ok(h.storageFailures >= 2, "Exercise both blocked and failed settlement persistence");
    assert.equal(await document(h.dbs.pending, packets.failureId), undefined);
    assert.equal(deliveries(h, packets.storageFailure)[0].acked, false);
    await counts(h, 0, 1);
    h.failId = undefined;
    await reconnect(h);
    await acknowledged(h, packets.storageFailure);
    await handled(h, packets.storageFailure, 2);
    assert.equal(deliveries(h, packets.storageFailure)[1].redelivered, true);
    assert.equal((await document(h.dbs.pending, packets.failureId)).status, "Blocked");
    publish(h, packets.storageFailure);
    await acknowledged(h, packets.storageFailure, 2);
    await handled(h, packets.storageFailure, 3);
    const records = (await h.dbs.pending.allDocs({ include_docs: true })).rows;
    assert.equal(records.filter(row => row.id === packets.failureId).length, 1);
    assert.equal((await readState()).version, packets.initialVersion + 1);
    console.log("PASS storage failure: broker redelivery recovers; duplicate delivery is idempotent");

    // Leave one message unacknowledged, then ack later messages individually.
    await del(keyName);
    publish(h, packets.delayedKey);
    await handled(h, packets.delayedKey);
    assert.equal(deliveries(h, packets.delayedKey)[0].acked, false);
    await counts(h, 0, 1);
    await set(keyName, key);

    const wrongRecipient = JSON.parse(packets.badPayload);
    wrongRecipient.encryptedDeltas.wrappedKeys = [];
    const corrupted = JSON.parse(packets.badPayload);
    corrupted.encryptedDeltas.ciphertext = "AA==";
    const permanentlyUnreadable = [
      JSON.stringify(wrongRecipient), JSON.stringify(corrupted), packets.badPayload, "not an envelope"
    ];
    for (const body of permanentlyUnreadable) {
      publish(h, body);
      await acknowledged(h, body);
    }
    await handled(h, packets.badPayload);
    await counts(h, 0, 1);
    assert.equal(deliveries(h, packets.delayedKey)[0].acked, false,
      "A later acknowledgement must not settle the earlier no-key message");
    await reconnect(h);
    await acknowledged(h, packets.delayedKey);
    await handled(h, packets.delayedKey, 2);
    assert.equal(deliveries(h, packets.delayedKey)[1].redelivered, true);
    await fence(h);
    for (const body of permanentlyUnreadable) {
      assert.equal(deliveries(h, body).length, 1, "Permanently unreadable message was redelivered");
    }
    const finalState = await readState();
    assert.deepEqual(finalState.values, ["late-ack-key-restored"]);
    assert.equal(finalState.version, packets.initialVersion + 2);
    assert.equal(finalState.executedCopies, 1, "The executed delta must have exactly one history record");
    console.log("PASS unreadable and individual ack: only the missing-key message redelivers; consumer continues");
  } finally {
    await set(keyName, key);
    h.failId = undefined;
    h.gate?.release();
  }
})();
