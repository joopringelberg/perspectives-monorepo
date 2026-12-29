// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Runs in every window of the desktop application before MyContexts loads. It offers MyContexts
// the services of the desktop (see desktopHost.ts there) and hides how they are provided.

import { Channel, invoke } from "@tauri-apps/api/core";
import { encodeFrame, FrameReader } from "../host/frames.mjs";

const { console, document, FocusEvent, MessageChannel, setTimeout, Uint8Array, URL, window } = globalThis;
const PIECE = 1024 * 1024;
const waiting = new Map();
let nextId = 0;
// Messages for MyContexts that arrive before it asks for its connection.
let early = [];
let port;
let connection;

function receive(frame) {
  switch (frame.type) {
    case "message":
      if (port) port.postMessage(frame.message);
      else early.push(frame.message);
      return;
    case "stopped":
      return reload();
    case "finish":
      return finish();
    case "result":
    case "error": {
      const request = waiting.get(frame.id);
      if (!request) return console.error("The PDR refused a message:", frame.error);
      waiting.delete(frame.id);
      if (frame.type === "result") request.resolve(frame.result);
      else request.reject(new Error(frame.error));
    }
  }
}

// The PDR has ended and is started again. All connections and subscriptions are gone, so the page
// starts again too; it waits until the PDR is ready, or shows why that fails.
function reload() {
  const { history, location } = window;
  const url = new URL(location.href);
  const shown = history.state?.selectedContext;
  // A window that was opened for one context can show another one by now.
  if (shown && url.searchParams.has("opencontext")) url.searchParams.set("opencontext", shown);
  if (url.href === location.href) location.reload();
  else location.replace(url);
}

// The window or the application is about to close.
async function finish() {
  // Fields hand over their content when they lose the focus. That takes a moment to arrive here.
  const field = document.activeElement;
  let left = false;
  field?.addEventListener("focusout", () => { left = true; }, { once: true });
  field?.blur();
  // A window in the background does not report this by itself.
  if (!left) field?.dispatchEvent(new FocusEvent("focusout", { bubbles: true }));
  let relayed;
  do {
    relayed = relayedMessages;
    await new Promise(resolve => { setTimeout(resolve, 50); });
    await sending;
  } while (relayed !== relayedMessages);
  await send({ type: "finished" });
}

function connect() {
  connection ??= (async () => {
    const reader = new FrameReader(receive);
    const channel = new Channel(piece => reader.push(new Uint8Array(piece)));
    await invoke("host_connect", { channel });
  })().catch(error => {
    throw error instanceof Error ? error : new Error(String(error));
  });
  return connection;
}

let sending = Promise.resolve();
function send(message) {
  // Frames are sent whole and in order, in pieces of limited size.
  const sent = sending.then(async () => {
    await connect();
    const frame = encodeFrame(message);
    for (let start = 0; start < frame.length; start += PIECE) {
      await invoke("host_send", frame.slice(start, start + PIECE));
    }
  });
  sending = sent.catch(() => {});
  return sent;
}

function request(message) {
  const id = ++nextId;
  return new Promise((resolve, reject) => {
    waiting.set(id, { resolve, reject });
    send({ ...message, id }).catch(error => {
      waiting.delete(id);
      reject(error);
    });
  });
}

// The proxy waits for an answer to these; without one a refusal would leave the user waiting.
const refusals = {
  createAccount: reason => ({ createSuccesful: { success: false, reason } }),
  runPDR: () => ({ startSuccesful: false }),
};

let relayedMessages = 0;
function relay({ data }) {
  relayedMessages += 1;
  const refusal = refusals[data.proxyRequest];
  const sent = refusal ? request({ type: "message", message: data }) : send({ type: "message", message: data });
  sent.catch(error => {
    console.error("A message did not reach the PDR:", error);
    if (refusal) port.postMessage({ responseType: "WorkerResponse", serviceWorkerMessage: data.proxyRequest, ...refusal(error.message) });
  });
}

Object.defineProperty(window, "__MYCONTEXTS_HOST__", {
  value: Object.freeze({
    ready: connect,
    async connect() {
      if (port) throw new Error("This window is already connected");
      await connect();
      const channel = new MessageChannel();
      port = channel.port2;
      port.onmessage = relay;
      for (const message of early) port.postMessage(message);
      early = [];
      return channel.port1;
    },
    keyValues: Object.freeze({
      get: key => request({ type: "keyValue", operation: "get", key }),
      set: (key, value) => request({ type: "keyValue", operation: "set", key, value }),
      del: key => request({ type: "keyValue", operation: "del", key }),
    }),
    // operation: status, chooseFolder, configure, now, move, cancelMove, chooseBackup, restore or discard.
    // After move, cancelMove, restore and discard this page starts again.
    backup: (operation, passphrase) => request({ type: "backup", operation, passphrase }),
    storeIdentity: (userId, keys) => request({ type: "storeIdentity", userId, keys }),
  }),
});
