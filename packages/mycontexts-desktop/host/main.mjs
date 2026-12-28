// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// The PDR process of the desktop application. It is started by the application and speaks
// frames (see frames.mjs) over standard input and output. Logging goes to standard error.
//
// Received: { id, type: "open", path, mode, identity }, { id, type: "connect" | "disconnect", client },
//           { id, type: "message", client, message } and { id, type: "stop" }.
// Sent:     { type: "ready" }, { type: "result", id, result }, { type: "error", id, error }
//           and { type: "message", client, message }.

import console from "node:console";
import process from "node:process";
import * as pdr from "../../perspectives-core/src/node.js";
import { encodeFrame, readFrames } from "./frames.mjs";
import { PdrHost } from "./pdr-host.mjs";

console.log = console.info = console.debug = console.warn = console.error;
globalThis.console = console;

const send = message => process.stdout.write(encodeFrame(message));
const host = new PdrHost(pdr, ({ client, message }) => send({ type: "message", client, message }));

let stopping;
function stop() {
  stopping ??= host.stop();
  return stopping;
}

function exit(code) {
  // Let the last answer leave the pipe first.
  process.stdout.write("", () => process.exit(code));
}

function perform(command) {
  if (stopping && command.type !== "stop") throw new Error("The PDR is stopping");
  switch (command.type) {
    case "open": return host.open(command);
    case "connect": return host.connect(command.client);
    case "disconnect": return host.disconnect(command.client);
    case "message": return host.receive(command.client, command.message);
    case "stop": return stop();
    default: throw new Error(`Unknown command ${command.type}`);
  }
}

let previous = Promise.resolve();
function receive(command) {
  previous = previous.then(async () => {
    try {
      send({ type: "result", id: command.id, result: await perform(command) });
      if (command.type === "stop") exit(0);
    } catch (error) {
      console.error(`Command ${command.type} failed:`, error);
      send({ type: "error", id: command.id, error: error.message });
      if (command.type === "stop") exit(1);
    }
  });
}

async function stopUnasked() {
  try {
    await previous;
    await stop();
    exit(0);
  } catch (error) {
    console.error("The PDR could not stop cleanly:", error);
    exit(1);
  }
}

process.on("SIGTERM", stopUnasked);
process.on("SIGINT", stopUnasked);
process.stdout.on("error", stopUnasked);
send({ type: "ready" });
readFrames(process.stdin, receive).catch(error => console.error("Connection failed:", error)).then(stopUnasked);
