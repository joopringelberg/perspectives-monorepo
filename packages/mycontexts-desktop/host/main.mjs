// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// The PDR process of the desktop application. It is started by the application and speaks
// frames (see frames.mjs) over standard input and output. Logging goes to standard error.
//
// Received, with an id if a result is wanted: { type: "open", path, mode, identity }, { type: "identity", userId, keys },
//   { type: "connect" | "disconnect", client }, { type: "message", client, message },
//   { type: "keyValue", client, operation, key, value }, { type: "status" } and { type: "stop" }.
//   After a failed stop the process goes on; a successful one ends it.
//   For backups: { type: "createSecret", passphrase }, { type: "configureBackup", folder, secret, make }, "backupStatus", "backupNow",
//   { type: "restore", source, passphrase } and, which end the process like stop, "move", "cancelMove", "discard" and
//   { type: "replace", source, access }, "recover" and "prepareUpdate". For recovery also "recoveryStatus" and "continueWithout".
// Sent: { type: "ready" }, { type: "result", id, client, result }, { type: "error", id, client, error },
//   { type: "message", client, message }, { type: "installed" }, { type: "saveFailed", error } and, just before the
//   process ends because the installation goes on in another way, { type: "restarting" }.

import console from "node:console";
import process from "node:process";
import * as pdr from "../../perspectives-core/src/node.js";
import { createSecret } from "./backup-file.mjs";
import { encodeFrame, readFrames } from "./frames.mjs";
import { PdrHost } from "./pdr-host.mjs";

console.log = console.info = console.debug = console.warn = console.error;
globalThis.console = console;

const send = message => process.stdout.write(encodeFrame(message));
const host = new PdrHost(pdr, message => message.type === "ended" ? exit(host.isOpen ? 1 : 0) : send(message));

let stopping;
function stop() {
  stopping ??= host.stop().catch(error => {
    stopping = undefined;
    throw error;
  });
  return stopping;
}

function exit(code) {
  // Let the last answer leave the pipe first.
  process.stdout.write("", () => process.exit(code));
}

const FINAL = new Set(["stop", "move", "cancelMove", "replace", "discard", "recover", "prepareUpdate"]);

function perform(command) {
  if (stopping && command.type !== "stop") throw new Error("The PDR is stopping");
  switch (command.type) {
    case "open": return host.open(command);
    case "identity": return host.setIdentity(command);
    case "keyValue": return host.keyValue(command.client, command);
    case "status": return host.status();
    case "connect": return host.connect(command.client);
    case "disconnect": return host.disconnect(command.client);
    case "message": return host.receive(command.client, command.message);
    case "createSecret": return createSecret(command.passphrase);
    case "configureBackup": return host.configureBackup(command);
    case "backupStatus": return host.backupStatus();
    case "backupNow": return host.backupNow();
    case "restore": return host.restore(command);
    case "move": return host.move();
    case "cancelMove": return host.cancelMove();
    case "replace": return host.replace(command);
    case "discard": return host.discard();
    case "recover": return host.recover();
    case "prepareUpdate": return host.prepareUpdate();
    case "recoveryStatus": return host.recoveryStatus();
    case "continueWithout": return host.continueWithout();
    case "stop": return stop();
    default: throw new Error(`Unknown command ${command.type}`);
  }
}

async function answer(command) {
  try {
    const result = await perform(command);
    // Windows send ordinary messages without an id and only hear about failures.
    if (command.id !== undefined) send({ type: "result", id: command.id, client: command.client, result });
  } catch (error) {
    console.error(`Command ${command.type} failed:`, error);
    send({ type: "error", id: command.id, client: command.client, error: error.message });
  }
}

let previous = Promise.resolve();
function receive(command) {
  previous = previous.then(async () => {
    // This takes long and must not keep other commands waiting.
    if (command.type === "backupNow") return void answer(command);
    await answer(command);
    if (FINAL.has(command.type) && !host.isOpen) exit(0);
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
