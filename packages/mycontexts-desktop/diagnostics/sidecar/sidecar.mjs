import { Buffer } from "node:buffer";
import console from "node:console";
import { readFile, realpath } from "node:fs/promises";
import { isAbsolute, join } from "node:path";
import process from "node:process";
import { createInterface } from "node:readline";
import * as keyval from "./keyval.mjs";
import { ChannelOwnership } from "../../host/channel-ownership.mjs";
import { diagnosticDatabaseFactory } from "./storage.mjs";

const stdio = process.argv.includes("--stdio");
if ((!process.send && !stdio) || !process.env.MYCONTEXTS_SIDECAR_TEST_PROFILE ||
    !isAbsolute(process.env.MYCONTEXTS_SIDECAR_TEST_PROFILE)) {
  throw new Error("The diagnostic must be started by a parent with an absolute disposable profile");
}
const profile = await realpath(process.env.MYCONTEXTS_SIDECAR_TEST_PROFILE);
if (await readFile(join(profile, "mycontexts-sidecar-diagnostic"), "utf8") !== "disposable-v1\n") {
  throw new Error("Not a disposable sidecar diagnostic profile");
}
if (process.env.MYCONTEXTS_SIDECAR_EXISTING_ONLY !== undefined &&
    process.env.MYCONTEXTS_SIDECAR_EXISTING_ONLY !== "1") {
  throw new Error("Invalid sidecar database open mode");
}
process.env.PERSPECTIVES_KEYVAL_STORE = "";
if (stdio) {
  console.log = console.error;
  console.info = console.error;
  console.warn = console.error;
}
const pdr = await import("../../dist/sidecar/runtime.mjs");
pdr.configureNodeKeyValueStore(keyval);
pdr.configureNodeLocalDatabaseFactory(diagnosticDatabaseFactory(profile, {
  existingOnly: process.env.MYCONTEXTS_SIDECAR_EXISTING_ONLY === "1",
}));

const channels = Object.create(null);
const live = new Map();
const ownership = new ChannelOwnership();
const attachmentLimit = 32 * 1024 * 1024 + 17;
const send = message => {
  if (stdio) {
    process.stdout.write(`${JSON.stringify(message)}\n`);
    return;
  }
  if (!process.connected) throw new Error("Parent IPC disconnected");
  process.send(message);
};
pdr.receivePDRStatusMessageChannel((action, message, target = "overlay") => {
  for (const channel of Object.values(channels)) {
    channel.postMessage({ responseType: "PDRMessage", action, message, target });
  }
});

async function handle(command) {
  switch (command.type) {
    case "connect": {
      const channelId = ownership.connect(command.client);
      const index = channelId / 1000000;
      live.set(command.client, index);
      channels[index] = {
        postMessage: message => send({ type: "message", client: command.client, message }),
      };
      channels[index].postMessage({
        responseType: "WorkerResponse", serviceWorkerMessage: "channelId", channelId: index * 1000000,
      });
      return;
    }
    case "disconnect": {
      const index = live.get(command.client);
      if (!index) throw new Error("Unknown client");
      ownership.disconnect(command.client);
      live.delete(command.client);
      delete channels[index];
      return;
    }
    case "request": {
      const index = live.get(command.client);
      if (!index) throw new Error("Unknown client");
      ownership.validate(command.client, command.message);
      // This diagnostic deliberately cannot start or alter an installation.
      if (command.message?.proxyRequest !== "pdrStarted" ||
          command.message.channelId !== index * 1000000) {
        throw new Error("Only the client's own pdrStarted request is permitted");
      }
      pdr.handleClientRequest(pdr, channels, { data: command.message });
      return;
    }
    case "writeSynthetic": {
      const db = pdr.createDatabaseImpl("sidecar-synthetic");
      try {
        await db.put({
          _id: "_design/markers",
          views: { byValue: { map: "function(doc) { if (doc.value) emit(doc.value); }" } },
        });
        await db.put({
          _id: "marker",
          value: "sidecar-diagnostic-v1",
          _attachments: {
            "marker.txt": { content_type: "text/plain", data: Buffer.from("synthetic attachment").toString("base64") },
          },
        });
      } finally {
        await db.close();
      }
      return;
    }
    case "readSynthetic": {
      const db = pdr.createDatabaseImpl("sidecar-synthetic");
      try {
        const document = await db.get("marker");
        const attachment = await db.getAttachment("marker", "marker.txt");
        const view = await db.query("markers/byValue");
        return {
          value: document.value,
          revision: document._rev,
          attachment: attachment.toString("utf8"),
          viewKeys: view.rows.map(row => row.key),
        };
      } finally {
        await db.close();
      }
    }
    case "replicateSynthetic": {
      const source = pdr.createDatabaseImpl("sidecar-synthetic");
      const target = pdr.createDatabaseImpl("sidecar-synthetic-copy");
      try {
        await target.replicate.from(source);
        const document = await target.get("marker");
        const attachment = await target.getAttachment("marker", "marker.txt");
        return { revision: document._rev, attachment: attachment.toString("utf8") };
      } finally {
        await source.close();
        await target.close();
      }
    }
    case "readSyntheticThroughPDR":
      return pdr.readSyntheticThroughPDR();
    case "writeSyntheticThroughPDR":
      await pdr.writeSyntheticThroughPDR();
      return;
    case "writeSyntheticAttachmentThroughPDR":
      if (stdio || !["empty", "large"].includes(command.name) ||
          !(command.content instanceof ArrayBuffer) || command.content.byteLength > attachmentLimit) {
        throw new Error("Invalid synthetic attachment request");
      }
      return pdr.writeSyntheticAttachmentThroughPDR(command.name)(command.content)();
    case "readSyntheticAttachmentThroughPDR":
      if (stdio || !["empty", "large"].includes(command.name)) {
        throw new Error("Invalid synthetic attachment request");
      }
      return pdr.readSyntheticAttachmentThroughPDR(command.name)();
    case "writeSyntheticKeyValue":
      await pdr.writeSyntheticKeyValue();
      return;
    case "readSyntheticKeyValue":
      return pdr.readSyntheticKeyValue();
    case "deleteSyntheticKeyValue":
      await pdr.deleteSyntheticKeyValue();
      return;
    case "clearSyntheticKeyValue":
      await pdr.clearSyntheticKeyValue();
      return;
    case "writeSyntheticCryptoKey": {
      const { webcrypto } = await import("node:crypto");
      const keyPair = await webcrypto.subtle.generateKey(
        { name: "ECDSA", namedCurve: "P-384" }, false, ["sign", "verify"],
      );
      await keyval.set("diagnostic-value", keyPair.privateKey);
      return;
    }
    default:
      throw new Error("Unknown diagnostic command");
  }
}

// Serialize commands so that database close/reopen and client lifecycle are ordered.
let pending = Promise.resolve();
function receive(command) {
  pending = pending.then(async () => {
    try {
      const result = await handle(command);
      send({ type: "result", id: command.id, result });
    } catch (error) {
      send({ type: "error", id: command?.id, error: error.message });
    }
  }).catch(error => {
    console.error("Sidecar IPC failure:", error);
    process.exitCode = 1;
    if (stdio) process.stdin.destroy();
    else process.disconnect();
  });
}
if (stdio) {
  const lines = createInterface({ input: process.stdin, crlfDelay: Infinity });
  lines.on("line", line => {
    try {
      receive(JSON.parse(line));
    } catch (error) {
      console.error("Invalid parent IPC message:", error.message);
      process.exitCode = 1;
      lines.close();
      process.stdin.destroy();
    }
  });
} else {
  process.on("message", receive);
}
send({ type: "ready" });
