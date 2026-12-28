// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Starts the PDR host as the desktop application will, and connects the real proxy to it.

import { spawn } from "node:child_process";
import { once } from "node:events";
import process from "node:process";
import { fileURLToPath, URL } from "node:url";
import { MessageChannel } from "node:worker_threads";
import { encodeFrame, readFrames } from "../host/frames.mjs";

const bundle = fileURLToPath(new URL("../dist/host/pdr-host.mjs", import.meta.url));
const guard = new URL("./fixture-network.mjs", import.meta.url).href;
const running = new Set();
let proxyCount = 0;

// The proxy shows a wait cursor and an overlay; the tests only need those calls to be harmless.
const element = () => ({ style: {}, textContent: "", appendChild() {}, querySelector: () => element(), remove() {} });
globalThis.document ??= { createElement: element, getElementById: element, body: element(), head: element() };
globalThis.window ??= { setTimeout: () => 0, clearTimeout() {} };

export async function generateKeys() {
  const { subtle } = globalThis.crypto;
  const signing = await subtle.generateKey({ name: "ECDSA", namedCurve: "P-384" }, true, ["sign", "verify"]);
  const transport = await subtle.generateKey(
    { name: "RSA-OAEP", modulusLength: 4096, publicExponent: new Uint8Array([1, 0, 1]), hash: "SHA-256" }, true, ["encrypt", "decrypt"]);
  const jwk = key => subtle.exportKey("jwk", key);
  return {
    signingPublicKey: await jwk(signing.publicKey), signingPrivateKey: await jwk(signing.privateKey),
    transportPublicKey: await jwk(transport.publicKey), transportPrivateKey: await jwk(transport.privateKey),
  };
}

// A failed test must not leave PDR processes behind.
export function killRemainingHosts() {
  for (const child of running) child.kill("SIGKILL");
}

export async function startHost({ fixturePort }) {
  const child = spawn(process.execPath, ["--no-warnings", "--import", guard, bundle], {
    env: { PATH: process.env.PATH, HOME: process.env.HOME, MYCONTEXTS_TEST_FIXTURE_PORT: String(fixturePort) },
    stdio: ["pipe", "pipe", "pipe"],
  });
  running.add(child);
  child.once("exit", () => running.delete(child));
  let log = "";
  child.stderr.setEncoding("utf8").on("data", text => {
    log = (log + text).slice(-2_000_000);
    if (process.env.MYCONTEXTS_TEST_LOG) process.stderr.write(text);
  });
  child.stdin.on("error", () => { /* Reported through the exit of the process. */ });
  const exited = once(child, "exit").then(([code, signal]) => ({ code, signal }));
  const waiting = new Map();
  const ports = new Map();
  let nextId = 0;
  let ready;
  const isReady = new Promise((resolve, reject) => {
    ready = resolve;
    exited.then(({ code, signal }) => reject(new Error(`The PDR host ended (${signal ?? code})\n${log.slice(-3000)}`)));
  });
  isReady.catch(() => {});
  readFrames(child.stdout, frame => {
    if (frame.type === "ready") return ready();
    if (frame.type === "installed") return;
    if (frame.type === "message") return ports.get(frame.client)?.postMessage(frame.message);
    const { resolve, reject } = waiting.get(frame.id);
    waiting.delete(frame.id);
    if (frame.type === "result") resolve(frame.result);
    else reject(new Error(frame.error));
  }).catch(() => { /* A killed process can leave half a message. */ });
  exited.then(({ code, signal }) => {
    for (const { reject } of waiting.values()) reject(new Error(`The PDR host ended (${signal ?? code})`));
    waiting.clear();
    for (const port of ports.values()) port.close();
  });

  function command(type, details = {}) {
    const id = ++nextId;
    return new Promise((resolve, reject) => {
      waiting.set(id, { resolve, reject });
      child.stdin.write(encodeFrame({ ...details, id, type }));
    });
  }

  await isReady;
  return {
    child,
    exited,
    command,
    log: () => log,
    // A separate copy of the proxy module for each client, as each window has its own.
    async connect(client = "main") {
      const { port1, port2 } = new MessageChannel();
      ports.set(client, port2);
      port2.on("message", message => command("message", { client, message }).catch(error => {
        if (child.exitCode === null && child.signalCode === null) port2.emit("refused", error);
      }));
      const module = await import(`${import.meta.resolve("perspectives-proxy")}?client=${++proxyCount}`);
      const refused = new Promise((_, reject) => port2.once("refused", reject));
      refused.catch(() => {});
      module.configurePDRproxy("messagePortChannel", { messagePort: port1 });
      await command("connect", { client });
      return { proxy: await module.PDRproxy, handler: await module.SharedWorkerChannelPromise, refused, close: () => port1.close() };
    },
    async stop() {
      await command("stop");
      const { code } = await exited;
      if (code !== 0) throw new Error(`The PDR host stopped with code ${code}`);
    },
    async kill() {
      child.kill("SIGKILL");
      return exited;
    },
  };
}
