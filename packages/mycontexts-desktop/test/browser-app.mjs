// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

/* global document -- in functions that run in a window */

// MyContexts in Chrome, with a profile of its own that is thrown away. It is operated through the
// DevTools protocol, and every host name leads to the local servers of the test.

import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdir, readFile, rm } from "node:fs/promises";
import { join } from "node:path";
import process from "node:process";
import { setTimeout as delay } from "node:timers/promises";
import { windowClient } from "./window-client.mjs";

const { WebSocket } = globalThis;
const CHROME = process.env.CHROME ?? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const running = new Set();

export function killRemainingBrowsers() {
  for (const child of running) child.kill("SIGKILL");
}

async function devToolsAddress(profile, exited) {
  let ended = false;
  exited.then(() => { ended = true; });
  for (let count = 0; count < 300 && !ended; count++) {
    try {
      const [port, path] = (await readFile(join(profile, "DevToolsActivePort"), "utf8")).split("\n");
      if (path) return `ws://127.0.0.1:${port}${path}`;
    } catch { /* Not there yet. */ }
    await delay(50);
  }
  throw new Error("Chrome did not start");
}

// line is the connection of this installation to the test network.
export async function startBrowser({ directory, line }) {
  const profile = join(directory, "profile");
  await mkdir(profile, { recursive: true });
  await rm(join(profile, "DevToolsActivePort"), { force: true });
  const child = spawn(CHROME, [
    "--headless=new", "--window-size=1280,900", "--remote-debugging-port=0", `--user-data-dir=${profile}`,
    "--no-first-run", "--no-default-browser-check", "--disable-background-networking", "--disable-component-update", "--disable-sync",
    "--use-mock-keychain", "--password-store=basic", "--disable-features=OptimizationHints,MediaRouter",
    `--host-resolver-rules=${line.resolverRules}`, "--ignore-certificate-errors", "about:blank",
  ], { stdio: ["ignore", "ignore", "pipe"] });
  running.add(child);
  const exited = once(child, "exit").then(() => { running.delete(child); });
  child.stderr.resume();

  const socket = new WebSocket(await devToolsAddress(profile, exited));
  await new Promise((resolve, reject) => {
    socket.onopen = resolve;
    socket.onerror = () => reject(new Error("No connection with Chrome"));
  });
  let log = "";
  let nextId = 0;
  const waiting = new Map();
  const sessions = new Map();
  exited.then(() => {
    for (const { reject } of waiting.values()) reject(new Error("The browser ended"));
    waiting.clear();
  });
  function send(method, params = {}, sessionId) {
    const id = ++nextId;
    return new Promise((resolve, reject) => {
      waiting.set(id, { resolve, reject });
      socket.send(JSON.stringify({ id, method, params, sessionId }));
    });
  }
  function describe({ value, description }) {
    return value === undefined ? description : String(value);
  }
  socket.onmessage = ({ data }) => {
    const { id, result, error, method, params, sessionId } = JSON.parse(data);
    if (id) {
      const { resolve, reject } = waiting.get(id);
      waiting.delete(id);
      return error ? reject(new Error(error.message)) : resolve(result);
    }
    if (method === "Runtime.consoleAPICalled") {
      log = `${log}${params.args.map(describe).join(" ")}\n`.slice(-5_000_000);
      if (process.env.MYCONTEXTS_TEST_LOG) process.stderr.write(`[browser] ${params.args.map(describe).join(" ")}\n`);
    } else if (method === "Runtime.exceptionThrown") {
      const { text, exception } = params.exceptionDetails;
      // Without the internet, the font of the theme cannot be fetched.
      if (!exception?.description?.includes("Failed to fetch")) log += `${text} ${exception?.description ?? exception?.value ?? ""}\n`;
    } else if (method === "Target.attachedToTarget") {
      if (params.targetInfo.type === "page") sessions.set(params.targetInfo.targetId, params.sessionId);
      send("Runtime.enable", {}, params.sessionId).catch(() => {});
    } else if (method === "Target.detachedFromTarget") {
      for (const [target, session] of sessions) if (session === params.sessionId) sessions.delete(target);
    } else if (method === "Inspector.targetCrashed") {
      log += `A page crashed: ${sessionId}\n`;
    }
  };
  // Includes the shared worker with the PDR, for its messages.
  await send("Target.setAutoAttach", { autoAttach: true, waitForDebuggerOnStart: false, flatten: true, filter: [{ type: "browser", exclude: true }, { type: "tab", exclude: true }, {}] });

  const downloads = join(directory, "downloads");
  await mkdir(downloads, { recursive: true });
  await send("Browser.setDownloadBehavior", { behavior: "allow", downloadPath: downloads });

  const window = target => windowClient(target, async (script, parameters) => {
    const expression = `(${script})(...${JSON.stringify(parameters)})`;
    const session = sessions.get(target);
    if (!session) throw new Error("This page is closed");
    const expired = delay(30_000, undefined, { ref: false }).then(() => { throw new Error("No answer from the page within 30 seconds"); });
    const { result, exceptionDetails } = await Promise.race([
      send("Runtime.evaluate", { expression, awaitPromise: true, returnByValue: true, userGesture: true }, session), expired,
    ]);
    if (exceptionDetails) throw new Error(exceptionDetails.exception?.description ?? exceptionDetails.exception?.value ?? exceptionDetails.text);
    return result.value;
  }, () => log);

  return {
    log: () => log,
    downloads,
    window,
    windows: async () => [...sessions.keys()],
    async open(address = "https://mycontexts.com/") {
      const { targetId } = await send("Target.createTarget", { url: address });
      const page = window(targetId);
      await page.waitFor("the page", () => page.run(() => document.readyState === "complete" && document.URL !== "about:blank"));
      return page;
    },
    async close() {
      send("Browser.close").catch(() => {});
      await exited;
    },
    async kill() {
      child.kill("SIGKILL");
      await exited;
    },
  };
}
