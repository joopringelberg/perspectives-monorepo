// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Starts the real desktop application with its own data, keychain and model repository, and operates
// its windows. Needs a macOS desktop session.

import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import process from "node:process";
import { createInterface } from "node:readline";
import { clearTimeout, setTimeout } from "node:timers";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, URL } from "node:url";
import { windowClient } from "./window-client.mjs";

const target = process.env.CARGO_TARGET_DIR ?? fileURLToPath(new URL("../src-tauri/target", import.meta.url));
const running = new Set();

export function killRemainingApps() {
  for (const child of running) child.kill("SIGKILL");
}

// line is the connection of this installation to the network of test-network.mjs, if there is one.
// settings are for test_setting in desktop.rs.
export async function startApp({ directory, repository, line, settings = {} }) {
  const paths = { data: join(directory, "data"), keychain: join(directory, "test.keychain"), downloads: join(directory, "downloads") };
  await mkdir(paths.downloads, { recursive: true });
  const child = spawn(join(target, "debug", "mycontexts-desktop-spike"), [], {
    env: {
      PATH: process.env.PATH, HOME: process.env.HOME,
      MYCONTEXTS_TEST_DRIVER: "1",
      MYCONTEXTS_TEST_DIRECTORY: paths.data,
      MYCONTEXTS_TEST_KEYCHAIN: paths.keychain,
      MYCONTEXTS_TEST_DOWNLOADS: paths.downloads,
      MYCONTEXTS_TEST_NODE_IMPORT: new URL("./fixture-network.mjs", import.meta.url).href,
      MYCONTEXTS_TEST_FIXTURE_PORT: String(repository.port),
      MYCONTEXTS_TEST_FAULTS: directory,
      ...Object.fromEntries(Object.entries(settings).map(([name, value]) => [`MYCONTEXTS_TEST_${name}`, value])),
      ...line && { MYCONTEXTS_TEST_LINE: String(line.port), NODE_EXTRA_CA_CERTS: line.certificatePath },
    },
    stdio: ["pipe", "pipe", "pipe"],
  });
  running.add(child);
  let log = "";
  child.stderr.setEncoding("utf8").on("data", text => {
    log = (log + text).slice(-5_000_000);
    if (process.env.MYCONTEXTS_TEST_LOG) process.stderr.write(text);
  });
  child.stdin.on("error", () => { /* Reported through the exit of the process. */ });
  const waiting = new Map();
  const questions = [];
  const exited = once(child, "exit").then(([code, signal]) => {
    running.delete(child);
    for (const { reject } of waiting.values()) reject(new Error(`The application ended (${signal ?? code})\n${log.slice(-3000)}`));
    waiting.clear();
    return { code, signal };
  });
  createInterface({ input: child.stdout }).on("line", line => {
    const { id, value, error, question } = JSON.parse(line);
    if (question) return void questions.push(question);
    const request = waiting.get(id);
    waiting.delete(id);
    if (error) request?.reject(new Error(error));
    else request?.resolve(value);
  });

  let nextId = 0;
  function command(details, limit = 30_000) {
    const id = ++nextId;
    return new Promise((resolve, reject) => {
      const timer = setTimeout(() => {
        waiting.delete(id);
        reject(new Error(`No answer to ${details.type} within ${limit} ms`));
      }, limit);
      const settle = finish => value => {
        clearTimeout(timer);
        finish(value);
      };
      waiting.set(id, { resolve: settle(resolve), reject: settle(reject) });
      child.stdin.write(`${JSON.stringify({ ...details, id })}\n`);
    });
  }

  const window = label => ({
    ...windowClient(label, (script, parameters) => command({ type: "run", window: label, script, parameters }), () => log),
    close: () => command({ type: "close", window: label }),
    minimize: () => command({ type: "minimize", window: label }),
    isMinimized: () => command({ type: "minimized", window: label }),
  });

  return {
    paths,
    log: () => log,
    exited,
    window,
    windows: () => command({ type: "windows" }),
    status: () => command({ type: "status" }),
    pid: child.pid,
    kill: () => child.kill("SIGKILL"),
    // The next question to the user, outside the windows.
    async question(limit = 40_000) {
      for (const end = Date.now() + limit; Date.now() < end; await delay(50)) {
        if (questions.length > 0) return questions.shift();
      }
      throw new Error(`No question within ${limit} ms\n${log.slice(-2000)}`);
    },
    openQuestions: () => questions.length,
    // The position of the button, or the path of a file or folder.
    choose: choice => command({ type: "choose", choice }),
    // As the Quit command in the menu. Does not wait until the application has ended.
    startQuitting() {
      child.stdin.write(`${JSON.stringify({ id: ++nextId, type: "quit" })}\n`);
    },
    async quit() {
      this.startQuitting();
      const result = await Promise.race([exited, delay(45_000, undefined, { ref: false }).then(() => { throw new Error("The application does not quit"); })]);
      if (result.code !== 0) throw new Error(`The application ended with ${result.signal ?? result.code}\n${log.slice(-3000)}`);
    },
  };
}
