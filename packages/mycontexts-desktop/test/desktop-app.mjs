// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Starts the real desktop application with its own data, keychain and model repository, and operates
// its windows. Needs a macOS desktop session.

/* global DataTransfer, document, Event, File -- in functions that run in a window */

import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import process from "node:process";
import { createInterface } from "node:readline";
import { clearTimeout, setTimeout } from "node:timers";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, URL } from "node:url";

const target = process.env.CARGO_TARGET_DIR ?? fileURLToPath(new URL("../src-tauri/target", import.meta.url));
const running = new Set();

export function killRemainingApps() {
  for (const child of running) child.kill("SIGKILL");
}

// Functions that run in a window. They can only use what they receive.
const actions = {
  text: () => document.body.innerText,
  // Clicks what a user would recognise by its text.
  click(text, selector) {
    const found = [...document.querySelectorAll(selector)].find(element => element.textContent.trim().includes(text) && element.offsetParent !== null);
    if (!found) return false;
    found.click();
    return true;
  },
  fill(selector, value) {
    const input = document.querySelector(selector);
    if (!input) return false;
    // React only notices a value that is set past its own bookkeeping.
    Object.getOwnPropertyDescriptor(Object.getPrototypeOf(input), "value").set.call(input, value);
    input.dispatchEvent(new Event("input", { bubbles: true }));
    return true;
  },
  choose(selector, name, type, content) {
    const input = document.querySelector(selector);
    if (!input) return false;
    const transfer = new DataTransfer();
    transfer.items.add(new File([content], name, { type }));
    input.files = transfer.files;
    input.dispatchEvent(new Event("change", { bubbles: true }));
    return true;
  },
};

export async function startApp({ directory, repository }) {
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

  function windowClient(label) {
    const run = (script, ...parameters) => command({ type: "run", window: label, script: String(script), parameters });
    const act = (name, ...parameters) => run(`({ ${actions[name].toString().replace(/^(?!async |function|\w+\()/, `${name}: `)} }).${name}`, ...parameters);
    const window = {
      label,
      run,
      text: () => act("text"),
      async waitFor(what, attempt, limit = 30_000) {
        const end = Date.now() + limit;
        let last;
        while (Date.now() < end) {
          try {
            const result = await attempt();
            if (result) return result;
            last = undefined;
          } catch (error) {
            last = error;
          }
          await delay(100);
        }
        const text = await window.text().catch(String);
        throw new Error(`${label}: waited ${limit} ms for ${what}${last ? ` (${last.message})` : ""}. The window shows:\n${text}\n${log.slice(-2000)}`);
      },
      // A theme can show texts in capitals.
      waitForText: (text, limit) => window.waitFor(`"${text}"`, async () => (await window.text()).toLowerCase().includes(text.toLowerCase()), limit),
      click: (text, selector = "button, a, [role=button], label", limit) => window.waitFor(`"${text}" to click`, () => act("click", text, selector), limit),
      fill: (selector, value) => window.waitFor(`${selector} to fill`, () => act("fill", selector, value)),
      choose: (selector, name, type, content) => window.waitFor(`${selector} to choose a file`, () => act("choose", selector, name, type, content)),
      // Uses the connection that MyContexts itself uses in this window.
      pdr: (method, ...parameters) => run(async (name, values) => (await window.pdr)[name](...values), method, parameters),
      close: () => command({ type: "close", window: label }),
      minimize: () => command({ type: "minimize", window: label }),
      isMinimized: () => command({ type: "minimized", window: label }),
    };
    return window;
  }

  return {
    paths,
    log: () => log,
    exited,
    window: windowClient,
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
    choose: button => command({ type: "choose", button }),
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
