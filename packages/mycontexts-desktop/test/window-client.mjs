// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Operates one window with MyContexts, in the desktop application or in a browser.

/* global DataTransfer, document, Event, File, MouseEvent -- in functions that run in a window */

import { setTimeout as delay } from "node:timers/promises";

// Functions that run in a window. They can only use what they receive.
const actions = {
  text: () => document.body.innerText,
  // Clicks what a user would recognise by its text.
  click(text, selector) {
    const found = [...document.querySelectorAll(selector)].find(element => element.textContent.trim().includes(text) && element.offsetParent !== null);
    if (!found) return false;
    if (found.click) found.click();
    else found.dispatchEvent(new MouseEvent("click", { bubbles: true }));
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

// evaluate runs the text of a function with parameters in the window and returns its result.
export function windowClient(label, evaluate, log) {
  const run = (script, ...parameters) => evaluate(String(script), parameters);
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
      throw new Error(`${label}: waited ${limit} ms for ${what}${last ? ` (${last.message})` : ""}. The window shows:\n${text}\n${log().slice(-2000)}`);
    },
    // A theme can show texts in capitals.
    waitForText: (text, limit) => window.waitFor(`"${text}"`, async () => (await window.text()).toLowerCase().includes(text.toLowerCase()), limit),
    click: (text, selector = "button, a, [role=button], label", limit) => window.waitFor(`"${text}" to click`, () => act("click", text, selector), limit),
    fill: (selector, value) => window.waitFor(`${selector} to fill`, () => act("fill", selector, value)),
    choose: (selector, name, type, content) => window.waitFor(`${selector} to choose a file`, () => act("choose", selector, name, type, content)),
    // Uses the connection that MyContexts itself uses in this window.
    pdr: (method, ...parameters) => run(async (name, values) => (await window.pdr)[name](...values), method, parameters),
  };
  return window;
}
