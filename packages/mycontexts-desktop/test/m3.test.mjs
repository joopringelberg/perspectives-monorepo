// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

/* global document -- in functions that run in a window */

// Acceptance test of milestone M3 in PLAN.md: quitting, crashing, sleeping and upgrading are safe.
// Works in the real application, with an installation that was made by the version of milestone M2.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { existsSync } from "node:fs";
import { mkdtemp, readFile, rm, stat, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { DatabaseSync } from "node:sqlite";
import { after, afterEach, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, URL } from "node:url";
import { stableNames } from "./account.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { killRemainingHosts, startHost } from "./host-client.mjs";
import { startModelRepository } from "./model-repository.mjs";
import { openContext, typeText } from "./screens.mjs";

const fixture = fileURLToPath(new URL("./fixtures/made-by-m2.tar.xz", import.meta.url));
let root, file, repository, id, contents;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-m3-"));
  execFileSync("/usr/bin/tar", ["xf", fixture, "-C", root]);
  file = join(root, "data", "installation.mycontexts");
  contents = JSON.parse(await readFile(join(root, "contents.json"), "utf8"));
  // The keychain of the previous version cannot be used: it only gives its items to the program that
  // stored them, and until the application is signed each build is another program.
  const { publicKey: signingPublicKey, privateKey: signingPrivateKey, ...transportKeys } = contents.keys;
  const keychain = join(root, "test.keychain");
  execFileSync("/usr/bin/security", ["create-keychain", "-p", "synthetic-test-password", keychain]);
  execFileSync("/usr/bin/security", [
    "add-generic-password", "-A", "-s", "domains.perspectives.mycontexts.desktop-development", "-a", contents.user,
    "-w", JSON.stringify({ signingPublicKey, signingPrivateKey, ...transportKeys }), keychain,
  ]);
  repository = await startModelRepository();
  id = stableNames(repository.mapping());
});
afterEach(async () => {
  killRemainingApps();
  killRemainingHosts();
  await rm(join(root, "disk-full"), { force: true });
});
after(async () => {
  await repository?.close();
  if (root) await rm(root, { recursive: true, force: true });
});

const start = () => startApp({ directory: root, repository });

async function open() {
  const app = await start();
  const window = app.window("main");
  await window.waitForText("History");
  return { app, window };
}

const setMessage = (window, text) =>
  window.pdr("setProperty", contents.invitation, id("Invitation$External$Message"), text, id("Invitation$Inviter"));

const readMessage = window => window.run(async (role, property, roleType) => {
  const pdr = await window.pdr;
  return new Promise((resolve, reject) => pdr.getProperty(role, property, roleType, values => resolve(values[0]), true, reject));
}, contents.invitation, id("Invitation$External$Message"), `${id("Invitation")}$External`);

const field = () => `[id="${id("Invitation$External$Message")}_${contents.invitation}"]`;
const shownMessage = window => window.run(selector => document.querySelector(selector)?.value, field());

function stoppedCleanly() {
  const db = new DatabaseSync(file, { readOnly: true });
  try {
    return db.prepare("SELECT clean FROM installation").get().clean === 1;
  } finally {
    db.close();
  }
}

const isAlive = pid => {
  try {
    return process.kill(pid, 0);
  } catch {
    return false;
  }
};

test("an installation made by the previous version opens after an upgrade", async () => {
  const before = new DatabaseSync(file);
  assert.equal(before.prepare("PRAGMA user_version").get().user_version, 1, "the file has the previous form");
  before.close();

  let { app, window } = await open();
  assert.equal(await readMessage(window), "Written by the previous version");
  const bytes = await window.run(async (role, property) => {
    const file = await (await window.pdr).getFile(role, property);
    return [file.name, ...new Uint8Array(await file.arrayBuffer())];
  }, contents.invitation, id("Invitation$External$SerialisedInvitation"));
  assert.deepEqual(bytes, ["previous.bin", ...Uint8Array.from({ length: 100_000 }, (_, index) => index * 7 % 251)]);
  assert.equal(await window.run(() => document.getElementById("business-theme").media), "not all", "the classic theme is used");
  await setMessage(window, "Written after the upgrade");
  await app.quit();

  ({ app, window } = await open());
  assert.equal(await readMessage(window), "Written after the upgrade");
  await app.quit();
});

test("quitting directly after a change loses nothing, and nothing is written afterwards", async () => {
  let { app, window } = await open();
  for (let round = 1; round <= 10; round++) {
    const invitation = await openContext(app, window, contents.invitation);
    // Typed, but the field still has the focus.
    const typed = `typed in round ${round}`;
    await typeText(invitation, field(), typed);
    // Sent, but not yet carried out.
    const created = `last name ${round}`;
    await window.run(async (person, property, role, text, system, ctype, roleType, user) => {
      const pdr = await window.pdr;
      for (let count = 0; count < 5; count++) void pdr.createContext({ ctype, rollen: {}, externeProperties: {} }, roleType, system, user);
      void pdr.setProperty(person, property, text, role);
    }, `def:#${contents.user}`, id("Identifiable$LastName"), id("SocialEnvironment$SystemUser"), created,
      contents.system, id("Invitation"), id("PerspectivesSystem$OutgoingInvitations"), id("PerspectivesSystem$User"));
    const { pid } = await app.status();
    await app.quit();

    assert.equal(isAlive(pid), false, "the PDR has ended");
    assert.equal(stoppedCleanly(), true);
    if (round === 1) {
      const { mtimeMs, size } = await stat(file);
      await delay(3000);
      const later = await stat(file);
      assert.deepEqual([later.mtimeMs, later.size], [mtimeMs, size]);
    }
    ({ app, window } = await open());
    assert.equal(await readMessage(window), typed);
    const [name, invitations] = await window.run(async (person, property, roleType, system, invitations) => {
      const pdr = await window.pdr;
      const once = request => new Promise((resolve, reject) => { request(resolve, reject); });
      return [
        (await once((resolve, reject) => pdr.getProperty(person, property, roleType, resolve, true, reject)))[0],
        (await once((resolve, reject) => pdr.getRol(system, invitations, resolve, true, reject))).length,
      ];
    }, `def:#${contents.user}`, id("Identifiable$LastName"), id("TheWorld$PerspectivesUsers"),
      contents.system, id("PerspectivesSystem$OutgoingInvitations"));
    assert.equal(name, created);
    assert.equal(invitations, 1 + 5 * round);
    assert.doesNotMatch(app.log(), /did not stop cleanly/);
  }
  await app.quit();
});

test("a failed save is shown, can be tried again, and is not a clean stop", async () => {
  let { app, window } = await open();
  const full = join(root, "disk-full");

  // While working.
  const before = await readMessage(window);
  await writeFile(full, "");
  const refused = setMessage(window, "refused").then(() => "accepted", () => "refused");
  let question = await app.question();
  assert.match(question.text, /disk is full/);
  assert.equal(question.buttons.length, 2);
  await app.choose(0);
  question = await app.question();
  assert.match(question.text, /disk is full/, "it is still full");
  assert.equal(await refused, "refused");
  assert.equal(app.openQuestions(), 0, "one question at a time");
  // A new PDR goes on with everything before the change that failed.
  const { pid } = await app.status().catch(() => ({}));
  await rm(full);
  await app.choose(0);
  await window.waitFor("another PDR", async () => {
    const status = await app.status();
    return status.pid !== pid && Object.keys(status.clients).length === 1;
  });
  await window.waitForText("History");
  assert.equal(await readMessage(window), before);
  await setMessage(window, "saved again");
  assert.equal(await readMessage(window), "saved again");

  // While quitting.
  await writeFile(full, "");
  app.startQuitting();
  question = await app.question();
  assert.match(question.text, /disk is full/);
  await rm(full);
  await app.choose(0);
  assert.equal((await app.exited).code, 0);
  assert.equal(stoppedCleanly(), true);

  // The user can give up.
  ({ app, window } = await open());
  assert.equal(await readMessage(window), "saved again");
  await writeFile(full, "");
  app.startQuitting();
  await app.question();
  await app.choose(1);
  await app.exited;
  await rm(full);
  assert.equal(stoppedCleanly(), false);
  ({ app, window } = await open());
  assert.match(app.log(), /did not stop cleanly/);
  assert.equal(await readMessage(window), "saved again");
  await app.quit();
});

test("the PDR is started again after a crash and the windows recover", async () => {
  const { app, window } = await open();
  const second = await openContext(app, window, contents.invitation);
  await second.waitFor("the form", async () => await shownMessage(second) !== undefined);
  await setMessage(window, "before the crash");
  await window.pdr("save");

  const { pid } = await app.status();
  process.kill(pid, "SIGKILL");
  await window.waitFor("another PDR", async () => {
    const status = await app.status();
    return status.pid !== pid && Object.keys(status.clients).length === 2;
  });
  await window.waitForText("History");
  assert.doesNotMatch(await window.text(), /Install/);
  await second.waitFor("the same context", async () => await shownMessage(second) === "before the crash");
  await setMessage(window, "after the crash");
  await second.waitFor("changes to arrive again", async () => await shownMessage(second) === "after the crash");

  // It is not started again forever. These crashes can also happen while it is starting.
  let last = pid;
  for (let crash = 2; crash <= 4; crash++) {
    last = await window.waitFor("the next PDR", async () => {
      const status = await app.status();
      return status.pid !== last && status.pid;
    });
    process.kill(last, "SIGKILL");
  }
  await window.waitForText("MyContexts has stopped working");
  await second.waitForText("MyContexts has stopped working");
  await app.quit();
  assert.equal(stoppedCleanly(), false);
});

test("the installation cannot be opened twice at the same time", async () => {
  const { app, window } = await open();
  await window.minimize();
  await window.waitFor("the window to be minimized", () => window.isMinimized());
  const second = await start();
  assert.equal((await second.exited).code, 0);
  await window.waitFor("the window to be shown", async () => !await window.isMinimized());
  assert.deepEqual(await app.windows(), ["main"]);

  const host = await startHost({ fixturePort: repository.port });
  await assert.rejects(host.command("open", { path: file, mode: "open" }), /in use by another copy/);
  await host.kill();

  // Opening the application while it is still saving.
  await setMessage(window, "just before quitting");
  app.startQuitting();
  const next = await start();
  await next.window("main").waitForText("History");
  assert.equal((await app.exited).code, 0);
  assert.equal(await readMessage(next.window("main")), "just before quitting");

  // The application itself crashes: its PDR saves and makes way.
  await setMessage(next.window("main"), "just before the crash");
  next.kill();
  await next.exited;
  const { app: last, window: lastWindow } = await open();
  assert.equal(await readMessage(lastWindow), "just before the crash");
  assert.doesNotMatch(last.log(), /did not stop cleanly/);
  await last.quit();
});

test("the application works after it has stood still, as during sleep", async () => {
  const { app, window } = await open();
  const second = await openContext(app, window, contents.invitation);
  await second.waitFor("the form", async () => await shownMessage(second) !== undefined);
  const { pid } = await app.status();
  for (const signal of ["SIGSTOP", "SIGCONT"]) {
    process.kill(app.pid, signal);
    process.kill(pid, signal);
    if (signal === "SIGSTOP") await delay(20_000);
  }
  await setMessage(window, "after sleep");
  await second.waitFor("the change", async () => await shownMessage(second) === "after sleep");
  assert.equal((await app.status()).pid, pid, "the same PDR goes on");

  // A PDR that stays busy: the user decides whether to wait.
  process.kill(pid, "SIGSTOP");
  app.startQuitting();
  const question = await app.question();
  assert.equal(question.buttons.length, 2);
  process.kill(pid, "SIGCONT");
  await app.choose(0);
  assert.equal((await app.exited).code, 0);
  assert.equal(stoppedCleanly(), true);
  assert.equal(existsSync(join(root, "data", "show")), false);
});

test("nothing outside the recording was read", () => {
  assert.deepEqual([...repository.missing], []);
});
