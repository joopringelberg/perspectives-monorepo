// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M8 in PLAN.md: moving an existing browser installation to the desktop.
// Anna uses MyContexts in Chrome and moves to the desktop application. Bram stays in Chrome. See
// m4.test.mjs for their network.

/* global crypto, document, File, indexedDB, location, window -- in functions that run in a window */

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { mkdtemp, readdir, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { after, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { stableNames } from "./account.mjs";
import { killRemainingBrowsers, startBrowser } from "./browser-app.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { startModelRepository } from "./model-repository.mjs";
import { acceptInvitation, finishInstallation, getProperty, invite, openInstaller, signUp } from "./screens.mjs";
import { startNetwork } from "./test-network.mjs";
import { startTask } from "../host/backups.mjs";
import { InstallationFile } from "../host/installation-file.mjs";
import { createDatabaseFactory } from "../host/pouch-storage.mjs";

const PASSPHRASE = "correct horse battery staple";
const LIMIT = 60_000;
const FILE_SIZE = 5_000_000;
const anna = { name: "anna" }, bram = { name: "bram" }, mac = { name: "mac" };
let root, repository, network, id, bs, digest;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-m8-"));
  repository = await startModelRepository();
  network = await startNetwork({ repository });
  id = stableNames(repository.mapping());
  bs = stableNames(repository.mapping("zjuzxbqpgc"), "model://perspectives.domains#BrokerServices");
  for (const person of [anna, bram, mac]) person.line = await network.addLine();
});
after(async () => {
  killRemainingApps();
  killRemainingBrowsers();
  await network?.close();
  await repository?.close();
  if (root && !process.env.MYCONTEXTS_TEST_KEEP) await rm(root, { recursive: true, force: true });
});

async function openBrowser(person) {
  person.app = await startBrowser({ directory: join(root, person.name), line: person.line });
  person.window = await person.app.open();
}

const setMessage = (person, text) =>
  person.window.pdr("setProperty", anna.invitation, id("Invitation$External$Message"), text, id("Invitation$Inviter"));
const getMessage = person => getProperty(person.window, anna.invitation, id("Invitation$External$Message"), `${id("Invitation")}$External`);
const lastName = () => id("Identifiable$LastName");
const setLastName = (person, name) => person.window.pdr("setProperty", person.user, lastName(), name, id("SocialEnvironment$SystemUser"));
const getLastName = (person, other) => getProperty(person.window, other.user, lastName(), id("TheWorld$PerspectivesUsers"));
const receives = (person, what, text) => person.window.waitFor(`"${text}"`, async () => await what() === text, LIMIT);

const digestOfFile = person => person.window.run(async (invitation, property) => {
  const content = await (await (await window.pdr).getFile(invitation, property)).arrayBuffer();
  return `${content.byteLength} ${new Uint8Array(await crypto.subtle.digest("SHA-256", content))}`;
}, anna.invitation, id("Invitation$External$SerialisedInvitation"));

async function download(person, test) {
  return person.window.waitFor("the downloaded file", async () => {
    const name = (await readdir(person.app.downloads)).find(name => !name.endsWith(".crdownload") && test(name));
    return name && join(person.app.downloads, name);
  });
}

// The settings outside the databases, and a way to change them as another version or installation would.
const setting = (window, method, ...parameters) => window.run(async (method, parameters) => {
  const request = indexedDB.open("keyval-store");
  const db = await new Promise((resolve, reject) => Object.assign(request, { onsuccess: () => resolve(request.result), onerror: () => reject(request.error) }));
  const answer = db.transaction("keyval", "readwrite").objectStore("keyval")[method](...parameters);
  const result = await new Promise((resolve, reject) => Object.assign(answer, { onsuccess: () => resolve(answer.result), onerror: () => reject(answer.error) }));
  db.close();
  return result;
}, method, parameters);

// The current revision of all documents that the browser has, read without PouchDB.
const revisionsInBrowser = window => window.run(async () => {
  const wait = request => new Promise((resolve, reject) => Object.assign(request, { onsuccess: () => resolve(request.result), onerror: () => reject(request.error) }));
  const result = {};
  for (const { name } of await indexedDB.databases()) {
    if (!name.startsWith("_pouch_") || name.includes("-mrview-")) continue;
    const db = await wait(indexedDB.open(name));
    const documents = await wait(db.transaction("document-store").objectStore("document-store").getAll());
    result[name.slice("_pouch_".length)] = Object.fromEntries(documents.map(({ id, winningRev }) => [id, winningRev]));
    db.close();
  }
  return result;
});

async function showMove(window) {
  await window.run(() => { document.querySelector("#nav-dropdown").click(); });
  await window.click("Settings", "a");
  await window.click("Desktop app", "[role=tab]");
  await window.waitForText("you can move everything in this browser to it");
}

async function fillIn(window, passphrase = PASSPHRASE) {
  await window.fill("#movePassphrase", passphrase);
  await window.fill("#movePassphraseAgain", passphrase);
}

async function startMoving(window) {
  await window.click("Move to the desktop app", "button[type=submit]");
  await window.waitForText("After this you can no longer use MyContexts in this browser");
  await window.click("Move my MyContexts", "button");
}

test("two users in the browser work together", async () => {
  await Promise.all([[anna, "annaweb"], [bram, "bramweb"]].map(async ([person, device]) => {
    await openBrowser(person);
    await openInstaller(person.window, device);
    await person.window.click("Install", ".modal-footer button");
    await person.window.click("Download your MyContexts-passport");
    person.keyFile = await readFile(await download(person, name => name.endsWith("_keypair.json")), "utf8");
    await finishInstallation(person.window);
    person.user = await person.window.pdr("getPerspectivesUser");
    await signUp(person.app, person.window, bs);
  }));
  await setLastName(anna, "Anna");
  const invitation = await invite(anna.app, anna.window, id, "Shall we work together?");
  await acceptInvitation(bram.app, bram.window, id, invitation);
  anna.invitation = invitation.invitation;
  await setLastName(bram, "Bram");
  await receives(anna, () => getLastName(anna, bram), "Bram");

  await anna.window.run(async (invitation, property, inviter, size) => {
    const content = new Uint8Array(size);
    for (let at = 0; at < size; at += 65_536) crypto.getRandomValues(content.subarray(at, Math.min(at + 65_536, size)));
    await (await window.pdr).saveFile({ roleFileName: invitation, fileName: "dossier.pdf", mimeType: "application/pdf", propertyType: property },
      new File([content], "dossier.pdf", { type: "application/pdf" }), inviter);
  }, anna.invitation, id("Invitation$External$SerialisedInvitation"), id("Invitation$Inviter"), FILE_SIZE);
  digest = await digestOfFile(anna);
  assert.match(digest, new RegExp(`^${FILE_SIZE} `));
});

test("a move that fails or is cut off changes nothing", async () => {
  // The browser has kept the keys that it made itself.
  await showMove(anna.window);
  assert.ok(!(await anna.window.text()).includes("MyContexts-passport"));
  await fillIn(anna.window, "too short");
  await anna.window.click("Move to the desktop app", "button[type=submit]");
  await anna.window.waitForText("at least 12 characters.");

  await anna.window.run(() => { window.CompressionStream = class { constructor() { throw new Error("no room left"); } }; });
  await fillIn(anna.window);
  await startMoving(anna.window);
  await anna.window.waitForText("Your MyContexts has not moved", LIMIT);
  await anna.window.waitForText("no room left");
  await anna.window.click("Go on in this browser");
  await anna.window.waitForText("History", LIMIT);
  await setMessage(anna, "after a failure");
  await receives(bram, () => getMessage(bram), "after a failure");

  // The file has been made but never gets checked. Another window waits meanwhile.
  const stall = () => {
    window.DecompressionStream = class {
      readable = new window.ReadableStream();
      writable = new window.WritableStream({ write: () => new Promise(() => {}) });
    };
  };
  const other = await anna.app.open();
  await other.waitForText("History", LIMIT);
  for (const end of ["the page", "the browser"]) {
    await showMove(anna.window);
    await anna.window.run(stall);
    await fillIn(anna.window);
    await startMoving(anna.window);
    await other.waitForText("is being moved to the desktop app in another window", LIMIT);
    const late = await anna.app.open();
    await late.waitForText("is being moved to the desktop app in another window");
    await delay(5000);
    if (end === "the page") {
      await anna.window.run(() => { location.href = "about:blank"; });
      for (const page of [other, late]) await page.waitForText("History", LIMIT);
      anna.window = late;
    } else {
      await anna.app.kill();
      await openBrowser(anna);
      await anna.window.waitForText("History", LIMIT);
    }
    await setMessage(anna, `after losing ${end}`);
    await receives(bram, () => getMessage(bram), `after losing ${end}`);
    assert.equal(await digestOfFile(anna), digest);
  }
  assert.equal(await setting(anna.window, "get", "movedToDesktop"), undefined);
  assert.deepEqual((await readdir(anna.app.downloads)).filter(name => name.includes("backup")), []);
});

test("a user without a key file is told so before anything changes", async () => {
  // As in an installation for which the user supplied the key file.
  await setting(anna.window, "delete", "keyPair");
  const settings = await setting(anna.window, "getAllKeys");
  await showMove(anna.window);
  await anna.window.waitForText("To move, you need your MyContexts-passport");
  await anna.window.waitForText(`${anna.user.replace(/^.*#/, "")}_keypair.json`);
  await anna.window.waitForText("Can you not find it? Then nothing changes");
  const canStart = () => anna.window.run(() => !document.querySelector("#movePassphrase").form.querySelector("button[type=submit]").disabled);
  await fillIn(anna.window);
  assert.equal(await canStart(), false);

  await anna.window.choose("#formKeyFileUploadNotFirstInstallation", "keys.json", "application/json", bram.keyFile);
  await anna.window.waitFor("the button", canStart);
  await anna.window.click("Move to the desktop app", "button[type=submit]");
  await anna.window.waitForText("does not belong to your MyContexts in this browser");

  assert.deepEqual(await setting(anna.window, "getAllKeys"), settings);
  await setMessage(anna, "still in the browser");
  await receives(bram, () => getMessage(bram), "still in the browser");
});

test("the installation moves completely, and the browser never starts it again", async () => {
  // Messages wait on both sides.
  anna.line.cut();
  await anna.window.waitFor("the connection to be gone", () => !anna.line.connected());
  await setMessage(anna, "on its way during the move");
  await setLastName(bram, "Bram, waiting");
  await delay(3000);
  assert.equal(await getMessage(bram), "still in the browser");

  await anna.window.choose("#formKeyFileUploadNotFirstInstallation", "keys.json", "application/json", anna.keyFile);
  await fillIn(anna.window);
  await anna.window.waitFor("the button", () => anna.window.run(() => !document.querySelector("button[type=submit]").disabled));
  await startMoving(anna.window);
  await anna.window.waitForText("Your MyContexts has moved to the desktop app", 2 * LIMIT);
  const isMoveFile = name => name.endsWith("(move).mycontexts-backup");
  const first = await download(anna, isMoveFile);
  anna.line.restore();
  const other = await anna.app.open();
  await other.waitForText("Your MyContexts has moved to the desktop app", LIMIT);

  // Exactly what the browser has is in the file.
  const expected = await revisionsInBrowser(other);
  const target = join(root, "check");
  const { account, access } = await startTask("restore", { source: first, target, passphrase: PASSPHRASE }).result;
  assert.equal(account, anna.user.replace(/^.*#/, ""));
  assert.equal(access, "writable");
  const file = InstallationFile.open(target);
  const open = createDatabaseFactory(file);
  assert.deepEqual(file.databaseNames(), Object.keys(expected).sort());
  assert.ok(Object.keys(expected).length >= 8);
  for (const [name, revisions] of Object.entries(expected)) {
    const { results } = await open(name).changes();
    assert.deepEqual(Object.fromEntries(results.map(({ id, changes: [{ rev }] }) => [id, rev]).sort()), Object.fromEntries(Object.entries(revisions).sort()), name);
  }
  file.close();

  await anna.app.close();
  await openBrowser(anna);
  await anna.window.waitForText("Your MyContexts has moved to the desktop app");
  const reinstall = await anna.app.open("https://mycontexts.com/?reinstall");
  await reinstall.waitForText("Your MyContexts has moved to the desktop app");
  const manage = await anna.app.open("https://mycontexts.com/manage.html");
  await manage.waitForText("Remove your installation from this browser");
  assert.ok(!(await manage.text()).includes("Recompile"));
  await delay(6000);
  assert.equal(anna.line.connected(), false, "no connection with the broker");
  assert.equal(await getMessage(bram), "still in the browser");

  // The file got lost. It can be made again, with the same in it.
  await rm(first);
  await anna.window.click("Make the file again");
  await anna.window.choose("#formKeyFileUploadNotFirstInstallation", "keys.json", "application/json", anna.keyFile);
  await fillIn(anna.window);
  await anna.window.waitFor("the button", () => anna.window.run(() => !document.querySelector("button[type=submit]").disabled));
  await anna.window.click("Make the file again", "button[type=submit]");
  await anna.window.waitForText("Save the file again", LIMIT);
  anna.moved = await download(anna, isMoveFile);
  assert.deepEqual(await revisionsInBrowser(anna.window), expected);
});

test("the desktop application goes on with it and stays connected", async () => {
  mac.app = await startApp({ directory: join(root, mac.name), repository, line: mac.line });
  mac.window = mac.app.window("main");
  await mac.window.click("Open a backup");
  await mac.window.click("Choose backup");
  await mac.app.question();
  await mac.app.choose(anna.moved);
  await mac.window.waitForText(anna.moved);
  await mac.window.fill("#restorePassphrase", PASSPHRASE);
  await mac.window.click("Open", ".modal-footer button");
  await mac.window.waitForText("History", 2 * LIMIT);
  mac.user = await mac.window.pdr("getPerspectivesUser");
  assert.equal(mac.user, anna.user);
  assert.equal(await mac.window.pdr("getSystemIdentifier"), `${anna.user.replace(/^.*#/, "")}annaweb`);
  assert.equal(await digestOfFile(mac), digest);

  await receives(bram, () => getMessage(bram), "on its way during the move");
  await receives(mac, () => getLastName(mac, bram), "Bram, waiting");
  await setMessage(mac, "from the desktop");
  await receives(bram, () => getMessage(bram), "from the desktop");
  await setLastName(mac, "Anna, on the desktop");
  await receives(bram, () => getLastName(bram, mac), "Anna, on the desktop");
  await setLastName(bram, "Bram, to the desktop");
  await receives(mac, () => getLastName(mac, bram), "Bram, to the desktop");
  const queues = Object.values(await network.queues());
  assert.equal(queues.length, 2, "the desktop goes on with the queue of the browser");
  await mac.app.quit();

  mac.app = await startApp({ directory: join(root, mac.name), repository, line: mac.line });
  mac.window = mac.app.window("main");
  await mac.window.waitForText("History", LIMIT);
  await receives(mac, () => getMessage(mac), "from the desktop");
  await mac.app.quit();
});

test("private keys are in no file, and nothing outside this computer was contacted", async () => {
  const { privateKey, transportPrivateKey } = JSON.parse(decodeURIComponent(anna.keyFile));
  const secrets = [privateKey.d, transportPrivateKey.d, PASSPHRASE];
  const files = (await readdir(mac.app.paths.data, { withFileTypes: true })).filter(entry => entry.isFile()).map(({ name }) => join(mac.app.paths.data, name));
  for (const file of [...files, anna.moved]) {
    const content = await readFile(file);
    for (const secret of secrets) assert.equal(content.includes(Buffer.from(secret)), false, file);
  }
  for (const secret of secrets) assert.ok(!mac.app.log().includes(secret) && !anna.app.log().includes(secret));
  assert.deepEqual([...repository.missing], []);
  assert.doesNotMatch(mac.app.log(), /FIXTURE NETWORK REFUSED/);
});
