// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M2 in PLAN.md: MyContexts can be installed and used in the desktop app.
// Everything happens in the real application: its windows, the PDR process and a separate keychain.

/* global crypto, document, File, FocusEvent, indexedDB, localStorage, location, sessionStorage, setTimeout -- in functions that run in a window */

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { createHash } from "node:crypto";
import { mkdtemp, readdir, readFile, rename, rm, stat } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, afterEach, before, test } from "node:test";
import { stableNames } from "./account.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { startModelRepository } from "./model-repository.mjs";

const FILE_SIZE = 32 * 1024 * 1024;
const SOCIAL_ENVIRONMENT = "def:#TheSocialEnvironment";
const logs = [];
const shared = {};
let root, repository, id;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-m2-"));
  repository = await startModelRepository({ purpose: "M2" });
  id = stableNames(repository.mapping());
});
afterEach(killRemainingApps);
after(async () => {
  await repository?.close();
  if (root) await rm(root, { recursive: true, force: true });
});

const start = name => startApp({ directory: join(root, name), repository });
const sha256 = bytes => createHash("sha256").update(bytes).digest("hex");

async function quit(app) {
  await app.quit();
  logs.push(app.log());
}

async function openInstaller(app, deviceName) {
  const window = app.window("main");
  await window.waitForText("Welcome to MyContexts!");
  await window.click("Install");
  await window.fill("#formDeviceName", deviceName);
  return window;
}

async function finishInstallation(window) {
  await window.click("Start using MyContexts", "button", 90_000);
  await window.waitForText("History", 60_000);
}

const readDownload = async (app, window, matches) => {
  const name = await window.waitFor("the downloaded file", async () => {
    const names = (await readdir(app.paths.downloads)).filter(matches);
    if (names.length === 0) return undefined;
    // WebKit creates the file before it is complete.
    const { size } = await stat(join(app.paths.downloads, names[0]));
    return size > 0 ? names[0] : undefined;
  });
  let content = await readFile(join(app.paths.downloads, name));
  await window.waitFor("the download to finish", async () => {
    const next = await readFile(join(app.paths.downloads, name));
    const finished = next.length === content.length;
    content = next;
    return finished;
  });
  return { name, content };
};

// Opens a context as MyContexts itself does: in a new window.
async function openContext(app, window, externalRole) {
  const known = await app.windows();
  await window.run(role => { window.open(`${location.href.split("?")[0]}?opencontext=${encodeURIComponent(role)}`); }, externalRole);
  const label = await window.waitFor("a new window", async () => (await app.windows()).find(name => !known.includes(name)));
  return app.window(label);
}

// Follows a property in a window, as a screen does.
const follow = (window, name, role, property, roleType) => window.run(async (name, role, property, roleType) => {
  window[name] = [];
  await (await window.pdr).getProperty(role, property, roleType, values => window[name].push(values[0]));
}, name, role, property, roleType);
const followed = (window, name) => window.run(name => window[name], name);

test("a new account is installed through the screens", async () => {
  const app = await start("first");
  const window = await openInstaller(app, "firstmac");
  await window.click("Install", ".modal-footer button");
  await window.waitForText("MyContexts is being installed on this computer");
  await window.click("Download your MyContexts-passport");
  const { name, content } = await readDownload(app, window, name => name.endsWith("_keypair.json"));
  shared.user = name.replace("_keypair.json", "");
  shared.keyFile = content.toString();
  shared.keys = JSON.parse(decodeURIComponent(shared.keyFile));
  await finishInstallation(window);
  assert.equal(await window.pdr("getPerspectivesUser"), `def:#${shared.user}`);
  assert.equal(await window.pdr("getSystemIdentifier"), `${shared.user}firstmac`);
  await quit(app);
});

test("work done in the screens is there after reopening", async () => {
  let app = await start("first");
  let window = app.window("main");
  await window.waitForText("History");
  shared.system = `def:#${await window.pdr("getSystemIdentifier")}`;

  // The Address Book: add a person with the action in the text, and name yourself.
  const addressBook = await openContext(app, window, `${SOCIAL_ENVIRONMENT}$External`);
  const people = () => addressBook.run(() => document.querySelectorAll("input[id*='_def:#']").length);
  await addressBook.waitForText("Add another person");
  const before = await people();
  await addressBook.click("Add another person", "a");
  await addressBook.waitFor("another person in the table", async () => await people() > before);
  shared.people = await people();
  await window.pdr("setProperty", `def:#${shared.user}`, id("Identifiable$LastName"), "Desktop", id("SocialEnvironment$SystemUser"));

  // My System: create an invitation, open it, and write its message in the form.
  const mySystem = await openContext(app, window, `${shared.system}$External`);
  await mySystem.waitForText("Create a new invitation");
  const invitations = () => mySystem.run(async (system, type) => {
    const pdr = await window.pdr;
    const roles = await new Promise((resolve, reject) => pdr.getRol(system, type, resolve, true, reject));
    return Promise.all(roles.map(role => new Promise((resolve, reject) => pdr.getBinding(role, values => resolve(values[0]), true, reject))));
  }, shared.system, id("PerspectivesSystem$OutgoingInvitations"));
  await mySystem.click("clicking here", "a");
  [shared.invitation] = await mySystem.waitFor("an invitation", async () => {
    const found = await invitations();
    return found.length > 0 && found;
  });
  const invitation = await openContext(app, window, shared.invitation);
  shared.messageField = `[id="${id("Invitation$External$Message")}_${shared.invitation}"]`;
  await invitation.fill(shared.messageField, "Written in the form");
  await invitation.run(selector => { document.querySelector(selector).dispatchEvent(new FocusEvent("focusout", { bubbles: true })); }, shared.messageField);
  const readMessage = target => target.run(async (role, property, roleType) => {
    const pdr = await window.pdr;
    return new Promise((resolve, reject) => pdr.getProperty(role, property, roleType, values => resolve(values[0]), true, reject));
  }, shared.invitation, id("Invitation$External$Message"), `${id("Invitation")}$External`);
  await window.waitFor("the message to arrive", async () => await readMessage(window) === "Written in the form");

  // A setting that MyContexts keeps outside the PDR.
  await window.run(async () => { await window.__MYCONTEXTS_HOST__.keyValues.set("appearanceTheme", "classic"); });
  await quit(app);

  app = await start("first");
  window = app.window("main");
  await window.waitForText("History");
  assert.equal(await window.run(() => document.getElementById("business-theme").media), "not all", "the classic theme is used");
  assert.equal(await readMessage(window), "Written in the form");
  const reopened = await openContext(app, window, `${SOCIAL_ENVIRONMENT}$External`);
  await reopened.waitFor("the same people", async () => await reopened.run(() => document.querySelectorAll("input[id*='_def:#']").length) === shared.people);
  await quit(app);
});

test("two windows show each other's changes, and closing one leaves the other intact", async () => {
  const app = await start("first");
  const first = app.window("main");
  await first.waitForText("History");
  const property = id("Invitation$External$Message");
  const roleType = `${id("Invitation")}$External`;
  const role = id("Invitation$Inviter");
  const second = await openContext(app, first, shared.invitation);
  await second.waitFor("the message in the form", () => second.run((field, text) => document.querySelector(field)?.value === text, shared.messageField, "Written in the form"));
  await follow(first, "seenHere", shared.invitation, property, roleType);
  await follow(second, "seenThere", shared.invitation, property, roleType);

  await first.pdr("setProperty", shared.invitation, property, "From the first window", role);
  await second.waitFor("the change in the form of the second window",
    () => second.run((field, text) => document.querySelector(field)?.value === text, shared.messageField, "From the first window"));
  await second.pdr("setProperty", shared.invitation, property, "From the second window", role);
  await first.waitFor("the change of the second window", async () => (await followed(first, "seenHere")).at(-1) === "From the second window");

  const subscriptions = async () => Object.entries((await app.status()).clients);
  const open = await subscriptions();
  assert.equal(open.length, 2);
  assert.ok(open.every(([, count]) => count > 0));
  const [own] = open.filter(([client]) => client.startsWith("main#"));
  await second.close();
  await first.waitFor("the subscriptions of the closed window to end", async () => (await subscriptions()).length === 1);
  assert.deepEqual(await subscriptions(), [own], "the other window keeps its subscriptions");
  await first.pdr("setProperty", shared.invitation, property, "After closing", role);
  await first.waitFor("changes to keep arriving", async () => (await followed(first, "seenHere")).at(-1) === "After closing");

  // Links to other sites are for the browser; the window stays where it is.
  for (const target of ["", "_blank"]) {
    const link = `https://example.com/${target}`;
    await first.run((href, target) => { Object.assign(document.createElement("a"), { href, target }).click(); }, link, target);
    await first.waitFor("the link to be passed on", () => app.log().includes(`would open ${link} in the browser`));
  }
  assert.match(await first.run(() => location.href), /^tauri:/);
  assert.deepEqual(await app.windows(), ["main"]);

  // Reloading a window is closing and opening it at once.
  await first.run(() => { setTimeout(() => location.reload(), 0); });
  await first.waitFor("the reloaded window", async () => {
    const clients = await subscriptions();
    return clients.length === 1 && clients[0][0] !== own[0] && /history/i.test(await first.text());
  });
  await quit(app);
  assert.doesNotMatch(app.log(), /Could not (deliver|disconnect)/);
});

test("a file of 32 MiB is stored, reopened and saved unchanged", async () => {
  let app = await start("first");
  let window = app.window("main");
  await window.waitForText("History");
  const property = id("Invitation$External$SerialisedInvitation");
  const digest = await window.run(async (invitation, propertyType, role, size) => {
    const bytes = new Uint8Array(size);
    for (let index = 0; index < size; index += 65_536) crypto.getRandomValues(bytes.subarray(index, index + 65_536));
    const file = new File([bytes], "dossier of a client.bin", { type: "application/x-dossier" });
    await (await window.pdr).saveFile({ roleFileName: invitation, fileName: file.name, mimeType: file.type, propertyType }, file, role);
    return [...new Uint8Array(await crypto.subtle.digest("SHA-256", bytes))].map(byte => byte.toString(16).padStart(2, "0")).join("");
  }, shared.invitation, property, id("Invitation$Inviter"), FILE_SIZE);
  await quit(app);

  app = await start("first");
  window = app.window("main");
  await window.waitForText("History");
  // The download button of the form that shows the file.
  const invitation = await openContext(app, window, shared.invitation);
  const button = `[id="${property}_download"]`;
  await invitation.waitFor("the file in the form", () => invitation.run(() => [...document.querySelectorAll("input")].some(input => input.value === "dossier of a client.bin")));
  await invitation.run(selector => { document.querySelector(selector).click(); }, button);
  const { name, content } = await readDownload(app, invitation, name => name.startsWith("dossier"));
  assert.equal(name, "dossier of a client.bin");
  assert.equal(content.length, FILE_SIZE);
  assert.equal(sha256(content), digest);
  await quit(app);
});

test("an existing account is installed with its identity and key files", async () => {
  let app = await start("first");
  let window = app.window("main");
  await window.waitForText("History");
  // The action "Export for another installation" of the Address Book.
  const identity = await window.run(async (context, role, external, property) => {
    const pdr = await window.pdr;
    const perspectives = await new Promise((resolve, reject) => pdr.getPerspectives(context, role, resolve, true, reject));
    const perspective = perspectives.find(({ actions }) => Object.values(actions).includes("Export for another installation"));
    const [action] = Object.entries(perspective.actions).find(([, name]) => name === "Export for another installation");
    await pdr.action(external, context, perspective.id, action, role);
    const file = await pdr.getFile(external, property);
    return { name: file.name, isFile: file instanceof File, text: await file.text() };
  }, SOCIAL_ENVIRONMENT, id("SocialEnvironment$Me"), `${SOCIAL_ENVIRONMENT}$External`, id("SocialEnvironment$External$MyIdentity"));
  assert.ok(identity.isFile);
  assert.match(identity.name, /^identity_of_.*\.json$/);
  await quit(app);

  app = await start("second");
  window = await openInstaller(app, "secondmac");
  await window.click("Not my first installation", "label, .form-check, .row");
  await window.run(() => { document.querySelector(".modal-body input[type=checkbox]").click(); });
  await window.choose("#formIdentityFileUpload", identity.name, "application/json", identity.text);

  // Keys that do not form a pair are refused with an explanation.
  const mixed = { ...shared.keys, publicKey: { ...shared.keys.publicKey, x: shared.keys.publicKey.y } };
  await window.choose("#formKeyFileUploadNotFirstInstallation", "wrong.json", "application/json", encodeURIComponent(JSON.stringify(mixed)));
  const install = () => window.click("Install", ".modal-footer button");
  // The screen reads the chosen files in the background; until then it asks for them.
  await window.waitFor("the files to be read", async () => {
    await install();
    return !(await window.text()).includes("you need both your identity file and your MyContexts-passport");
  });
  await window.waitForText("The installation could not be prepared: Invalid or mismatched identity key material");

  await window.choose("#formKeyFileUploadNotFirstInstallation", "keys.json", "application/json", shared.keyFile);
  await window.waitFor("the installation to start", async () => {
    const text = await window.text();
    if (text.includes("Install MyContexts")) await install();
    return text.includes("MyContexts installation");
  });
  await finishInstallation(window);
  assert.equal(await window.pdr("getPerspectivesUser"), `def:#${shared.user}`);
  assert.equal(await window.pdr("getSystemIdentifier"), `${shared.user}secondmac`);
  await quit(app);

  app = await start("second");
  await app.window("main").waitForText("History");
  await quit(app);
  assert.deepEqual([...repository.missing], []);
  await repository.save();
});

test("an installation that fails halfway can be tried again", async () => {
  const app = await start("third");
  const window = await openInstaller(app, "thirdmac");
  repository.failAfter(20);
  try {
    await window.click("Install", ".modal-footer button");
    await window.waitForText("Installation error", 90_000);
  } finally {
    repository.failAfter(Infinity);
  }
  await window.click("Refresh");
  await finishInstallation(window);
  await quit(app);
});

test("private keys are only in the keychain", async () => {
  const secrets = [shared.keys.privateKey, shared.keys.transportPrivateKey].flatMap(key => [key.d, key.p, key.q].filter(Boolean));
  assert.equal(secrets.length, 4);
  for (const name of ["first", "second"]) {
    for (const file of await readdir(join(root, name, "data"))) {
      const content = await readFile(join(root, name, "data", file));
      for (const secret of secrets) assert.equal(content.includes(secret), false, `${name}/${file}`);
    }
  }
  for (const log of logs) for (const secret of secrets) assert.equal(log.includes(secret), false, "a log");

  const app = await start("first");
  const window = app.window("main");
  await window.waitForText("History");
  assert.deepEqual(await window.run(() => indexedDB.databases()), [], "the window has no databases of its own");
  const stored = await window.run(() => JSON.stringify([localStorage, sessionStorage]));
  for (const secret of secrets) assert.equal(stored.includes(secret), false, "window storage");
  assert.equal(await window.run(async user => window.__MYCONTEXTS_HOST__.keyValues.get(`${user}_privateKey`).catch(error => error.message), shared.user),
    "Identity keys are not available to windows");
  await quit(app);
});

test("an installation that cannot be opened is explained and not replaced", async () => {
  const file = join(root, "first", "data", "installation.mycontexts");
  await rename(file, `${file}.elsewhere`);
  let app = await start("first");
  await app.window("main").waitForText("MyContexts cannot open your installation");
  await app.window("main").waitForText("The installation file is missing");
  await quit(app);
  await assert.rejects(stat(file), { code: "ENOENT" });

  await rename(`${file}.elsewhere`, file);
  app = await start("first");
  await app.window("main").waitForText("History");
  await quit(app);
});

test("nothing outside the recording was read or contacted", () => {
  assert.deepEqual([...repository.missing], []);
  for (const log of logs) assert.doesNotMatch(log, /FIXTURE NETWORK REFUSED/);
  assert.ok(Buffer.byteLength(logs.join("")) > 0);
});
