// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M5 in PLAN.md: automatic backup, and a planned move to another computer.
// Dora uses the desktop application on three computers: one where she works, one where she consults an old
// backup and one that she moves to. Bram uses MyContexts in Chrome. See m4.test.mjs for their network.

/* global crypto, document, File, window -- in functions that run in a window */

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { execFileSync } from "node:child_process";
import { randomBytes } from "node:crypto";
import { copyFile, mkdir, mkdtemp, readdir, readFile, rename, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { DatabaseSync } from "node:sqlite";
import { after, afterEach, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { Session, stableNames } from "./account.mjs";
import { killRemainingBrowsers, startBrowser } from "./browser-app.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { generateKeys, killRemainingHosts, startHost } from "./host-client.mjs";
import { startModelRepository } from "./model-repository.mjs";
import { acceptInvitation, finishInstallation, getProperty, invite, openInstaller, signUp } from "./screens.mjs";
import { startNetwork } from "./test-network.mjs";
import { createSecret } from "../host/backup-file.mjs";
import { startTask } from "../host/backups.mjs";

const PASSPHRASE = "correct horse battery staple";
const SERVICE = "domains.perspectives.mycontexts.desktop-development";
const logs = [];
const dora = { name: "dora" }, reader = { name: "reader" }, successor = { name: "successor" }, bram = {};
let root, repository, network, id, bs, folder;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-m5-"));
  folder = join(root, "external disk");
  await mkdir(folder);
  repository = await startModelRepository();
  network = await startNetwork({ repository });
  id = stableNames(repository.mapping());
  bs = stableNames(repository.mapping("zjuzxbqpgc"), "model://perspectives.domains#BrokerServices");
  for (const person of [dora, reader, successor, bram]) person.line = await network.addLine();
});
afterEach(killRemainingHosts);
after(async () => {
  killRemainingApps();
  killRemainingBrowsers();
  await network?.close();
  await repository?.close();
  if (root) await rm(root, { recursive: true, force: true });
});

async function start(person, settings) {
  person.app = await startApp({ directory: join(root, person.name), repository, line: person.line, settings });
  person.window = person.app.window("main");
}

async function quit(person) {
  await person.app.quit();
  logs.push(person.app.log());
}

const backupsIn = async directory => (await readdir(directory)).filter(name => name.endsWith(".mycontexts-backup")).sort();
const status = person => person.window.run(() => window.__MYCONTEXTS_HOST__.backup("status"));
const message = () => [id("Invitation$External$Message"), `${id("Invitation")}$External`];
const setMessage = (person, invitation, text) =>
  person.window.pdr("setProperty", invitation, id("Invitation$External$Message"), text, id("Invitation$Inviter"));
const getMessage = (person, invitation) => getProperty(person.window, invitation, ...message());
const lastName = () => id("Identifiable$LastName");
const setLastName = (person, name) => person.window.pdr("setProperty", person.user, lastName(), name, id("SocialEnvironment$SystemUser"));
const getLastName = (person, other) => getProperty(person.window, other.user, lastName(), id("TheWorld$PerspectivesUsers"));
const receives = (person, what, text) => person.window.waitFor(`"${text}"`, async () => await what() === text, 60_000);

async function chooseIn(person, button, path) {
  await person.window.click(button);
  await person.app.question();
  await person.app.choose(path);
  await person.window.waitForText(path);
}

async function move({ window }) {
  await window.run(() => { document.querySelector("#nav-dropdown").click(); });
  await window.click("Settings", "a");
  await window.click("Backup", "[role=tab]");
  await window.click("Move to another computer", "button");
  await window.click("Move my MyContexts");
}

async function openBackup(person, path, passphrase) {
  const isOpen = await person.window.run(() => document.querySelector("#restorePassphrase") !== null);
  if (!isOpen) await person.window.click("Open a backup");
  await chooseIn(person, "Choose backup", path);
  await person.window.fill("#restorePassphrase", passphrase);
  await person.window.click("Open", ".modal-footer button");
}

test("a backup made during use restores to exactly one moment, with files and keys", async t => {
  const directory = join(root, "host");
  await mkdir(directory);
  const path = join(directory, "installation.mycontexts");
  const keys = await generateKeys();
  const userId = "m5account";
  const secret = await createSecret(PASSPHRASE);
  const own = join(directory, "backups");
  await mkdir(own);
  const session = await Session.start({ repository, path, mode: "create", userId, keys });
  await session.host.command("configureBackup", { secret, folder: own });

  // Each step is a context, its message, a file in it and then the number of the step in the first context.
  const { invitation: counter } = await session.createInvitation();
  const steps = [];
  let stopped = false;
  const working = (async () => {
    for (let number = 1; !stopped; number++) {
      const step = { number, bytes: randomBytes(400_000) };
      steps.push(step);
      ({ invitation: step.invitation, role: step.role } = await session.createInvitation());
      await session.setMessage(step.invitation, `step ${number}`);
      await session.saveFile(step.invitation, step.bytes, `${number}.bin`, "application/octet-stream");
      await session.setMessage(counter, String(number));
      step.done = true;
    }
  })();
  const moments = [];
  for (let count = 0; count < 4; count++) {
    await delay(700);
    const before = steps.filter(step => step.done).length;
    await session.host.command("backupNow");
    moments.push({ before, after: steps.length });
  }
  stopped = true;
  await working;
  await session.stop();

  const names = await backupsIn(own);
  assert.equal(names.length, moments.length);
  for (const [index, name] of names.entries()) {
    const restored = join(directory, `restored-${index}`);
    const host = await startHost({ fixturePort: repository.port });
    await host.command("open", { path: restored, mode: "start" });
    const result = await host.command("restore", { source: join(own, name), passphrase: PASSPHRASE });
    assert.deepEqual(result.keys, keys);
    await host.command("replace", { source: join(own, name), access: result.access });
    await host.exited;

    const consulted = await Session.start({ repository, path: restored, mode: "open", userId, keys: result.keys });
    const roles = await consulted.invitationRoles();
    const last = Number(await consulted.getMessage(counter) ?? 0);
    const { before, after } = moments[index];
    assert.ok(last >= before && last <= after, `the moment ${last} is during the backup, ${before} to ${after}`);
    for (const step of steps) {
      if (step.number <= last) {
        assert.ok(roles.includes(step.role), `step ${step.number} of ${last}`);
        assert.equal(await consulted.getMessage(step.invitation), `step ${step.number}`);
        assert.ok(step.bytes.equals(Buffer.from(await (await consulted.getFile(step.invitation)).arrayBuffer())));
      } else if (step.number > last + 1) {
        assert.ok(!roles.includes(step.role), `nothing of step ${step.number} after ${last}`);
      }
    }
    await consulted.stop();
    t.diagnostic(`backup ${index + 1}: ${last} complete steps`);
  }
});

test("a backup of an older version is upgraded in memory only", async () => {
  // The upgrade to version 3.3.14 updates all models.
  const directory = join(root, "host");
  const path = join(directory, "restored-0");
  const db = new DatabaseSync(path);
  db.prepare("UPDATE keyval SET value = ? WHERE key = 'CurrentPDRVersion'").run('"3.3.13"');
  db.close();
  const content = await readFile(path);
  const [name] = await backupsIn(join(directory, "backups"));
  const { account, keys } = await startTask("restore", { source: join(directory, "backups", name), target: join(directory, "again"), passphrase: PASSPHRASE }).result;
  const consulted = await Session.start({ repository, path, mode: "open", userId: account, keys });
  assert.ok((await consulted.invitationRoles()).length > 0);
  assert.match(consulted.host.log(), /3\.3\.14/);
  await assert.rejects(consulted.createInvitation(), /read-only copy/);
  await consulted.stop();
  assert.ok(content.equals(await readFile(path)));
});

test("a user sets up backups, which are then made automatically", async () => {
  await start(dora);
  bram.app = await startBrowser({ directory: join(root, "bram"), line: bram.line });
  bram.window = await bram.app.open();
  await Promise.all([[dora, "doramac"], [bram, "bramweb"]].map(async ([person, device]) => {
    await openInstaller(person.window, device);
    await person.window.click("Install", ".modal-footer button");
    await finishInstallation(person.window);
    person.user = await person.window.pdr("getPerspectivesUser");
    await signUp(person.app, person.window, bs);
  }));
  await setLastName(dora, "Desktop");
  const invitation = await invite(dora.app, dora.window, id, "Shall we work together?");
  await acceptInvitation(bram.app, bram.window, id, invitation);
  dora.invitation = invitation.invitation;
  await setLastName(bram, "Browser");
  await receives(dora, () => getLastName(dora, bram), "Browser");
  assert.equal(await bram.window.run(() => document.body.innerText.includes("backup")), false, "nothing of this in the browser");

  await dora.window.waitForText("No backups are made of your MyContexts");
  await dora.window.waitFor("everything to fit below the notice", () => dora.window.run(() =>
    document.querySelector("header .alert").offsetHeight > 20 && document.documentElement.scrollHeight <= window.innerHeight + 5));
  await dora.window.click("Set up backups");
  await chooseIn(dora, "Choose folder", folder);
  await dora.window.fill("#backupPassphrase", "too short");
  await dora.window.fill("#backupPassphraseAgain", "too short");
  await dora.window.click("Start making backups");
  await dora.window.waitForText("at least 12 characters.");
  await dora.window.fill("#backupPassphrase", PASSPHRASE);
  await dora.window.fill("#backupPassphraseAgain", PASSPHRASE);
  await dora.window.click("Start making backups");
  await dora.window.waitForText("Last verified backup");
  assert.equal((await backupsIn(folder)).length, 1);
  await dora.window.waitFor("the warning to go", async () => !(await dora.window.text()).includes("No backups are made"), 5000);
  await setMessage(dora, dora.invitation, "in the old backup");
  await dora.window.click("Back up now");
  await dora.window.waitFor("the second backup", async () => (await backupsIn(folder)).length === 2);
  await dora.window.waitForText("Back up now");
  dora.backup = join(folder, (await backupsIn(folder)).at(-1));
  await quit(dora);

  // Four hours later, or the next morning.
  const settingsPath = join(dora.app.paths.data, "backup.json");
  const makeOlder = async days => {
    const settings = JSON.parse(await readFile(settingsPath, "utf8"));
    settings.last.made = new Date(Date.now() - days * 86_400_000).toISOString();
    await writeFile(settingsPath, JSON.stringify(settings));
  };
  await makeOlder(0.2);
  await start(dora, { BACKUP_PAUSE: "500" });
  await dora.window.waitForText("History");
  await dora.window.waitFor("an automatic backup", async () => (await backupsIn(folder)).length === 3);
  assert.equal((await status(dora)).warning, undefined);
  await quit(dora);

  await makeOlder(4);
  await rename(folder, `${folder} away`);
  await start(dora, { BACKUP_PAUSE: "500" });
  await dora.window.waitForText("Your last backup is of", 90_000);
  await dora.window.waitForText("Is the disk connected?");
  await quit(dora);
  await rename(`${folder} away`, folder);
});

test("an interrupted, damaged or incomplete backup is never presented as usable", async t => {
  // A large file makes the moments below fall into all parts of making the backup.
  await start(dora);
  await dora.window.waitForText("History");
  const bytes = 40_000_000;
  await dora.window.run(async (invitation, property, inviter, size) => {
    const content = new Uint8Array(size);
    for (let at = 0; at < size; at += 65_536) crypto.getRandomValues(content.subarray(at, Math.min(at + 65_536, size)));
    await (await window.pdr).saveFile({ roleFileName: invitation, fileName: "dossier.pdf", mimeType: "application/pdf", propertyType: property },
      new File([content], "dossier.pdf", { type: "application/pdf" }), inviter);
  }, dora.invitation, id("Invitation$External$SerialisedInvitation"), id("Invitation$Inviter"), bytes);
  const known = await backupsIn(folder);
  const started = Date.now();
  assert.equal(await dora.window.run(() => window.__MYCONTEXTS_HOST__.backup("now").then(() => "made")), "made");
  const duration = Date.now() - started;
  dora.large = join(folder, (await backupsIn(folder)).find(name => !known.includes(name)));
  await quit(dora);

  const complete = new Set(await backupsIn(folder));
  let interrupted = 0;
  for (let attempt = 0; attempt < 6; attempt++) {
    await start(dora);
    await dora.window.waitForText("History");
    const { pid } = await dora.app.status();
    void dora.window.run(() => { void window.__MYCONTEXTS_HOST__.backup("now").catch(() => {}); });
    await delay(duration * (attempt + 1) / 7);
    process.kill(pid, "SIGKILL");
    await dora.window.waitFor("another PDR", async () => (await dora.app.status()).pid !== pid);
    await dora.window.waitForText("History");
    const present = await readdir(folder);
    const added = present.filter(name => !complete.has(name));
    if (added.length === 0) interrupted += 1;
    for (const name of added) {
      // It was ready just before.
      assert.match(name, /\.mycontexts-backup$/, "what was unfinished has been removed");
      const target = join(root, "check");
      await startTask("restore", { source: join(folder, name), target, passphrase: PASSPHRASE }).result;
      await rm(target);
      complete.add(name);
    }
    assert.deepEqual((await readdir(dora.app.paths.data)).filter(name => /copy|restored/.test(name)), []);
    await quit(dora);
  }
  assert.ok(interrupted >= 3);
  t.diagnostic(`a backup takes ${duration} ms; ${interrupted} of 6 were interrupted`);

  await start(reader);
  await reader.window.waitForText("Welcome to MyContexts!");
  const good = await readFile(dora.large);
  const bad = join(root, "bad.mycontexts-backup");
  const changed = Buffer.from(good);
  changed[Math.floor(good.length / 2)] ^= 1;
  for (const [content, expected] of [
    [good.subarray(0, good.length - 1000), "damaged or incomplete"], [changed, "damaged or incomplete"], ["something else", "not a backup of MyContexts"],
  ]) {
    await writeFile(bad, content);
    await openBackup(reader, bad, PASSPHRASE);
    await reader.window.waitForText(expected);
  }
  await openBackup(reader, dora.backup, "another passphrase");
  await reader.window.waitForText("This is not the passphrase of this backup.");
  assert.deepEqual((await readdir(reader.app.paths.data)).filter(name => name.includes("restored")), []);
  await quit(reader);
});

test("an older backup can be consulted, but every change is refused and nothing is sent", async () => {
  await start(dora);
  await dora.window.waitForText("History");
  await setMessage(dora, dora.invitation, "after the old backup");
  await receives(bram, () => getMessage(bram, dora.invitation), "after the old backup");

  await start(reader);
  await openBackup(reader, dora.backup, PASSPHRASE);
  await reader.window.waitForText("This is a backup: your MyContexts as it was on", 60_000);
  await reader.window.waitForText("History", 60_000);
  const { window } = reader;
  reader.user = await window.pdr("getPerspectivesUser");
  assert.equal(reader.user, dora.user);
  await receives(reader, () => getMessage(reader, dora.invitation), "in the old backup");
  assert.equal(await getLastName(reader, bram), "Browser");
  assert.ok(await window.run(async (role, property) => (await (await window.pdr).getFile(role, property)).size,
    dora.invitation, id("Invitation$External$SerialisedInvitation")) > 0);

  const system = `def:#${await window.pdr("getSystemIdentifier")}`;
  const invitations = id("PerspectivesSystem$OutgoingInvitations");
  const user = id("PerspectivesSystem$User");
  const [role] = await window.run(async (...parameters) => {
    const pdr = await window.pdr;
    return new Promise((resolve, reject) => pdr.getRol(...parameters, resolve, true, reject));
  }, system, invitations);
  const refused = async (what, attempt) => assert.rejects(attempt, /read-only copy/, what);
  await refused("a property", setMessage(reader, dora.invitation, "changed"));
  await refused("the name of the user", setLastName(reader, "changed"));
  await refused("a context", window.pdr("createContext", { ctype: id("Invitation"), rollen: {}, externeProperties: {} }, invitations, system, user));
  await refused("a role", window.pdr("createRole", system, invitations, user));
  await refused("removing a role", window.pdr("removeRoles", invitations, [role], user));
  await refused("a file", window.run(async (role, property, inviter) => (await window.pdr).saveFile(
    { roleFileName: role, fileName: "x.txt", mimeType: "text/plain", propertyType: property }, new File(["x"], "x.txt"), inviter),
  dora.invitation, id("Invitation$External$SerialisedInvitation"), id("Invitation$Inviter")));
  await refused("retrying what waits", window.pdr("retryPendingTransaction", "any"));
  await refused("discarding what waits", window.pdr("discardPendingTransaction", "any"));
  await receives(reader, () => getMessage(reader, dora.invitation), "in the old backup");

  // Messages from others stay for the installation that is in use.
  await setLastName(bram, "Browser, changed");
  await receives(dora, () => getLastName(dora, bram), "Browser, changed");
  await delay(6000);
  assert.equal(reader.line.connected(), false, "no connection with the broker");
  assert.equal(await getLastName(reader, bram), "Browser");
  assert.equal(await getMessage(bram, dora.invitation), "after the old backup");
  assert.equal(await getLastName(bram, dora), "Desktop");

  // Nor does anything stay that was tried.
  const path = join(reader.app.paths.data, "installation.mycontexts");
  await quit(reader);
  const content = await readFile(path);
  await start(reader);
  await reader.window.waitForText("This is a backup: your MyContexts as it was on");
  await reader.window.waitForText("History");
  await receives(reader, () => getMessage(reader, dora.invitation), "in the old backup");
  await quit(reader);
  assert.ok(content.equals(await readFile(path)));

  await start(reader);
  await reader.window.waitForText("This is a backup: your MyContexts as it was on");
  await reader.window.click("Close this backup");
  await reader.window.click("Close", ".alert button.btn-primary");
  await reader.window.waitForText("Welcome to MyContexts!", 60_000);
  assert.ok((await readFile(dora.backup)).length > 0);
  await quit(reader);
  const keychain = execFileSync("/usr/bin/security", ["dump-keychain", reader.app.paths.keychain], { encoding: "utf8" });
  assert.doesNotMatch(keychain, new RegExp(SERVICE), "the keys have been removed as well");
});

test("an installation moves, with its waiting messages, and the old one never starts again", async () => {
  // First it fails, and Dora goes on where she was.
  await rename(folder, `${folder} away`);
  await move(dora);
  await dora.window.waitForText("Your MyContexts has not moved yet", 60_000);
  await dora.window.waitForText("Is the disk connected?");
  await dora.window.click("Keep using this computer");
  await dora.window.waitForText("History", 60_000);
  await rename(`${folder} away`, folder);
  await setMessage(dora, dora.invitation, "still here");
  await receives(bram, () => getMessage(bram, dora.invitation), "still here");

  // Messages wait on both sides.
  dora.line.cut();
  await dora.window.waitFor("the connection to be gone", () => !dora.line.connected());
  await setMessage(dora, dora.invitation, "sent by the new computer");
  await setLastName(bram, "Browser, waiting");
  await delay(3000);
  await move(dora);
  await dora.window.waitForText("Your MyContexts has moved", 60_000);
  const finals = async () => (await backupsIn(folder)).filter(name => name.endsWith("(move).mycontexts-backup"));
  await dora.window.waitForText((await finals())[0]);
  await quit(dora);

  // As if the disk was gone at the last moment. Then this computer has the only complete copy.
  await rm(join(folder, (await finals())[0]));
  const settingsPath = join(dora.app.paths.data, "backup.json");
  const settings = JSON.parse(await readFile(settingsPath, "utf8"));
  await writeFile(settingsPath, JSON.stringify({ ...settings, last: { ...settings.last, final: false } }));
  await start(dora);
  await dora.window.waitForText("the last backup is not in its folder");
  assert.ok(!(await dora.window.text()).includes("Open a backup"));
  void dora.window.run(() => window.__MYCONTEXTS_HOST__.backup("chooseBackup"));
  await dora.app.question();
  await dora.app.choose(dora.backup);
  await assert.rejects(dora.window.run(passphrase => window.__MYCONTEXTS_HOST__.backup("restore", passphrase), PASSPHRASE), /has to be made first/);
  await dora.window.click("Try again");
  await dora.window.waitForText("Your MyContexts has moved", 60_000);
  const [name] = await finals();
  await dora.window.waitForText(name);
  await quit(dora);
  dora.line.restore();
  await start(dora);
  await dora.window.waitForText("Your MyContexts has moved");
  await assert.rejects(dora.window.run(() => window.__MYCONTEXTS_HOST__.backup("cancelMove")), /no move to cancel/);
  await assert.rejects(dora.window.run(() => window.__MYCONTEXTS_HOST__.backup("discard")), /Only an opened backup/);
  assert.equal(dora.line.connected(), false);
  assert.equal(await getMessage(bram, dora.invitation), "still here");

  await start(successor);
  const carried = join(root, "carried.mycontexts-backup");
  await copyFile(join(folder, name), carried);
  await openBackup(successor, carried, PASSPHRASE);
  await successor.window.waitForText("History", 60_000);
  assert.equal(await successor.window.pdr("getPerspectivesUser"), dora.user);
  await successor.window.waitForText("No backups are made of your MyContexts");
  await receives(bram, () => getMessage(bram, dora.invitation), "sent by the new computer");
  await receives(successor, () => getLastName(successor, bram), "Browser, waiting");
  await setMessage(successor, dora.invitation, "from the new computer");
  await receives(bram, () => getMessage(bram, dora.invitation), "from the new computer");
  await setLastName(bram, "Browser, to the new computer");
  await receives(successor, () => getLastName(successor, bram), "Browser, to the new computer");
  assert.equal((await readFile(carried))[16], 1, "the file remembers that it has been used");

  await quit(dora);
  const stopped = await startHost({ fixturePort: repository.port });
  const opened = await stopped.command("open", { path: join(dora.app.paths.data, "installation.mycontexts"), mode: "open" });
  assert.equal(opened.access, "retired");
  await stopped.kill();
  await quit(successor);
});

test("a missing key is explained", async () => {
  const remove = service => execFileSync("/usr/bin/security", ["delete-generic-password", "-s", service, successor.app.paths.keychain], { stdio: "pipe" });
  await start(successor);
  await successor.window.click("Set up backups");
  await chooseIn(successor, "Choose folder", folder);
  await successor.window.fill("#backupPassphrase", PASSPHRASE);
  await successor.window.fill("#backupPassphraseAgain", PASSPHRASE);
  await successor.window.click("Start making backups");
  await successor.window.waitForText("Last verified backup");
  await quit(successor);
  remove(`${SERVICE}.backup`);
  await start(successor);
  await successor.window.waitForText("No backups are made of your MyContexts");
  await quit(successor);
  remove(SERVICE);
  await start(successor);
  await successor.window.waitForText("The keys of this installation are not in the keychain of this Mac.");
  await quit(successor);
});

test("private keys and the passphrase are in no file or log, and nothing outside was contacted", async () => {
  assert.deepEqual([...repository.missing], []);
  for (const log of logs) {
    assert.doesNotMatch(log, /FIXTURE NETWORK REFUSED/);
    assert.ok(!log.includes(PASSPHRASE));
    assert.doesNotMatch(log, /"d":"/);
  }
  for (const person of [dora, reader, successor]) {
    for (const entry of await readdir(person.app.paths.data, { withFileTypes: true })) {
      if (!entry.isFile()) continue;
      const file = entry.name;
      const content = await readFile(join(person.app.paths.data, file));
      assert.ok(!content.includes(PASSPHRASE), file);
      assert.ok(!content.includes('"d":"'), file);
    }
  }
});
