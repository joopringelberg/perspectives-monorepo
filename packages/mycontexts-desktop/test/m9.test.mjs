// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M9 in PLAN.md: the application updates itself. release/make.mjs makes the two
// versions that this needs: an older one, with an older PDR, and the present one. Updates come from a server on
// this computer and are signed with a key that exists during the test only.
//
// Dora updates while she works with Bram, who uses Chrome; see m4.test.mjs for their network. The other tests
// start from the installation that the version of milestone M2 made.

/* global document, window -- in functions that run in a window */

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { execFileSync } from "node:child_process";
import { copyFile, mkdir, mkdtemp, readdir, readFile, realpath, rename, rm, writeFile } from "node:fs/promises";
import { existsSync } from "node:fs";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { DatabaseSync } from "node:sqlite";
import { after, afterEach, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, URL } from "node:url";
import { stableNames } from "./account.mjs";
import { killRemainingBrowsers, startBrowser } from "./browser-app.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { startModelRepository } from "./model-repository.mjs";
import { acceptInvitation, finishInstallation, getProperty, invite, openContext, openInstaller, signUp, typeText } from "./screens.mjs";
import { startNetwork } from "./test-network.mjs";
import { makeMoveFile } from "../../mycontexts/src/moveFile.ts";
import { InstallationFile } from "../host/installation-file.mjs";
import { createDatabaseFactory } from "../host/pouch-storage.mjs";
import { generate } from "../release/signing-key.mjs";
import { makeUpdate, sign } from "../release/updates.mjs";

const { MYCONTEXTS_TEST_APP: newerApp, MYCONTEXTS_TEST_OLDER_APP: olderApp } = process.env;
const keys = JSON.parse(process.env.MYCONTEXTS_TEST_SIGNING);
const versionOf = app => execFileSync("/usr/bin/plutil", ["-extract", "CFBundleShortVersionString", "raw", join(app, "Contents/Info.plist")], { encoding: "utf8" }).trim();
const [OLDER, NEWER] = [olderApp, newerApp].map(versionOf);
const PASSPHRASE = "correct horse battery staple";
const SERVICE = "domains.perspectives.mycontexts.desktop-development";
const NEWS = { [NEWER]: { en: "Something useful", nl: "Something useful" }, [OLDER]: { en: "Known already", nl: "Known already" } };
const fixture = fileURLToPath(new URL("./fixtures/made-by-m2.tar.xz", import.meta.url));
const logs = [];
let root, repository, network, server, id, contents, good;

// Gives what is in answers; anything else is not there.
async function startServer() {
  const answers = new Map();
  const sockets = new Set();
  const state = { answers, requests: [], silent: false };
  const listener = createServer((request, response) => {
    const path = request.url.slice(1);
    state.requests.push(path);
    if (state.silent) return;
    const answer = answers.get(path);
    if (answer === undefined) return void response.writeHead(404).end();
    response.writeHead(200, { "content-length": state.length ?? Buffer.byteLength(answer) });
    response.write(answer);
    if (state.length) response.destroy();
    else response.end();
  }).on("connection", socket => {
    sockets.add(socket);
    socket.on("close", () => sockets.delete(socket)).on("error", () => {});
  });
  await new Promise(resolve => { listener.listen(0, "127.0.0.1", resolve); });
  const address = `http://127.0.0.1:${listener.address().port}/`;
  return Object.assign(state, {
    address,
    // Offers this version with this content. What is given in changes differs from what was made.
    offer({ version = NEWER, content = good.content, signature = good.signature } = {}) {
      answers.set("update", content);
      answers.set("latest.json", JSON.stringify({
        version, news: NEWS, macOS: "13.5", platforms: { "darwin-aarch64": { signature, url: `${address}update` } },
      }));
    },
    close: () => new Promise(resolve => {
      listener.close(resolve);
      for (const socket of sockets) socket.destroy();
    }),
  });
}

before(async () => {
  // The updater of Tauri refuses a path with a link in it.
  root = await mkdtemp(join(await realpath(tmpdir()), "mycontexts-m9-"));
  repository = await startModelRepository();
  network = await startNetwork({ repository });
  id = stableNames(repository.mapping());
  server = await startServer();
  const made = join(root, "versions");
  const { platforms } = await makeUpdate({ app: newerApp, directory: made, version: NEWER, news: NEWS, macOS: "13.5", publicKey: keys.publicKey, keys });
  const [name] = (await readdir(made)).filter(name => name.endsWith(".tar.gz"));
  assert.deepEqual((await readdir(made)).sort(), [name, "latest.json"]);
  const { signature, url } = platforms["darwin-aarch64"];
  assert.equal(url, `https://mycontexts.com/versions/${name}`);
  good = { path: join(made, name), content: await readFile(join(made, name)), signature };

  // The installation from which most tests start, as the older version would have left it.
  const base = join(root, "base");
  await mkdir(base);
  execFileSync("/usr/bin/tar", ["xf", fixture, "-C", base]);
  contents = JSON.parse(await readFile(join(base, "contents.json"), "utf8"));
  const db = new DatabaseSync(join(base, "data", "installation.mycontexts"));
  db.prepare("INSERT OR REPLACE INTO keyval VALUES ('CurrentPDRVersion', ?)").run('"3.3.16"');
  db.close();
});
afterEach(() => {
  killRemainingApps();
  server.silent = false;
  server.length = undefined;
});
after(async () => {
  killRemainingBrowsers();
  await server?.close();
  await network?.close();
  await repository?.close();
  if (root) await rm(root, { recursive: true, force: true });
});

const copyApp = async (app, directory) => {
  await mkdir(directory, { recursive: true });
  const copy = join(directory, "MyContexts.app");
  await rm(copy, { recursive: true, force: true });
  execFileSync("/bin/cp", ["-cR", app, copy]);
  return copy;
};

// Every program may use the keys in this keychain: they come from a version that was not built here.
function makeKeychain(directory) {
  const { publicKey: signingPublicKey, privateKey: signingPrivateKey, ...transportKeys } = contents.keys;
  const keychain = join(directory, "test.keychain");
  execFileSync("/usr/bin/security", ["create-keychain", "-p", "synthetic-test-password", keychain]);
  execFileSync("/usr/bin/security", [
    "add-generic-password", "-A", "-s", SERVICE, "-a", contents.user,
    "-w", JSON.stringify({ signingPublicKey, signingPrivateKey, ...transportKeys }), keychain,
  ]);
}

// A person with the older version and the installation of M2.
async function prepare(name) {
  const directory = join(root, name);
  await mkdir(directory);
  execFileSync("/bin/cp", ["-cR", join(root, "base", "data"), directory]);
  makeKeychain(directory);
  return { directory, application: await copyApp(olderApp, join(directory, "Applications")), invitation: contents.invitation };
}

async function start(person, settings = {}) {
  person.app = await startApp({
    limited: settings.REOPEN === undefined, directory: person.directory, repository, line: person.line, application: person.application,
    settings: { UPDATES: `${server.address}latest.json`, ...settings },
  });
  person.window = person.app.window("main");
}

async function quit(person) {
  await person.app.quit();
  logs.push(person.app.log());
}

const runningVersion = person => person.window.run(() => window.__TAURI_INTERNALS__.invoke("plugin:app|version"));
const isIntact = person => execFileSync("/usr/bin/codesign", ["--verify", "--deep", "--strict", person.application], { stdio: "pipe" });
const message = () => [id("Invitation$External$Message"), `${id("Invitation")}$External`];
const setMessage = (person, text) => person.window.pdr("setProperty", person.invitation, id("Invitation$External$Message"), text, id("Invitation$Inviter"));
const getMessage = (person, invitation) => getProperty(person.window, invitation, ...message());
const receives = (person, what, text) => person.window.waitFor(`"${text}"`, async () => await what() === text, 60_000);
const lastName = () => id("Identifiable$LastName");
const setLastName = (person, name) => person.window.pdr("setProperty", person.user, lastName(), name, id("SocialEnvironment$SystemUser"));
const backupsIn = async folder => (await readdir(folder)).filter(name => name.endsWith(".mycontexts-backup")).sort();
const copyBefore = person => join(person.directory, "data", "installation.mycontexts.before-update");

async function waitFor(what, attempt) {
  for (const end = Date.now() + 60_000; Date.now() < end; await delay(200)) {
    const result = attempt();
    if (result) return result;
  }
  throw new Error(`Waited too long for ${what}`);
}

async function agree(person) {
  const question = await person.app.question();
  assert.match(question.text, /Something useful/);
  await person.app.choose(0);
}

// The version at the place of the application and the version that runs.
async function works(person, version, text) {
  await person.window.waitForText("History", 90_000);
  isIntact(person);
  assert.equal(versionOf(person.application), version);
  assert.equal(await runningVersion(person), version);
  if (text !== undefined) assert.equal(await getMessage(person, person.invitation), text);
}

// Nothing was installed and the user goes on.
async function isRefused(person, reason, text) {
  const question = await person.app.question(60_000);
  assert.match(question.text, reason);
  assert.equal(question.buttons.length, 1);
  await person.app.choose(0);
  await works(person, OLDER, text);
  await setMessage(person, "after the refusal");
  assert.equal(await getMessage(person, person.invitation), "after the refusal");
}

async function waitForUpdate(person) {
  await person.window.waitFor("the new version", async () => await runningVersion(person) === NEWER, 120_000);
}

const dora = {}, bram = {};

test("a user who agrees gets the new version and goes on with everything", async () => {
  const bs = stableNames(repository.mapping("zjuzxbqpgc"), "model://perspectives.domains#BrokerServices");
  const folder = join(root, "external disk");
  await mkdir(folder);
  dora.directory = join(root, "dora");
  dora.application = await copyApp(olderApp, join(dora.directory, "Applications"));
  for (const person of [dora, bram]) person.line = await network.addLine();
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
  await setLastName(bram, "Browser");
  const invitation = await invite(dora.app, dora.window, id, "Shall we work together?");
  await acceptInvitation(bram.app, bram.window, id, invitation);
  dora.invitation = invitation.invitation;
  await setMessage(dora, "before the update");
  await receives(bram, () => getMessage(bram, dora.invitation), "before the update");

  await dora.window.click("Set up backups");
  await dora.window.click("Choose folder");
  await dora.app.question();
  await dora.app.choose(folder);
  await dora.window.fill("#backupPassphrase", PASSPHRASE);
  await dora.window.fill("#backupPassphraseAgain", PASSPHRASE);
  await dora.window.click("Start making backups");
  await dora.window.waitForText("Last verified backup");
  const before = await backupsIn(folder);
  await dora.window.run(() => window.__MYCONTEXTS_HOST__.keyValues.set("settingOfTheTest", { kept: true }));

  // Without a new version there is only an answer for who asks.
  assert.equal(dora.app.openQuestions(), 0);
  server.offer({ version: OLDER });
  await dora.app.checkForUpdates();
  assert.match((await dora.app.question()).text, new RegExp(`MyContexts ${OLDER.replaceAll(".", "\\.")}$`));
  await dora.app.choose(0);

  // Not now.
  server.offer();
  await dora.app.checkForUpdates();
  const question = await dora.app.question();
  assert.match(question.text, /Something useful/);
  assert.doesNotMatch(question.text, /Known already/);
  assert.equal(question.buttons.length, 2);
  await dora.app.choose(1);
  await delay(1000);
  assert.ok(!server.requests.includes("update"), "nothing is fetched without consent");

  // A change waits for the connection, and another one has only been typed.
  dora.line.cut();
  await dora.window.waitFor("the connection to be gone", () => !dora.line.connected());
  await setLastName(dora, "waits for the new version");
  const page = await openContext(dora.app, dora.window, dora.invitation);
  await typeText(page, `[id="${id("Invitation$External$Message")}_${dora.invitation}"]`, "typed just before the update");
  await dora.app.checkForUpdates();
  await agree(dora);
  await waitForUpdate(dora);

  await works(dora, NEWER, "typed just before the update");
  assert.match(dora.app.log(), /Running upgrade to version 3\.3\.17/);
  assert.equal(await dora.window.pdr("getPerspectivesUser"), dora.user);
  assert.deepEqual(await dora.window.run(() => window.__MYCONTEXTS_HOST__.keyValues.get("settingOfTheTest")), { kept: true });
  // The test keychain refuses whatever would be a question to the user.
  assert.doesNotMatch(dora.app.log(), /The user has to allow|cannot be used/);
  const status = await dora.window.run(() => window.__MYCONTEXTS_HOST__.backup("status"));
  assert.deepEqual([status.hasPassphrase, status.folder, status.warning], [true, folder, undefined]);
  const keychain = execFileSync("/usr/bin/security", ["dump-keychain", dora.app.paths.keychain], { encoding: "utf8" });
  assert.doesNotMatch(keychain, /\.next"/, "what was handed over is in its place");
  const added = (await backupsIn(folder)).filter(name => !before.includes(name));
  assert.equal(added.length, 1, "a backup was made before the update");
  assert.equal(existsSync(copyBefore(dora)), false);
  dora.folder = folder;
  dora.before = join(folder, added[0]);

  dora.line.restore();
  const nameOfDora = () => getProperty(bram.window, dora.user, lastName(), id("TheWorld$PerspectivesUsers"));
  await receives(bram, nameOfDora, "waits for the new version");
  await receives(bram, () => getMessage(bram, dora.invitation), "typed just before the update");
  await setLastName(bram, "to the new version");
  await receives(dora, () => getProperty(dora.window, bram.user, lastName(), id("TheWorld$PerspectivesUsers")), "to the new version");

  // This version is now the newest one, also after another start. It can make backups with the same key.
  await dora.window.run(() => window.__MYCONTEXTS_HOST__.backup("now"));
  dora.after = join(folder, (await backupsIn(folder)).at(-1));
  await quit(dora);
  await start(dora);
  await works(dora, NEWER, "typed just before the update");
  await dora.app.checkForUpdates();
  assert.equal((await dora.app.question()).buttons.length, 1);
  await dora.app.choose(0);
  await quit(dora);
});

test("an older version refuses data, backups and files from a browser of a newer one, and can still be updated", async () => {
  server.offer();
  const person = { directory: join(root, "older again"), invitation: dora.invitation };
  await mkdir(person.directory);
  person.application = await copyApp(olderApp, join(person.directory, "Applications"));
  const file = join(person.directory, "data", "installation.mycontexts");

  // The backups come first, because they need an application without an installation.
  await start(person, { UPDATES: `${server.address}nothing` });
  await person.window.waitForText("Welcome to MyContexts!");
  const source = InstallationFile.create(join(root, "browser"));
  const database = createDatabaseFactory(source)("a_entities");
  await database.put({ _id: "something" });
  const moved = await makeMoveFile({
    account: "someone", keys: { signingPrivateKey: {} }, device: "web", made: new Date().toISOString(), databases: [{ name: "a_entities", database }],
    values: { perspectivesUserId: "someone", installationComplete: true, CurrentPDRVersion: "3.3.17" },
  }, PASSPHRASE);
  source.close();
  const fromBrowser = join(root, "moved.mycontexts-backup");
  await writeFile(fromBrowser, Buffer.from(await moved.arrayBuffer()));
  for (const path of [dora.after, fromBrowser]) {
    const before = await readFile(path);
    const isOpen = await person.window.run(() => document.querySelector("#restorePassphrase") !== null);
    if (!isOpen) await person.window.click("Open a backup");
    await person.window.click("Choose backup");
    await person.app.question();
    await person.app.choose(path);
    await person.window.waitForText(path);
    await person.window.fill("#restorePassphrase", "");
    await person.window.fill("#restorePassphrase", PASSPHRASE);
    await person.window.click("Open", ".modal-footer button");
    await person.window.waitForText("This backup was made by a newer version of MyContexts.");
    assert.ok(before.equals(await readFile(path)));
  }
  assert.deepEqual((await readdir(join(person.directory, "data"))).filter(name => name.includes("restored")), []);
  await quit(person);

  // As if Dora had put the older version back.
  await rm(join(person.directory, "data"), { recursive: true });
  execFileSync("/bin/cp", ["-cR", join(dora.directory, "data"), person.directory]);
  const before = await readFile(file);
  await start(person);
  await person.window.waitForText("A newer version of MyContexts has been used with these data.");
  assert.ok(before.equals(await readFile(file)));
  // It does not get that far that it needs the keys, so the next version has to ask the user for them.
  await agree(person);
  await person.window.waitFor("the new version", async () => await runningVersion(person) === NEWER, 120_000);
  assert.ok(before.equals(await readFile(copyBefore(person))), "the copy is what it was");
  await quit(person);
});

test("without backups a copy is kept until the new version works", async () => {
  const person = await prepare("no backups");
  server.offer();
  // It is found at the start, without asking.
  await start(person, { UPDATE_CRASH: "handed over" });
  await person.window.waitForText("History");
  await setMessage(person, "before the update");
  await agree(person);
  await person.app.exited;
  const copy = InstallationFile.open(copyBefore(person));
  assert.equal(copy.stoppedCleanly, true);
  assert.equal(copy.getValue("CurrentPDRVersion"), "3.3.16");
  copy.markStopped();
  copy.close();
  await start(person);
  await works(person, NEWER, "before the update");
  await person.window.waitFor("the copy to go", () => !existsSync(copyBefore(person)));
  assert.match(person.app.log(), /Running upgrade to version 3\.3\.17/);
  await quit(person);
});

test("macOS opens the new version without questions, and the old one ends", async () => {
  const person = await prepare("opened by macOS");
  server.offer();
  await start(person, { REOPEN: "1" });
  await person.window.waitForText("History");
  await agree(person);
  assert.equal((await person.app.exited).code, 0);
  const program = join(person.application, "Contents/MacOS/mycontexts-desktop-spike");
  const pid = await waitFor("the new version to run", () => {
    const line = execFileSync("/bin/ps", ["-axo", "pid=,comm="], { encoding: "utf8" }).split("\n").find(line => line.endsWith(` ${program}`));
    return line && Number.parseInt(line, 10);
  });
  try {
    // The PDR has started and was satisfied with the data.
    await waitFor("the copy to go", () => !existsSync(copyBefore(person)));
  } finally {
    process.kill(pid, "SIGKILL");
  }
  const file = join(person.directory, "data", "installation.mycontexts");
  const installation = await waitFor("the PDR to save and end", () => {
    try {
      return InstallationFile.open(file);
    } catch (error) {
      if (!error.inUse) throw error;
      return undefined;
    }
  });
  assert.equal(installation.getValue("CurrentPDRVersion"), "3.3.17");
  installation.markStopped();
  installation.close();
  isIntact(person);
});

test("an update that is interrupted at any moment leaves a version that works", async t => {
  server.offer();
  const person = await prepare("interrupted");
  const reset = async () => { await copyApp(olderApp, join(person.directory, "Applications")); };
  const goesOn = async text => {
    const version = versionOf(person.application);
    await start(person, { UPDATES: `${server.address}nothing` });
    await works(person, version, text);
    await quit(person);
    return version;
  };
  for (const [moment, version] of [["downloaded", OLDER], ["prepared", OLDER], ["installed", NEWER]]) {
    await start(person, { UPDATE_CRASH: moment });
    await person.window.waitForText("History");
    await setMessage(person, `before "${moment}"`);
    await agree(person);
    assert.equal((await person.app.exited).signal, "SIGKILL", moment);
    assert.equal(await goesOn(`before "${moment}"`), version, moment);
    if (version === NEWER) break;
  }

  // And at moments that nobody has chosen. First: how long does it take?
  const again = async () => {
    await rm(join(person.directory, "data"), { recursive: true });
    await rm(join(person.directory, "test.keychain"), { force: true });
    execFileSync("/bin/cp", ["-cR", join(root, "base", "data"), person.directory]);
    makeKeychain(person.directory);
    await reset();
    await start(person);
    await person.window.waitForText("History");
    await setMessage(person, "before the crash");
    await agree(person);
    return Date.now();
  };
  const started = await again();
  await waitForUpdate(person);
  const duration = Date.now() - started;
  await person.window.waitForText("History", 90_000);
  await quit(person);
  const seen = { [OLDER]: 0, [NEWER]: 0 };
  for (let attempt = 1; attempt <= 8; attempt++) {
    await again();
    await delay(duration * attempt / 9);
    person.app.kill();
    await person.app.exited;
    seen[await goesOn("before the crash")] += 1;
  }
  t.diagnostic(`an update takes ${duration} ms; after a crash: ${JSON.stringify(seen)}`);
});

test("when the PDR cannot stop or the backup fails, nothing is installed and the user goes on", async () => {
  server.offer();
  const person = await prepare("failing");
  const folder = join(person.directory, "backups");
  await mkdir(folder);
  await start(person, { UPDATES: `${server.address}latest.json` });
  await person.window.waitForText("History");
  await person.app.question();
  await person.app.choose(1);

  // The PDR cannot save.
  const full = join(person.directory, "disk-full");
  await person.app.checkForUpdates();
  await person.app.question();
  await writeFile(full, "");
  await person.app.choose(0);
  const texts = [];
  for (let count = 0; count < 2; count++) {
    const question = await person.app.question(60_000);
    texts.push(question.text);
    await rm(full, { force: true });
    await person.app.choose(0);
  }
  assert.ok(texts.some(text => /last change was not saved|laatste wijziging is niet opgeslagen/.test(text)), texts.join("\n"));
  assert.ok(texts.some(text => /You can go on|U kunt doorgaan/.test(text)), texts.join("\n"));
  await person.window.waitFor("the PDR", async () => Object.keys((await person.app.status()).clients).length > 0);
  await works(person, OLDER, "Written by the previous version");

  // The PDR does not answer. The user does not want to wait.
  const { pid } = await person.app.status();
  await person.app.checkForUpdates();
  await person.app.question();
  process.kill(pid, "SIGSTOP");
  await person.app.choose(0);
  const question = await person.app.question(60_000);
  assert.equal(question.buttons.length, 2);
  await person.app.choose(1);
  assert.match((await person.app.question()).text, /still busy|nog bezig/);
  await person.app.choose(0);
  process.kill(pid, "SIGCONT");
  await person.window.waitFor("the PDR", async () => {
    const status = await person.app.status();
    return status.pid !== pid && Object.keys(status.clients).length > 0;
  });
  await works(person, OLDER, "Written by the previous version");

  // The PDR crashes after it has been asked to stop. Before that the update would just go on.
  const { pid: next } = await person.app.status();
  await person.app.checkForUpdates();
  await person.app.question();
  process.kill(next, "SIGSTOP");
  const asked = () => person.app.log().split("The PDR makes way").length;
  const before = asked();
  await person.app.choose(0);
  await waitFor("the PDR to be asked", () => asked() > before);
  await delay(500);
  process.kill(next, "SIGKILL");
  await isRefused(person, /stopped working/, "Written by the previous version");

  // The folder for the backups is gone.
  await person.window.click("Set up backups");
  await person.window.click("Choose folder");
  await person.app.question();
  await person.app.choose(folder);
  await person.window.fill("#backupPassphrase", PASSPHRASE);
  await person.window.fill("#backupPassphraseAgain", PASSPHRASE);
  await person.window.click("Start making backups");
  await person.window.waitForText("Last verified backup");
  await rename(folder, `${folder} away`);
  await person.app.checkForUpdates();
  await agree(person);
  await isRefused(person, /that failed|is mislukt/, "after the refusal");
  const status = await person.window.run(() => window.__MYCONTEXTS_HOST__.backup("status"));
  assert.equal(status.problem.code, "folder");
  assert.equal(existsSync(copyBefore(person)), false);

  // When that has been solved, the update succeeds.
  await rename(`${folder} away`, folder);
  await person.app.checkForUpdates();
  await agree(person);
  await waitForUpdate(person);
  await works(person, NEWER, "after the refusal");
  await quit(person);
});

test("an update that is damaged, not signed by us or older is refused", async () => {
  const person = await prepare("refusing");
  const files = join(root, "signed");
  await mkdir(files);
  const signedAs = async (name, version, used, content = good.path) => {
    const path = join(files, name);
    await copyFile(content, path);
    return sign(path, version, used);
  };
  const password = "another synthetic password";
  const others = { ...await generate(password), password };
  const damaged = Buffer.from(good.content);
  damaged[Math.floor(damaged.length / 2)] ^= 1;
  server.offer({ version: OLDER });
  await start(person);
  await person.window.waitForText("History");
  let text = "Written by the previous version";
  for (const offered of [
    { content: damaged },
    { content: good.content.subarray(0, good.content.length - 1000) },
    { signature: await signedAs("others", NEWER, others) },
    { signature: "" },
    { signature: "bm90aGluZw==" },
    // An old version that we did sign, presented as a new one.
    { version: "99.0.0" },
    { version: "99.0.0", signature: await signedAs("older", OLDER, keys) },
  ]) {
    server.offer(offered);
    await person.app.checkForUpdates();
    await agreeAnyway(person);
    await isRefused(person, /damaged, or was not made by|beschadigd, of niet gemaakt/, text);
    text = "after the refusal";
  }
  // What is not newer is not offered at all.
  for (const version of [OLDER, "0.0.9"]) {
    server.offer({ version });
    await person.app.checkForUpdates();
    assert.equal((await person.app.question()).buttons.length, 1);
    await person.app.choose(0);
  }
  await works(person, OLDER, text);
  await quit(person);
});

async function agreeAnyway(person) {
  assert.equal((await person.app.question()).buttons.length, 2);
  await person.app.choose(0);
}

test("without a connection or an answer of the server the application works as usual", async () => {
  const person = await prepare("offline");
  // Nobody is there.
  await start(person, { UPDATES: "http://127.0.0.1:9/latest.json" });
  await works(person, OLDER, "Written by the previous version");
  await person.app.checkForUpdates();
  assert.match((await person.app.question()).text, /does not answer as expected|antwoordt niet zoals verwacht/);
  await person.app.choose(0);
  await quit(person);

  // The server accepts the connection and says nothing. Then it gives something else, and a part of a file.
  server.silent = true;
  server.requests.length = 0;
  await start(person, { UPDATE_EVERY: "2000" });
  await works(person, OLDER);
  await setMessage(person, "while the server is silent");
  assert.ok(server.requests.length > 0);
  assert.equal(person.app.openQuestions(), 0);
  await person.window.waitFor("the application to give up", () => person.app.log().includes("Could not look for a new version"), 45_000);
  server.silent = false;
  for (const answer of ["<html>Welcome</html>", "{}", ""]) {
    server.answers.set("latest.json", answer);
    const seen = server.requests.length;
    await person.window.waitFor("another attempt", () => server.requests.length > seen + 1);
  }
  assert.equal(person.app.openQuestions(), 0, "nobody is bothered with this");
  await works(person, OLDER, "while the server is silent");

  // Later it finds the new version by itself, but the connection fails halfway.
  server.offer();
  await agreeAnyway(person);
  assert.equal(server.requests.at(-1), "latest.json");
  await person.window.waitFor("the file to be fetched", () => server.requests.includes("update"));
  await waitForUpdate(person);
  await works(person, NEWER, "while the server is silent");
  await quit(person);

  const halfway = await prepare("halfway");
  server.offer();
  await start(halfway);
  await halfway.window.waitForText("History");
  await halfway.app.question();
  server.length = good.content.length * 2;
  await halfway.app.choose(0);
  await isRefused(halfway, /does not answer as expected|antwoordt niet zoals verwacht/, "Written by the previous version");
  await quit(halfway);
});

test("keys are in no file or log, and nothing outside was contacted", async () => {
  assert.deepEqual([...repository.missing], []);
  for (const log of logs) {
    assert.doesNotMatch(log, /FIXTURE NETWORK REFUSED/);
    assert.doesNotMatch(log, /"d":"/);
    assert.ok(!log.includes(PASSPHRASE));
  }
  for (const directory of [dora.directory, join(root, "interrupted"), join(root, "failing")]) {
    for (const entry of await readdir(join(directory, "data"), { withFileTypes: true })) {
      if (entry.isFile()) assert.ok(!(await readFile(join(directory, "data", entry.name))).includes('"d":"'), entry.name);
    }
  }
});
