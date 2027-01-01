// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M7 in PLAN.md: going on with a backup after losing the computer.
// Dora loses her computer and goes on with a backup on another one, and by mistake on other ones too. Bram
// uses MyContexts in Chrome and Carla in the desktop application. See m4.test.mjs for their network.

/* global document, File, window -- in functions that run in a window */

import assert from "node:assert/strict";
import { randomInt } from "node:crypto";
import { mkdir, mkdtemp, readdir, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { after, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { stableNames } from "./account.mjs";
import { killRemainingBrowsers, startBrowser } from "./browser-app.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { startModelRepository } from "./model-repository.mjs";
import { records } from "./records.mjs";
import { acceptInvitation, finishInstallation, getProperty, invite, openInstaller, signUp } from "./screens.mjs";
import { startNetwork } from "./test-network.mjs";

const PASSPHRASE = "correct horse battery staple";
const LIMIT = 60_000;
const logs = [];
const dora = { name: "dora" }, second = { name: "second" }, third = { name: "third" }, fourth = { name: "fourth" }, carla = { name: "carla" }, bram = { name: "bram" };
let root, repository, network, id, bs, folder;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-m7-"));
  folder = join(root, "external disk");
  await mkdir(folder);
  repository = await startModelRepository();
  network = await startNetwork({ repository });
  id = stableNames(repository.mapping());
  bs = stableNames(repository.mapping("zjuzxbqpgc"), "model://perspectives.domains#BrokerServices");
  for (const person of [dora, second, third, fourth, bram, carla]) person.line = await network.addLine();
});
after(async () => {
  killRemainingApps();
  killRemainingBrowsers();
  await network?.close();
  await repository?.close();
  if (root && !process.env.MYCONTEXTS_TEST_KEEP) await rm(root, { recursive: true, force: true });
});

async function start(person) {
  if (person === bram) {
    person.app = await startBrowser({ directory: join(root, "bram"), line: bram.line });
    person.window = await person.app.open();
  } else {
    person.app = await startApp({ directory: join(root, person.name), repository, line: person.line });
    person.window = person.app.window("main");
  }
}

async function quit(person) {
  if (person === bram) await person.app.close();
  else await person.app.quit();
  logs.push(person.app.log());
}

const message = () => [id("Invitation$External$Message"), `${id("Invitation")}$External`];
const setMessage = (person, invitation, text) =>
  person.window.pdr("setProperty", invitation, id("Invitation$External$Message"), text, id("Invitation$Inviter"));
const getMessage = (person, invitation) => getProperty(person.window, invitation, ...message());
const lastName = () => id("Identifiable$LastName");
const setLastName = (person, name) => person.window.pdr("setProperty", person.user, lastName(), name, id("SocialEnvironment$SystemUser"));
const getLastName = (person, other) => getProperty(person.window, other.user, lastName(), id("TheWorld$PerspectivesUsers"));
const receives = (person, what, text) => person.window.waitFor(`"${text}"`, async () => await what() === text, LIMIT);
const status = person => person.window.run(() => window.__MYCONTEXTS_HOST__.backup("status"));
const recoveryStatus = person => person.window.run(() => window.__MYCONTEXTS_HOST__.backup("recoveryStatus"));
const refused = attempt => assert.rejects(attempt, /read-only copy/);

async function backUp(person) {
  const known = await readdir(folder);
  await person.window.run(() => window.__MYCONTEXTS_HOST__.backup("now").then(() => "made"));
  return join(folder, (await readdir(folder)).find(name => !known.includes(name)));
}

async function chooseIn(person, button, path) {
  await person.window.click(button);
  await person.app.question();
  await person.app.choose(path);
  await person.window.waitForText(path);
}

async function openBackup(person, path) {
  await start(person);
  await person.window.click("Open a backup");
  await chooseIn(person, "Choose backup", path);
  await person.window.fill("#restorePassphrase", PASSPHRASE);
  await person.window.click("Open", ".modal-footer button");
  await person.window.waitForText("This is a backup: your MyContexts as it was on", LIMIT);
  await person.window.waitForText("History", LIMIT);
  person.user = dora.user;
}

async function continueHere(person, button = "Continue with this backup") {
  await person.window.click(button);
  await person.window.click(button, ".alert button.btn-primary");
}

async function handled() {
  await delay(500);
  await bram.window.waitFor("the queues to be empty", async () => Object.values(await network.queues())
    .filter(({ consumers }) => consumers > 0).every(({ messages }) => messages === 0), LIMIT);
}

// All that an installation has recorded, after it has quit.
const recordsOf = person => records(join(root, person.name, "data", "installation.mycontexts"));

// Every causal counter of a user stands for one change, wherever that is known. So does every version of what
// is shared with others, except for the last changes of the lost computer, which nobody has accepted.
function assertNothingUsedTwice(lost, ...copies) {
  const uses = new Map();
  const shared = new Set(copies.flatMap(copy => [...copy.shared]));
  for (const { deltas } of [...copies, lost]) {
    for (const { resourceKey, resourceVersion, author, deltaId, deltaType, count } of deltas) {
      // This stands in the place of the change that it repeats.
      if (deltaType === "PropertyCheckpoint") continue;
      for (const use of [deltas !== lost.deltas && shared.has(resourceKey) && `${author} ${resourceKey} ${resourceVersion}`, count].filter(Boolean)) {
        assert.equal(uses.get(use) ?? deltaId, deltaId, `used twice: ${use}`);
        uses.set(use, deltaId);
      }
    }
  }
  assert.ok(uses.size > 100 && shared.size > 20);
}

test("three people work together and one of them makes backups", async () => {
  await Promise.all([dora, bram, carla].map(start));
  await Promise.all([[dora, "doramac"], [bram, "bramweb"], [carla, "carlamac"]].map(async ([person, device]) => {
    await openInstaller(person.window, device);
    await person.window.click("Install", ".modal-footer button");
    await finishInstallation(person.window);
    person.user = await person.window.pdr("getPerspectivesUser");
    await signUp(person.app, person.window, bs);
  }));
  await setLastName(dora, "Dora");
  dora.with = {};
  for (const person of [bram, carla]) {
    const invitation = await invite(dora.app, dora.window, id, `Shall we work together, ${person.name}?`);
    await acceptInvitation(person.app, person.window, id, invitation);
    dora.with[person.name] = invitation.invitation;
    await setLastName(person, person.name);
    await receives(dora, () => getLastName(dora, person), person.name);
  }
  await dora.window.click("Set up backups");
  await chooseIn(dora, "Choose folder", folder);
  await dora.window.fill("#backupPassphrase", PASSPHRASE);
  await dora.window.fill("#backupPassphraseAgain", PASSPHRASE);
  await dora.window.click("Start making backups");
  await dora.window.waitForText("Last verified backup");
  await handled();
  dora.backup = await backUp(dora);
});

test("after the backup much more happens, until the computer is lost", async () => {
  for (const person of [bram, carla]) {
    for (let count = 1; count <= 3; count++) await setMessage(dora, dora.with[person.name], `after the backup ${count}`);
    await receives(person, () => getMessage(person, dora.with[person.name]), "after the backup 3");
    await setLastName(person, `${person.name}, later`);
    await receives(dora, () => getLastName(dora, person), `${person.name}, later`);
  }
  await setLastName(dora, "Dora, later");
  await receives(bram, () => getLastName(bram, dora), "Dora, later");
  // A context that the backup does not have.
  const invitation = await invite(dora.app, dora.window, id, "A new subject");
  await acceptInvitation(bram.app, bram.window, id, invitation);
  dora.new = invitation.invitation;
  await setMessage(dora, dora.new, "A new subject, discussed");
  await receives(bram, () => getMessage(bram, dora.new), "A new subject, discussed");
  await handled();

  // One message gets lost. Bram cannot use the next one without it, and will have no time to ask for it.
  await quit(bram);
  const queue = await dora.window.waitFor("the queue of Bram", async () =>
    Object.entries(await network.queues()).find(([, { consumers }]) => consumers === 0)?.[0]);
  const waiting = async () => (await network.queues())[queue].messages;
  await setMessage(dora, dora.new, "never arrived");
  await dora.window.waitFor("the message to be sent", async () => await waiting() > 0);
  await delay(1000);
  await network.purge(queue);
  await setMessage(dora, dora.new, "arrived too early");
  await dora.window.waitFor("the message to be sent", async () => await waiting() > 0);
  await start(bram);
  await bram.window.waitForText("History");
  await handled();
  assert.equal(await getMessage(bram, dora.new), "A new subject, discussed");

  // Without a connection Dora changes something that nobody will hear about for now.
  dora.line.cut();
  await dora.window.waitFor("the connection to be gone", () => !dora.line.connected());
  await setMessage(dora, dora.with.bram, "on the old computer");
  await delay(3000);
  await quit(dora);
  // These messages wait for her.
  await setLastName(bram, "Bram, waiting");
  await setLastName(carla, "Carla, waiting");
});

// Kills the PDR and checks that nothing can be changed when it has started again.
async function interrupt(person) {
  const { pid } = await person.app.status();
  process.kill(pid, "SIGKILL");
  await person.window.waitFor("another PDR", async () => (await person.app.status()).pid !== pid);
  await person.window.waitForText("is asking your contacts", LIMIT);
  await stillRecovering(person);
}

async function stillRecovering(person) {
  assert.equal((await status(person)).access, "recovering");
  await person.window.waitFor("the PDR to refuse", async () => {
    await refused(setMessage(person, dora.with.bram, "too early"));
    return true;
  });
}

const recovers = (person, limit = 2 * LIMIT) =>
  person.window.waitFor("the end of recovery", async () => (await status(person)).access === "writable" && await recoveryStatus(person).then(status => status?.finished), limit);

test("a user goes on with the backup when all contacts have told what they know", async t => {
  await quit(carla);
  await openBackup(second, dora.backup);
  await receives(second, () => getMessage(second, dora.with.bram), "Shall we work together, bram?");
  await continueHere(second);
  await second.window.waitForText("is asking your contacts", LIMIT);
  // Whenever it is interrupted, it goes on afterwards.
  await interrupt(second);
  await delay(2000);
  await interrupt(second);
  await second.window.waitForText("1 of 2 contacts have answered", LIMIT);
  await second.window.waitForText("Still waiting for: carla");
  assert.equal(await getMessage(second, dora.with.bram), "after the backup 3");
  await stillRecovering(second);
  await quit(second);
  await start(second);
  await second.window.waitForText("1 of 2 contacts have answered", LIMIT);
  await stillRecovering(second);

  // By mistake Dora does the same on yet another computer. Nobody goes on until she has chosen.
  await openBackup(third, dora.backup);
  await continueHere(third);
  for (const person of [second, third]) await person.window.waitForText("Only one of them can go on.", LIMIT);
  await start(carla);
  await handled();
  await delay(8000);
  for (const person of [second, third]) await stillRecovering(person);
  await continueHere(second, "Continue here");
  await third.window.waitForText("you continued with a backup of this MyContexts on another computer", LIMIT);
  await quit(third);
  await recovers(second);
  await second.window.waitForText("was recovered from a backup", LIMIT);
  assert.equal(await getMessage(second, dora.with.bram), "after the backup 3");
  assert.equal(await getMessage(second, dora.with.carla), "after the backup 3");
  await receives(second, () => getLastName(second, bram), "Bram, waiting");
  await receives(second, () => getLastName(second, carla), "Carla, waiting");
  assert.equal(await getLastName(second, dora), "Dora, later");
  assert.equal(await getMessage(second, dora.new), "A new subject, discussed");
  const { contexts, lost, stuck, refused: nothing } = await recoveryStatus(second);
  assert.deepEqual(contexts.map(({ role }) => role), [dora.new]);
  assert.deepEqual([lost, stuck, nothing], [[{ what: "Message", value: "arrived too early" }], [], []]);

  // The user hears what cannot come back.
  await second.window.click("Show", ".alert button");
  await second.window.waitForText("without sharing it with anyone has not come back");
  await second.window.waitForText("These came back from your contacts");
  await second.window.waitForText("Message: arrived too early");
  t.diagnostic(await second.window.run(() => document.querySelector("section h3").parentElement.innerText));

  await workTogether(second, "the new computer");
  await setMessage(second, dora.new, "said again");
  await receives(bram, () => getMessage(bram, dora.new), "said again");
});

// Both others see what this person changes, and the other way round.
async function workTogether(person, text) {
  for (const other of [bram, carla]) {
    await setMessage(person, dora.with[other.name], `${other.name}, from ${text}`);
    await receives(other, () => getMessage(other, dora.with[other.name]), `${other.name}, from ${text}`);
    await setLastName(other, `${other.name}, to ${text}`);
    await receives(person, () => getLastName(person, other), `${other.name}, to ${text}`);
  }
  await setLastName(person, `Dora, ${text}`);
  for (const other of [bram, carla]) await receives(other, () => getLastName(other, dora), `Dora, ${text}`);
}

test("the old computer turns up, and cannot overwrite anything", async () => {
  dora.line.restore();
  await start(dora);
  await dora.window.waitForText("you continued with a backup of this MyContexts on another computer", LIMIT);
  assert.equal((await status(dora)).access, "superseded");
  await receives(dora, () => getMessage(dora, dora.with.bram), "on the old computer");
  await refused(setMessage(dora, dora.with.bram, "still trying"));
  for (const person of [second, bram]) assert.equal(await getMessage(person, dora.with.bram), "bram, from the new computer");
  // It is kept, and the user sees it.
  await second.window.waitFor("what the old computer sent", async () => (await recoveryStatus(second)).refused.length > 0, LIMIT);
  assert.deepEqual((await recoveryStatus(second)).refused, [{ what: "Message", value: "on the old computer" }]);
  await quit(second);
  await start(second);
  await second.window.waitForText("The computer that you replaced has sent changes.", LIMIT);
  await second.window.click("Show", ".alert button");
  await second.window.waitForText("Message: on the old computer");
  await quit(dora);
  await start(dora);
  await dora.window.waitForText("you continued with a backup of this MyContexts on another computer", LIMIT);
  await quit(dora);
  await workTogether(second, "the second computer");
});

test("going on with two copies leads to a choice, and nothing is lost", async t => {
  await openBackup(fourth, dora.backup);
  await continueHere(fourth);
  await fourth.window.waitForText("Only one of them can go on.", LIMIT);
  await second.window.waitForText("You have also continued with another copy", 2 * LIMIT);
  await refused(setMessage(fourth, dora.with.bram, "too early"));
  await quit(fourth);

  // She chooses the one that she had rejected before.
  await start(third);
  await third.window.waitForText("you continued with a backup of this MyContexts on another computer", LIMIT);
  await quit(carla);
  await continueHere(third, "Continue here");
  // This copy had not heard of the last decision yet.
  await third.window.waitForText("Only one of them can go on.", LIMIT);
  await continueHere(third, "Continue here");
  await third.window.waitForText("is asking your contacts", LIMIT);
  for (let count = 0; count < 3; count++) {
    const moment = randomInt(4000);
    t.diagnostic(`interrupted after ${moment} ms`);
    await delay(moment);
    await interrupt(third);
  }
  await third.window.waitForText("1 of 2 contacts have answered", 2 * LIMIT);
  await second.window.waitForText("you continued with a backup of this MyContexts on another computer", LIMIT);
  await refused(setMessage(second, dora.with.bram, "too late"));
  assert.equal(await getMessage(second, dora.with.bram), "bram, from the second computer");
});

test("a user can go on without somebody who does not answer; what they share stays locked until then", async () => {
  await third.window.click("Continue without them");
  await third.window.waitForText("stays locked until they have answered");
  await third.window.click("Continue without them", ".alert button.btn-primary");
  await recovers(third);
  await third.window.waitForText("is locked until they have answered", LIMIT);
  await setMessage(third, dora.with.bram, "without Carla");
  await receives(bram, () => getMessage(bram, dora.with.bram), "without Carla");
  const locked = attempt => assert.rejects(attempt, /has not yet told/);
  const known = await getMessage(third, dora.with.carla);
  await locked(setMessage(third, dora.with.carla, "too early"));
  await locked(setLastName(third, "too early"));
  assert.equal(await getMessage(third, dora.with.carla), known);
  const invitationFile = () => third.window.run(async (role, property) => (await (await window.pdr).getFile(role, property)).text(),
    dora.with.carla, id("Invitation$External$SerialisedInvitation"));
  const file = await invitationFile();
  await locked(third.window.run(async (role, property, inviter) => (await window.pdr).saveFile(
    { roleFileName: role, fileName: "x.txt", mimeType: "text/plain", propertyType: property }, new File(["x"], "x.txt"), inviter),
  dora.with.carla, id("Invitation$External$SerialisedInvitation"), id("Invitation$Inviter")));
  assert.equal(await invitationFile(), file);

  await start(carla);
  await third.window.waitFor("the answer of Carla", async () => (await recoveryStatus(third)).peers.every(({ answered }) => answered), 2 * LIMIT);
  assert.equal(await getMessage(third, dora.with.carla), "carla, from the second computer");
  assert.equal(await getLastName(third, dora), "Dora, the second computer");
  await workTogether(third, "the third computer");
});

test("nothing has been used twice, everything has been handled, and all know the same", async () => {
  await handled();
  for (const person of [second, third, carla]) await quit(person);
  const [first, next, last, other] = [dora, second, third, carla].map(recordsOf);
  assertNothingUsedTwice(first, next, last, other);
  for (const { pending } of [last, other]) assert.deepEqual(pending, []);
  const known = new Set(last.deltas.map(({ deltaId }) => deltaId));
  const missing = other.deltas.filter(({ author, deltaId }) => author === dora.user.replace(/^.*#/, "") && !known.has(deltaId));
  assert.deepEqual(missing, []);
});

test("nothing outside this computer was contacted", () => {
  assert.deepEqual([...repository.missing], []);
  for (const log of logs) assert.doesNotMatch(log, /FIXTURE NETWORK REFUSED/);
});
