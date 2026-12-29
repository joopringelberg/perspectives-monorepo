// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M4 in PLAN.md: desktop and browser users work together.
// Dora uses the desktop application, on two computers. Bram uses MyContexts in Chrome. Their messages go
// through the RabbitMQ server on this computer; see test-network.mjs.

import assert from "node:assert/strict";
import { randomInt } from "node:crypto";
import { mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { after, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { stableNames } from "./account.mjs";
import { killRemainingBrowsers, startBrowser } from "./browser-app.mjs";
import { killRemainingApps, startApp } from "./desktop-app.mjs";
import { startModelRepository } from "./model-repository.mjs";
import {
  acceptInvitation, chooseFurtherInstallation, exportIdentity, finishInstallation, follow, followed, getProperty, invite, openInstaller, signUp,
} from "./screens.mjs";
import { startNetwork } from "./test-network.mjs";

// A dead connection is noticed after two missed heartbeats, that is 20 seconds, and tried again after 5.
const RECONNECT_LIMIT = 60_000;
const CRASHES = 6;
const logs = [];
const dora = {}, laptop = {}, bram = {};
let root, repository, network, id, bs, keyFile;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-m4-"));
  repository = await startModelRepository();
  network = await startNetwork({ repository });
  id = stableNames(repository.mapping());
  bs = stableNames(repository.mapping("zjuzxbqpgc"), "model://perspectives.domains#BrokerServices");
  for (const person of [dora, laptop, bram]) person.line = await network.addLine();
});
after(async () => {
  killRemainingApps();
  killRemainingBrowsers();
  await network?.close();
  await repository?.close();
  if (root) await rm(root, { recursive: true, force: true });
});

async function startDesktop(person, name) {
  person.app = await startApp({ directory: join(root, name), repository, line: person.line });
  person.window = person.app.window("main");
}

async function quitDesktop(person) {
  await person.app.quit();
  logs.push(person.app.log());
}

async function reopenDesktop(person, name) {
  await startDesktop(person, name);
  await person.window.waitForText("History");
}

async function openBrowser() {
  bram.app = await startBrowser({ directory: join(root, "bram"), line: bram.line });
  bram.window = await bram.app.open();
}

const setMessage = (person, invitation, text) =>
  person.window.pdr("setProperty", invitation, id("Invitation$External$Message"), text, id("Invitation$Inviter"));
const getMessage = (person, invitation) =>
  getProperty(person.window, invitation, id("Invitation$External$Message"), `${id("Invitation")}$External`);
const receivesMessage = (person, invitation, text, limit = RECONNECT_LIMIT) =>
  person.window.waitFor(`message "${text}"`, async () => await getMessage(person, invitation) === text, limit);

const setLastName = (person, name) =>
  person.window.pdr("setProperty", person.user, id("Identifiable$LastName"), name, id("SocialEnvironment$SystemUser"));
const getLastName = (person, other) => getProperty(person.window, other.user, id("Identifiable$LastName"), id("TheWorld$PerspectivesUsers"));
const receivesLastName = (person, other, name, limit = RECONNECT_LIMIT) =>
  person.window.waitFor(`last name "${name}"`, async () => await getLastName(person, other) === name, limit);

async function allMessagesHandled() {
  // The queue of an installation that is not running keeps its messages.
  await dora.window.waitFor("the queues to be empty", async () => {
    const connected = Object.values(await network.queues()).filter(({ consumers }) => consumers > 0);
    return connected.length >= 2 && connected.every(({ messages }) => messages === 0);
  });
}

test("a desktop and a browser installation connect through an invitation", async () => {
  await startDesktop(dora, "dora");
  await openBrowser();
  await Promise.all([[dora, "doramac"], [bram, "bramweb"]].map(async ([person, device]) => {
    await openInstaller(person.window, device);
    await person.window.click("Install", ".modal-footer button");
    if (person === dora) {
      await person.window.click("Download your MyContexts-passport");
      keyFile = await person.window.waitFor("the key file", async () => {
        const name = (await readdir(dora.app.paths.downloads)).find(name => name.endsWith("_keypair.json"));
        const content = name && await readFile(join(dora.app.paths.downloads, name), "utf8");
        return content && JSON.parse(decodeURIComponent(content)) && content;
      });
    }
    await finishInstallation(person.window);
    person.user = await person.window.pdr("getPerspectivesUser");
    await signUp(person.app, person.window, bs);
  }));
  const queues = Object.values(await network.queues());
  assert.equal(queues.length, 2, "each has a queue");

  await setLastName(dora, "Desktop");
  await setLastName(bram, "Browser");
  const invitation = await invite(dora.app, dora.window, id, "Shall we work together?");
  await acceptInvitation(bram.app, bram.window, id, invitation);
  dora.invitation = invitation.invitation;
  assert.equal(await getMessage(bram, dora.invitation), "Shall we work together?");
  await receivesLastName(dora, bram, "Browser");
  assert.equal(await getLastName(bram, dora), "Desktop");
});

test("both see each other's changes", async () => {
  await setMessage(dora, dora.invitation, "From the desktop");
  await receivesMessage(bram, dora.invitation, "From the desktop", 10_000);
  await setLastName(bram, "Browser, changed");
  await receivesLastName(dora, bram, "Browser, changed", 10_000);
  await allMessagesHandled();
});

test("changes made while one of them is offline arrive after reconnecting, once", async () => {
  const messageType = [id("Invitation$External$Message"), `${id("Invitation")}$External`];
  const nameType = [id("Identifiable$LastName"), id("TheWorld$PerspectivesUsers")];
  let round = 0;
  async function duringInterruption(interrupt, restore) {
    round += 1;
    await follow(bram.window, `messages${round}`, dora.invitation, ...messageType);
    await follow(dora.window, `names${round}`, bram.user, ...nameType);
    await interrupt();
    for (let change = 1; change <= 3; change++) {
      await setMessage(dora, dora.invitation, `message ${round}.${change}`);
      await setLastName(bram, `name ${round}.${change}`);
    }
    await delay(7000);
    assert.notEqual(await getMessage(bram, dora.invitation), `message ${round}.3`);
    assert.notEqual(await getLastName(dora, bram), `name ${round}.3`);
    await restore();
    await Promise.all([receivesMessage(bram, dora.invitation, `message ${round}.3`), receivesLastName(dora, bram, `name ${round}.3`)]);
    await allMessagesHandled();
    for (const [window, name] of [[bram.window, `messages${round}`], [dora.window, `names${round}`]]) {
      const values = await followed(window, name);
      assert.equal(new Set(values).size, values.length, `nothing arrives twice: ${values}`);
      assert.match(values.at(-1), /\.3$/);
    }
  }
  for (const { line } of [dora, bram]) {
    await duringInterruption(() => line.cut(), () => line.restore());
    // As when a computer sleeps: nobody closes the connection.
    await duringInterruption(() => line.silence(), () => line.restore());
  }

  // One of them has not started MyContexts at all.
  await quitDesktop(dora);
  await setLastName(bram, "while the desktop was closed");
  await reopenDesktop(dora, "dora");
  await receivesLastName(dora, bram, "while the desktop was closed");
  await bram.app.close();
  await setMessage(dora, dora.invitation, "while the browser was closed");
  await openBrowser();
  await receivesMessage(bram, dora.invitation, "while the browser was closed");
});

test("two installations of the same user each receive messages", async () => {
  const identity = await exportIdentity(dora.window, id);
  await startDesktop(laptop, "laptop");
  await openInstaller(laptop.window, "doralaptop");
  await chooseFurtherInstallation(laptop.window, identity);
  await laptop.window.choose("#formKeyFileUploadNotFirstInstallation", "keys.json", "application/json", keyFile);
  await laptop.window.waitFor("the installation to start", async () => {
    const text = await laptop.window.text();
    if (text.includes("Install MyContexts")) await laptop.window.click("Install", ".modal-footer button");
    return text.includes("MyContexts installation");
  });
  await finishInstallation(laptop.window);
  assert.equal(await laptop.window.pdr("getPerspectivesUser"), dora.user);
  await signUp(laptop.app, laptop.window, bs);
  await laptop.window.waitFor("a queue for each installation", async () => {
    const queues = Object.values(await network.queues());
    return queues.length === 3 && queues.every(({ consumers }) => consumers === 1);
  });

  await setLastName(bram, "for both");
  await Promise.all([dora, laptop].map(person => receivesLastName(person, bram, "for both", 10_000)));
  laptop.line.cut();
  await setLastName(bram, "one of them later");
  await receivesLastName(dora, bram, "one of them later", 10_000);
  assert.equal(await getLastName(laptop, bram), "for both");
  laptop.line.restore();
  await receivesLastName(laptop, bram, "one of them later");
  await quitDesktop(laptop);
});

test("a message that arrives during a crash is not lost", async t => {
  const fromBram = [];
  for (let count = 1; count <= 4; count++) {
    const invitation = await invite(bram.app, bram.window, id, `Invitation ${count} from the browser`);
    await acceptInvitation(dora.app, dora.window, id, invitation);
    fromBram.push(invitation.invitation);
  }
  await allMessagesHandled();

  for (let crash = 1; crash <= CRASHES; crash++) {
    const { pid } = await dora.app.status();
    // Every other time the PDR is killed when it has recorded the first message but not yet its result.
    const precisely = crash % 2 === 1;
    if (precisely) await writeFile(join(root, "dora", "crash-after-writing"), `crash ${crash}`);
    const sending = Promise.all(fromBram.map(invitation => setMessage(bram, invitation, `crash ${crash}`)));
    const own = setMessage(dora, dora.invitation, `own ${crash}`).catch(() => {});
    // Sending takes some seconds, so that this is before, during or after the arrival of each message.
    const moment = randomInt(20, 9000);
    if (!precisely) {
      await delay(moment);
      process.kill(pid, "SIGKILL");
    }
    await sending;
    await dora.window.waitFor("another PDR", async () => (await dora.app.status()).pid !== pid);
    await dora.window.waitForText("History");
    for (const invitation of fromBram) await receivesMessage(dora, invitation, `crash ${crash}`);
    // Its own change is either lost for everyone or for nobody.
    void own;
    const kept = await getMessage(dora, dora.invitation);
    await receivesMessage(bram, dora.invitation, kept);
    await allMessagesHandled();
    assert.equal(await getMessage(bram, dora.invitation), kept);
    t.diagnostic(`crash ${crash} ${precisely ? "while handling a message" : `after ${moment} ms`}: all messages arrived; own change ${kept === `own ${crash}` ? "kept" : "lost"} on both sides`);
    // The application does not start a PDR again more than three times in a row.
    if (crash % 3 === 0) {
      await quitDesktop(dora);
      await reopenDesktop(dora, "dora");
    }
  }

  // The browser cannot be cut off at any moment, but what it has shown and acknowledged is saved.
  await setMessage(dora, dora.invitation, "just before the browser crashes");
  await receivesMessage(bram, dora.invitation, "just before the browser crashes", 10_000);
  await allMessagesHandled();
  await bram.app.kill();
  await openBrowser();
  await receivesMessage(bram, dora.invitation, "just before the browser crashes");
  await quitDesktop(dora);
});

test("nothing outside this computer was contacted", () => {
  assert.deepEqual([...repository.missing], []);
  for (const log of logs) assert.doesNotMatch(log, /FIXTURE NETWORK REFUSED/);
});
