// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Acceptance test of milestone M1 in PLAN.md: the real PDR runs on durable storage, without a window.

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { randomBytes, randomInt } from "node:crypto";
import { copyFile, mkdtemp, open, readFile, rm, stat } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, afterEach, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { Session } from "./account.mjs";
import { generateKeys, killRemainingHosts, startHost } from "./host-client.mjs";
import { startModelRepository } from "./model-repository.mjs";

const KILLS = 20;
// The PDR saves changed roles and contexts every 10 seconds; allow for the save itself.
const SAVE_INTERVAL = 12_000;
const userId = "m1account";
let directory, repository, keys, path;
const start = (mode = "open", file = path) => Session.start({ repository, path: file, mode, userId, keys });

before(async () => {
  directory = await mkdtemp(join(tmpdir(), "mycontexts-m1-"));
  path = join(directory, "installation.mycontexts");
  repository = await startModelRepository();
  keys = await generateKeys();
});
afterEach(killRemainingHosts);
after(async () => {
  await repository?.close();
  if (directory) await rm(directory, { recursive: true, force: true });
});

function assertOffline(session) {
  assert.deepEqual([...repository.missing], [], "every model that was read is in the recording");
  assert.doesNotMatch(session.host.log(), /FIXTURE NETWORK REFUSED/, "nothing else was contacted");
}

let kept;

test("a new account is installed and the PDR starts through the proxy", async () => {
  const session = await start("create");
  assert.equal(session.system, `def:#${userId}desktop`);
  assert.equal(await session.proxy.getPerspectivesUser(), `def:#${userId}`);
  assert.equal(await session.handler.pdrStarted(), true);
  const { invitation, role } = await session.createInvitation();
  await session.setMessage(invitation, "Kept after a normal stop");
  const bytes = randomBytes(3_000_000);
  await session.saveFile(invitation, bytes, "contract.bin", "application/x-contract");
  kept = { invitation, role, bytes };
  assertOffline(session);
  await session.stop();
});

test("a context, a role, a property and a file survive a stop and start", async () => {
  const session = await start();
  assert.ok((await session.invitationRoles()).includes(kept.role));
  assert.equal(await session.filledBy(kept.role), kept.invitation);
  assert.equal(await session.getMessage(kept.invitation), "Kept after a normal stop");
  assert.ok(kept.bytes.equals(Buffer.from(await (await session.getFile(kept.invitation)).arrayBuffer())));
  assertOffline(session);
  await session.stop();
});

test("an account cannot be installed twice or opened with other keys", async () => {
  await assert.rejects(start("create"), /EEXIST|exists/);
  const host = await startHost({ fixturePort: repository.port });
  await host.command("open", { path, mode: "open", identity: { userId: "someone", keys } });
  const { handler, refused } = await host.connect();
  handler.runPDR("someone", { systemIdentifier: `${userId}desktop`, perspectivesUser: userId }, {}).catch(() => {});
  await assert.rejects(refused, /another account/);
  await host.stop();
});

test(`after ${KILLS} forced kills during writes the PDR starts, has what was saved and can write`, async t => {
  // number: the last value sent; safe: the highest value that must still be there after a kill.
  const counter = { invitation: undefined, number: 0, safe: 0 };
  const confirmed = new Map(); // Contexts that must still be there, with their message.
  let session = await start();
  ({ invitation: counter.invitation } = await session.createInvitation());
  await session.setMessage(counter.invitation, "0");
  await session.save();

  for (let kill = 1; kill <= KILLS; kill++) {
    const confirmations = [];
    const unsaved = new Map();
    let killed = false;
    const writing = (async () => {
      while (!killed) {
        const number = ++counter.number;
        await session.setMessage(counter.invitation, String(number));
        confirmations.push({ number, at: Date.now() });
        if (number % 5 === 0) {
          const { invitation, role } = await session.createInvitation();
          await session.setMessage(invitation, `context ${number}`);
          const bytes = randomBytes(randomInt(1, 200_000));
          await session.saveFile(invitation, bytes, `${number}.bin`, "application/octet-stream");
          unsaved.set(invitation, { role, bytes, message: `context ${number}` });
        }
        if (number % 11 === 0) {
          const before = [...unsaved];
          await session.save();
          counter.safe = number;
          for (const [invitation, content] of before) confirmed.set(invitation, content);
        }
      }
    })().catch(error => {
      if (!killed) throw error;
    });
    // Three of the runs last long enough for the periodic save, without which no value is safe.
    await Promise.race([writing, delay(kill % 7 === 0 ? 13_000 + randomInt(3000) : randomInt(20, 2500))]);
    const killedAt = Date.now();
    killed = true;
    await session.kill();
    await writing;
    for (const { number, at } of confirmations) {
      if (killedAt - at > SAVE_INTERVAL) counter.safe = Math.max(counter.safe, number);
    }

    session = await start();
    const value = Number(await session.getMessage(counter.invitation));
    assert.ok(value >= counter.safe && value <= counter.number, `kill ${kill}: found ${value}, expected ${counter.safe} to ${counter.number}`);
    counter.safe = value;
    const roles = await session.invitationRoles();
    for (const [invitation, { role, bytes, message }] of confirmed) {
      assert.ok(roles.includes(role), `kill ${kill}: role ${role} is missing`);
      assert.equal(await session.filledBy(role), invitation);
      assert.equal(await session.getMessage(invitation), message);
      assert.ok(bytes.equals(Buffer.from(await (await session.getFile(invitation)).arrayBuffer())), `kill ${kill}: file of ${message} differs`);
    }
    t.diagnostic(`kill ${kill}: value ${value} of ${counter.number}, ${confirmed.size} contexts checked`);
  }

  await session.setMessage(counter.invitation, "written after the last kill");
  await session.stop();
  session = await start();
  assert.equal(await session.getMessage(counter.invitation), "written after the last kill");
  assert.equal(await session.getMessage(kept.invitation), "Kept after a normal stop");
  assert.ok(kept.bytes.equals(Buffer.from(await (await session.getFile(kept.invitation)).arrayBuffer())));
  assertOffline(session);
  await session.stop();
});

test("a missing or damaged installation gives a clear error and is not replaced", async () => {
  const missing = join(directory, "missing.mycontexts");
  await assert.rejects(start("open", missing), /The installation file is missing/);
  await assert.rejects(stat(missing), { code: "ENOENT" });

  const damaged = join(directory, "damaged.mycontexts");
  await copyFile(path, damaged);
  const file = await open(damaged, "r+");
  const { size } = await file.stat();
  await file.write(Buffer.alloc(65_536, 0x5a), 0, 65_536, Math.floor(size / 2 / 4096) * 4096);
  await file.close();
  const content = await readFile(damaged);
  await assert.rejects(start("open", damaged), /damaged or not recognised/);
  assert.ok(content.equals(await readFile(damaged)));

  const unfinished = join(directory, "unfinished.mycontexts");
  const host = await startHost({ fixturePort: repository.port });
  await host.command("open", { path: unfinished, mode: "create", identity: { userId, keys } });
  await host.kill();
  await assert.rejects(start("open", unfinished), /never completed/);
});

test("private keys are not in the installation file", async () => {
  const content = await readFile(path);
  for (const key of [keys.signingPrivateKey, keys.transportPrivateKey]) assert.equal(content.includes(key.d), false);
});
