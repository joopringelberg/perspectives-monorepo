// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { spawnSync } from "node:child_process";
import { randomBytes } from "node:crypto";
import { copyFile, mkdir, mkdtemp, readdir, readFile, rm, stat, truncate, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { after, before, test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { URL } from "node:url";
import { createSecret, setStage, STAGE } from "../host/backup-file.mjs";
import { Backups, startTask, superseded } from "../host/backups.mjs";
import { InstallationFile } from "../host/installation-file.mjs";

const passphrase = "a passphrase für tests";
const identity = { account: "someone", bundle: { signingPrivateKey: { d: "secret-key-material" } } };
let root, secret, folder;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-backup-"));
  folder = join(root, "backups");
  await mkdir(folder);
  secret = await createSecret(passphrase);
});
after(() => rm(root, { recursive: true, force: true }));

const put = (file, key, value) => file.write("a_entities", [{ type: "put", key: Buffer.from(key), value: Buffer.from(value) }]);

async function installation(name) {
  const directory = join(root, name);
  await mkdir(directory);
  const file = InstallationFile.create(join(directory, "installation"));
  file.openDatabase("a_entities");
  put(file, "large", randomBytes(3_000_000));
  file.markComplete({ perspectivesUserId: "someone" });
  file.groupWrites();
  const backups = new Backups({ file, directory, identity });
  backups.configure({ secret });
  return { directory, file, backups };
}

const restore = (source, target, words = passphrase) => startTask("restore", { source, target, passphrase: words }).result;
const latest = async (inFolder = folder) => join(inFolder, (await readdir(inFolder)).filter(name => name.endsWith(".mycontexts-backup")).sort().at(-1));

test("a backup has what was committed at one moment, and opens read-only without ever changing", async () => {
  const { file, backups, directory } = await installation("ordinary");
  put(file, "1", "committed");
  file.commit();
  put(file, "2", "not yet committed");
  backups.configure({ folder, make: true });
  assert.equal(backups.status().busy, true);
  file.commit();
  put(file, "1", "changed during the backup");
  file.commit();
  await backups.make();
  const status = backups.status();
  assert.equal(status.warning, undefined);
  assert.deepEqual(await readdir(folder), [status.last.name]);
  assert.deepEqual((await readdir(directory)).sort(), ["backup.json", "installation", "installation-wal"]);

  // Another process still cannot open the installation that is in use.
  const other = spawnSync(process.execPath, ["--no-warnings", "--input-type=module", "-e",
    `import { InstallationFile } from ${JSON.stringify(new URL("../host/installation-file.mjs", import.meta.url).href)}; InstallationFile.open(${JSON.stringify(file.path)});`]);
  assert.match(String(other.stderr), /in use/);

  const target = join(root, "restored");
  const result = await restore(await latest(), target);
  assert.equal(result.access, "readonly");
  assert.deepEqual(result.keys, identity.bundle);
  const before = await readFile(target);
  const restored = InstallationFile.open(target);
  assert.equal(restored.access, "readonly");
  assert.equal(restored.accessSince, result.made);
  restored.openDatabase("a_entities");
  assert.equal(String(restored.get("a_entities", Buffer.from("1"))), "committed");
  assert.equal(restored.get("a_entities", Buffer.from("2")), undefined);
  restored.openDatabase("new_database");
  put(restored, "1", "cannot stay");
  restored.commit();
  assert.equal(String(restored.get("a_entities", Buffer.from("1"))), "cannot stay");
  assert.throws(() => restored.setAccess("writable", null), /stays as it is/);
  restored.markStopped();
  restored.close();
  assert.ok(before.equals(await readFile(target)));
  file.close();
});

test("a damaged, incomplete or foreign file and a wrong passphrase are refused and leave nothing behind", async () => {
  const good = await latest();
  const content = await readFile(good);
  assert.ok(!content.includes("secret-key-material"));
  const bad = join(root, "bad");
  const target = join(root, "never");
  const refused = async (code, change) => {
    await copyFile(good, bad);
    await change?.();
    await assert.rejects(restore(bad, target), { code }, code);
    for (const part of ["", "-wal", "-shm"]) await assert.rejects(stat(target + part), { code: "ENOENT" });
  };
  await assert.rejects(restore(good, target, "another passphrase"), { code: "wrongPassphrase" });
  // The last piece is cut off exactly, or partly, or with everything else.
  const headerEnd = 16 + 5 + content.readUInt32BE(17) + 32;
  await refused("damaged", () => truncate(bad, headerEnd + 2 * (1024 * 1024 + 16)));
  await refused("damaged", () => truncate(bad, content.length - 1));
  await refused("damaged", () => truncate(bad, headerEnd));
  await refused("damaged", () => truncate(bad, 40));
  for (const position of [30, headerEnd - 1, headerEnd, Math.floor(content.length / 2), content.length - 1]) {
    await refused("damaged", async () => {
      const changed = Buffer.from(content);
      changed[position] ^= 1;
      await writeFile(bad, changed);
    });
  }
  await refused("damaged", () => setStage(bad, STAGE.unfinished));
  await refused("notABackup", () => writeFile(bad, "something else"));
  await refused("notABackup", () => writeFile(bad, ""));
  await assert.rejects(createSecret("too short"), { code: "shortPassphrase" });
});

test("a failed or interrupted backup leaves the previous one and tells why", async () => {
  const { file, backups, directory } = await installation("failing");
  const own = join(directory, "own");
  await mkdir(own);
  backups.configure({ folder: own, make: true });
  await backups.make();
  const { last } = backups.status();
  await rm(own, { recursive: true });
  await assert.rejects(backups.make());
  assert.equal(backups.status().problem.code, "folder");
  assert.deepEqual(backups.status().last, last);
  await assert.rejects(stat(own), { code: "ENOENT" }, "the folder of a disk that is not there is not made");

  await mkdir(own);
  const interrupted = backups.make();
  interrupted.catch(() => {});
  await backups.stop();
  await assert.rejects(interrupted);
  assert.deepEqual(await readdir(own), []);

  // As after a crash: a partial file, and copies in the directory of the installation.
  const settings = JSON.parse(await readFile(join(directory, "backup.json"), "utf8"));
  const unfinished = join(own, "half.mycontexts-backup.partial");
  const elsewhere = join(root, "disconnected", "half.mycontexts-backup.partial");
  await writeFile(join(directory, "backup.json"), JSON.stringify({ ...settings, unfinished: [unfinished, elsewhere], problem: undefined, last: { ...last, made: "2020-01-01T00:00:00Z" } }));
  await writeFile(unfinished, "half");
  await writeFile(join(directory, "backup-copy"), "half");
  const again = new Backups({ file, directory, identity, pause: 20 });
  assert.deepEqual(await readdir(own), []);
  assert.deepEqual(JSON.parse(await readFile(join(directory, "backup.json"), "utf8")).unfinished, [elsewhere]);
  assert.equal(again.status().warning, "notSetUp", "without the passphrase nothing can be made");
  again.configure({ secret });
  while (again.status().last.made < "2021") await delay(20);
  assert.deepEqual(await readdir(own), [again.status().last.name], "an old backup is followed by a new one");
  await again.stop();
  file.close();
});

test("a final backup can go on once, and what it was made from never again", async () => {
  const { file, backups } = await installation("moving");
  const moved = join(root, "moved");
  await mkdir(moved);
  backups.configure({ folder: moved, make: true });
  await backups.make();
  file.setAccess("retiring", "2026-01-01T00:00:00Z");
  await backups.makeLast("final");
  assert.equal(file.access, "retired");
  assert.throws(() => file.setAccess("writable", null), /stays as it is/);
  file.close();
  assert.equal(InstallationFile.open(file.path).access, "retired");

  const final = join(moved, backups.status().last.name);
  const target = join(root, "continued");
  assert.equal((await restore(final, target)).access, "writable");
  const continued = InstallationFile.open(target);
  assert.equal(continued.access, "writable");
  continued.close();
  await setStage(final, STAGE.used);
  assert.equal((await restore(final, target)).access, "readonly");
});

test("the latest backups and one for each day are kept", () => {
  const now = Date.parse("2026-06-30T20:00:00");
  const backups = [];
  for (let hours = 0; hours < 24 * 30; hours += 4) backups.push({ made: new Date(now - hours * 3_600_000).toISOString() });
  const old = new Set(superseded(backups, now));
  const kept = backups.filter(backup => !old.has(backup));
  assert.deepEqual(kept.slice(0, 6), backups.slice(0, 6));
  assert.equal(new Set(kept.map(({ made }) => new Date(made).toDateString())).size, 14);
  assert.ok(kept.length <= 6 + 14);
});
