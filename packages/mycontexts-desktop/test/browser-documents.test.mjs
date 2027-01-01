// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// The file that moves an installation from the browser, made by MyContexts itself and opened by the
// desktop application. Here the databases are not in a browser; m8.test.mjs does that.

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, before, test } from "node:test";
import { makeMoveFile } from "../../mycontexts/src/moveFile.ts";
import { setStage, STAGE } from "../host/backup-file.mjs";
import { startTask } from "../host/backups.mjs";
import { InstallationFile } from "../host/installation-file.mjs";
import { createDatabaseFactory } from "../host/pouch-storage.mjs";

const PASSPHRASE = "a passphrase für tests";
const keys = { signingPrivateKey: { d: "secret-key-material" } };
const values = { perspectivesUserId: "someone", installationComplete: true, deviceName: "web", currentLanguage: "nl", seen: [1, { a: null }] };
const large = randomBytes(3_500_000);
let root, source, databases;

before(async () => {
  root = await mkdtemp(join(tmpdir(), "mycontexts-documents-"));
  source = InstallationFile.create(join(root, "source"));
  const open = createDatabaseFactory(source);
  databases = ["a_entities", "a_models", "a_post"].map(name => ({ name, database: open(name) }));
  const [{ database: entities }, { database: models }] = databases;
  // More than are read and written together.
  await entities.bulkDocs(Array.from({ length: 230 }, (_, number) => ({ _id: `role ${number}`, number, text: "é".repeat(number) })));
  for (let change = 0; change < 3; change++) await entities.put({ ...await entities.get("role 7"), change });
  await entities.remove(await entities.get("role 8"));
  const conflict = (id, text) => ({ _id: "both", _rev: `2-${id}`, text, _revisions: { start: 2, ids: [id, "0".repeat(32)] } });
  await entities.bulkDocs([conflict("a".repeat(32), "one"), conflict("b".repeat(32), "other")], { new_edits: false });
  const attachment = data => ({ content_type: "application/pdf", data });
  await entities.put({ _id: "files", _attachments: { "large one.pdf": attachment(large), "empty.pdf": attachment(Buffer.alloc(0)) } });
  await models.put({ _id: "_design/defaultViews", views: { all: { map: "function (doc) { emit(doc._id); }" } } });
  // The third one stays empty.
});
after(async () => {
  source?.close();
  await rm(root, { recursive: true, force: true });
});

const make = changes => makeMoveFile({ account: "someone", keys, device: "web", made: "2026-12-31T12:00:00.000Z", databases, values, ...changes }, PASSPHRASE);
async function save(blob, name = "moved.mycontexts-backup") {
  const path = join(root, name);
  await writeFile(path, Buffer.from(await blob.arrayBuffer()));
  return path;
}
const restore = (path, passphrase = PASSPHRASE) => startTask("restore", { source: path, target: join(root, "restored"), passphrase }).result;

const contents = async database => {
  const { results } = await database.changes({ style: "all_docs" });
  const revisions = results.flatMap(({ id, changes }) => changes.map(({ rev }) => ({ id, rev })));
  // PouchDB never answers a request for no documents.
  if (revisions.length === 0) return [];
  const found = await database.bulkGet({ docs: revisions, revs: true, attachments: true });
  return found.results.flatMap(({ docs }) => docs.map(({ ok }) => ok)).sort((a, b) => `${a._id} ${a._rev}`.localeCompare(`${b._id} ${b._rev}`));
};

test("everything in the browser arrives, and the file can go on once", async () => {
  const path = await save(await make());
  const { access, kind, account, device, keys: restoredKeys } = await restore(path);
  assert.deepEqual({ access, kind, account, device, keys: restoredKeys }, { access: "writable", kind: "final", account: "someone", device: "web", keys });

  const file = InstallationFile.open(join(root, "restored"));
  try {
    assert.equal(file.state, "complete");
    assert.deepEqual(file.databaseNames(), databases.map(({ name }) => name));
    for (const [key, value] of Object.entries(values)) assert.deepEqual(file.getValue(key), value);
    const open = createDatabaseFactory(file);
    for (const { name, database } of databases) assert.deepEqual(await contents(open(name)), await contents(database), name);
    const entities = open("a_entities");
    assert.ok(large.equals(await entities.getAttachment("files", "large one.pdf")));
    assert.equal((await entities.get("both", { conflicts: true }))._conflicts.length, 1);
    await assert.rejects(entities.get("role 8"), { reason: "deleted" });
  } finally {
    file.close();
  }
  await setStage(path, STAGE.used);
  assert.equal((await restore(path)).access, "readonly");
});

test("a file that is damaged, incomplete or locked otherwise is refused and leaves nothing", async () => {
  const good = await readFile(await save(await make()));
  const changed = Buffer.from(good);
  changed[good.length - 2_000_000] ^= 1;
  for (const content of [good.subarray(0, good.length - 100), good.subarray(0, good.length - 1_500_000), changed]) {
    await assert.rejects(restore(await save({ arrayBuffer: async () => content }, "bad")), { code: "damaged" });
  }
  await assert.rejects(restore(join(root, "moved.mycontexts-backup"), "another passphrase"), { code: "wrongPassphrase" });
  assert.equal(existsSync(join(root, "restored")), false);
});

test("nothing is made of a source that cannot be read completely, and keys are not taken for settings", async () => {
  const [entities, ...others] = databases;
  const failing = { changes: options => entities.database.changes(options), bulkGet: async options => {
    const answer = await entities.database.bulkGet(options);
    answer.results[3].docs[0] = { error: { name: "not_found" } };
    return answer;
  } };
  await assert.rejects(make({ databases: [{ name: "a_entities", database: failing }, ...others] }), /Could not read all documents/);
  const path = await save(await make({ values: { ...values, keyPair: { privateKey: { kty: "EC", d: "secret" } } } }));
  await assert.rejects(restore(path), /keys are not stored/);
  assert.equal(existsSync(join(root, "restored")), false);
});
