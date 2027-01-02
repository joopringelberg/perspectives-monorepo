// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { chmod, copyFile, mkdtemp, open, readFile, rm, stat, symlink, writeFile } from "node:fs/promises";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import test from "node:test";
import { fileURLToPath, URL } from "node:url";
import PouchDB from "pouchdb-core";
import { InstallationFile } from "../host/installation-file.mjs";
import { createKeyValues } from "../host/key-values.mjs";
import { createDatabaseFactory } from "../host/pouch-storage.mjs";

const core = createRequire(fileURLToPath(new URL("../../perspectives-core/package.json", import.meta.url)));
PouchDB.plugin(core("pouchdb-adapter-memory"));

async function directory(t) {
  const path = await mkdtemp(join(tmpdir(), "mycontexts-storage-"));
  t.after(() => rm(path, { recursive: true, force: true }));
  return path;
}

let memoryCount = 0;
const backends = {
  memory: async () => {
    const prefix = `contract-${++memoryCount}-`;
    return { open: name => new PouchDB(prefix + name, { adapter: "memory" }) };
  },
  sqlite: async t => {
    const path = join(await directory(t), "installation.mycontexts");
    let file = InstallationFile.create(path);
    let factory = createDatabaseFactory(file);
    t.after(() => file.close());
    return {
      open: name => factory(name),
      // Closes the file and opens it again, as a restarted process would.
      reopen() {
        file.close();
        file = InstallationFile.open(path);
        factory = createDatabaseFactory(file);
      },
    };
  },
};

const contract = {
  "revisions: updates need the current revision and older ones stay readable": async ({ open }) => {
    const db = open("db");
    const first = await db.put({ _id: "doc", value: 1 });
    await assert.rejects(db.put({ _id: "doc", value: 2 }), { status: 409 });
    const second = await db.put({ _id: "doc", _rev: first.rev, value: 2 });
    assert.equal((await db.get("doc")).value, 2);
    assert.equal((await db.get("doc", { rev: first.rev })).value, 1);
    assert.deepEqual((await db.get("doc", { revs_info: true }))._revs_info.map(({ rev }) => rev), [second.rev, first.rev]);
    await db.compact();
    await assert.rejects(db.get("doc", { rev: first.rev }), { status: 404 });
    assert.equal((await db.get("doc")).value, 2);
  },
  "conflicts: branches are kept and force-put adds one": async ({ open }) => {
    const db = open("db");
    await db.bulkDocs([
      { _id: "doc", _rev: "1-a", value: "a" }, { _id: "doc", _rev: "1-b", value: "b" },
    ], { new_edits: false });
    const doc = await db.get("doc", { conflicts: true });
    assert.equal(doc.value, "b");
    assert.deepEqual(doc._conflicts, ["1-a"]);
    await db.put({ _id: "doc", _rev: "1-a", value: "c" }, { force: true });
    assert.equal((await db.get("doc")).value, "c");
  },
  "deletions: a deleted document differs from one that never existed": async ({ open }) => {
    const db = open("db");
    const { rev } = await db.put({ _id: "doc", value: 1 });
    await db.remove("doc", rev);
    await assert.rejects(db.get("doc"), { status: 404, reason: "deleted" });
    await assert.rejects(db.get("other"), { status: 404, reason: "missing" });
    assert.equal((await db.info()).doc_count, 0);
    await db.put({ _id: "doc", value: 2 });
    assert.equal((await db.get("doc")).value, 2);
  },
  "attachments: bytes, type and revision are kept, including empty and large ones": async ({ open }) => {
    const db = open("db");
    const large = Buffer.alloc(33_554_449, Buffer.from(Array.from({ length: 251 }, (_, index) => index)));
    let rev;
    for (const [name, data] of [["empty", Buffer.alloc(0)], ["small", Buffer.from([0, 255, 195, 191])], ["large", large]]) {
      ({ rev } = await db.putAttachment("doc", name, rev, data, "application/x-test"));
    }
    const { _attachments } = await db.get("doc");
    for (const [name, data] of [["empty", Buffer.alloc(0)], ["small", Buffer.from([0, 255, 195, 191])], ["large", large]]) {
      assert.ok(data.equals(await db.getAttachment("doc", name)), name);
      assert.equal(_attachments[name].content_type, "application/x-test");
      assert.equal(_attachments[name].length, data.length);
    }
    await db.removeAttachment("doc", "small", rev);
    await assert.rejects(db.getAttachment("doc", "small"), { status: 404 });
  },
  "ranges: allDocs honours bounds, order, limits and more than one page": async ({ open }) => {
    const db = open("db");
    const ids = Array.from({ length: 250 }, (_, index) => `n${String(index).padStart(3, "0")}`);
    await db.bulkDocs([...ids, "é", "zz\uffff"].map(_id => ({ _id })));
    const keys = async options => (await db.allDocs(options)).rows.map(({ id }) => id);
    assert.deepEqual(await keys({ startkey: "n", endkey: "n\uffff", include_docs: true }), ids);
    assert.deepEqual(await keys({ startkey: "n010", endkey: "n012" }), ["n010", "n011", "n012"]);
    assert.deepEqual(await keys({ startkey: "n010", endkey: "n012", inclusive_end: false }), ["n010", "n011"]);
    assert.deepEqual(await keys({ startkey: "n012", endkey: "n010", descending: true }), ["n012", "n011", "n010"]);
    assert.deepEqual(await keys({ startkey: "n100", limit: 2, skip: 1 }), ["n101", "n102"]);
    assert.deepEqual((await keys({})).length, 252);
    assert.deepEqual((await db.allDocs({ keys: ["é", "none"] })).rows.map(row => row.error ?? row.id), ["é", "not_found"]);
  },
  "views: an index follows changes and deletions": async ({ open }) => {
    const db = open("db");
    await db.put({ _id: "_design/v", views: { byKind: { map: "function (doc) { emit(doc.kind, doc._id); }" } } });
    const docs = await db.bulkDocs([{ _id: "1", kind: "a" }, { _id: "2", kind: "b" }, { _id: "3", kind: "a" }]);
    const ids = async key => (await db.query("v/byKind", { key })).rows.map(({ id }) => id);
    assert.deepEqual(await ids("a"), ["1", "3"]);
    await db.remove("1", docs[0].rev);
    await db.put({ _id: "2", _rev: docs[1].rev, kind: "a" });
    assert.deepEqual(await ids("a"), ["2", "3"]);
    assert.deepEqual(await ids("b"), []);
    await db.viewCleanup();
    assert.deepEqual(await ids("a"), ["2", "3"]);
  },
  "replication: revisions, conflicts, deletions and attachments arrive": async ({ open }) => {
    const [source, target] = [open("source"), open("target")];
    await source.putAttachment("doc", "file", Buffer.from("bytes"), "text/plain");
    await source.bulkDocs([{ _id: "c", _rev: "1-a" }, { _id: "c", _rev: "1-b" }], { new_edits: false });
    const { rev } = await source.put({ _id: "gone" });
    await source.remove("gone", rev);
    await target.replicate.from(source);
    assert.equal((await target.get("doc"))._rev, (await source.get("doc"))._rev);
    assert.equal((await target.getAttachment("doc", "file")).toString(), "bytes");
    assert.deepEqual((await target.get("c", { conflicts: true }))._conflicts, ["1-a"]);
    await assert.rejects(target.get("gone"), { reason: "deleted" });
  },
  "destroy: only the destroyed database becomes empty": async ({ open }) => {
    const [one, other] = [open("one"), open("one-more")];
    await one.put({ _id: "doc" });
    await other.put({ _id: "doc" });
    await one.destroy();
    assert.equal((await open("one").info()).doc_count, 0);
    assert.equal((await other.info()).doc_count, 1);
  },
};

for (const [backend, start] of Object.entries(backends)) {
  for (const [name, check] of Object.entries(contract)) {
    test(`${backend}: ${name}`, async t => check(await start(t)));
  }
}

test("sqlite: everything is still there after reopening the file", async t => {
  const store = await backends.sqlite(t);
  let db = store.open("db");
  const { rev } = await db.putAttachment("doc", "file", Buffer.from("bytes"), "text/plain");
  const gone = await db.put({ _id: "gone" });
  await db.remove("gone", gone.rev);
  await db.put({ _id: "_design/v", views: { ids: { map: "function (doc) { emit(doc._id); }" } } });
  await db.query("v/ids");
  const { update_seq } = await db.info();
  store.reopen();
  db = store.open("db");
  assert.equal((await db.get("doc"))._rev, rev);
  assert.equal((await db.getAttachment("doc", "file")).toString(), "bytes");
  await assert.rejects(db.get("gone"), { reason: "deleted" });
  assert.equal((await db.query("v/ids")).rows.length, 1);
  assert.equal((await db.info()).update_seq, update_seq);
});

async function completeInstallation(t) {
  const path = join(await directory(t), "installation.mycontexts");
  const file = InstallationFile.create(path);
  const factory = createDatabaseFactory(file);
  for (const name of ["user_entities", "user_models"]) {
    await factory(name).bulkDocs(Array.from({ length: 200 }, (_, index) => ({ _id: `doc${index}`, text: "x".repeat(500) })));
  }
  file.markComplete();
  file.close();
  return path;
}

test("a missing, foreign or damaged installation is refused and left as it was", async t => {
  const path = await completeInstallation(t);
  InstallationFile.open(path).close();
  assert.throws(() => InstallationFile.create(path), { code: "EEXIST" });

  const missing = `${path}-missing`;
  assert.throws(() => InstallationFile.open(missing), /missing/);
  await assert.rejects(stat(missing), { code: "ENOENT" });

  const refused = async (name, change, message) => {
    const copy = `${path}-${name}`;
    await copyFile(path, copy);
    await chmod(copy, 0o600);
    await change(copy);
    const before = await readFile(copy);
    assert.throws(() => InstallationFile.open(copy), message, name);
    assert.ok(before.equals(await readFile(copy)), `${name} was changed`);
  };
  await refused("empty", copy => writeFile(copy, ""), /damaged or not recognised/);
  await refused("text", copy => writeFile(copy, "not a database".repeat(1000)), /damaged or not recognised/);
  await refused("other", copy => rm(copy).then(() => {
    const db = new DatabaseSync(copy);
    db.exec("CREATE TABLE other (id)");
    db.close();
    return chmod(copy, 0o600);
  }), /not a MyContexts installation/);
  await refused("truncated", async copy => {
    const handle = await open(copy, "r+");
    await handle.truncate(Math.floor((await handle.stat()).size / 2));
    await handle.close();
  }, /damaged/);
  await refused("overwritten", async copy => {
    const handle = await open(copy, "r+");
    const { size } = await handle.stat();
    await handle.write(Buffer.alloc(16384, 0xa5), 0, 16384, Math.floor(size / 2 / 4096) * 4096);
    await handle.close();
  }, /damaged/);
  await refused("one-database-gone", copy => {
    const db = new DatabaseSync(copy);
    db.exec("DELETE FROM entries WHERE db = (SELECT id FROM databases WHERE name = 'user_models')");
    db.close();
  }, /missing data in user_models/);
  await refused("newer", copy => {
    const db = new DatabaseSync(copy);
    db.exec("PRAGMA user_version = 99");
    db.close();
  }, /newerVersion/);
  globalThis.__PDRVersion__ = "3.3.9";
  t.after(() => { delete globalThis.__PDRVersion__; });
  const usedBy = version => copy => {
    const db = new DatabaseSync(copy);
    db.prepare("INSERT OR REPLACE INTO keyval VALUES ('CurrentPDRVersion', ?)").run(JSON.stringify(version));
    db.close();
  };
  await refused("newer-data", usedBy("3.3.10"), /newerVersion/);
  for (const version of ["3.3.9", "3.2.20"]) {
    usedBy(version)(path);
    InstallationFile.open(path).close();
  }
  await refused("shared", copy => chmod(copy, 0o644), /accessible to other users/);

  await symlink(path, `${path}-link`);
  assert.throws(() => InstallationFile.open(`${path}-link`), /Not an installation file/);
});

test("an installation cannot be opened twice at the same time", async t => {
  const path = await completeInstallation(t);
  const file = InstallationFile.open(path);
  assert.throws(() => InstallationFile.open(path), /in use by another copy/);
  file.close();
  InstallationFile.open(path).close();
});

test("a backup never changes until its user goes on with it, also if it has the previous form", async t => {
  const path = await completeInstallation(t);
  const file = InstallationFile.open(path);
  file.setRestoredAccess("readonly", "2026-12-29T12:00:00.000Z");
  file.close();
  const db = new DatabaseSync(path);
  db.exec(`
    BEGIN;
    ALTER TABLE installation RENAME TO present;
    CREATE TABLE installation (id INTEGER PRIMARY KEY CHECK (id = 1), state TEXT NOT NULL, clean INTEGER NOT NULL DEFAULT 1,
      access TEXT NOT NULL DEFAULT 'writable' CHECK (access IN ('writable', 'readonly', 'retiring', 'retired')), accessSince TEXT);
    INSERT INTO installation SELECT id, state, clean, access, accessSince FROM present;
    DROP TABLE present;
    PRAGMA user_version = 3;
    COMMIT; PRAGMA wal_checkpoint(TRUNCATE);`);
  db.close();
  const before = await readFile(path);
  const consulted = InstallationFile.open(path);
  consulted.setValue("written", "true");
  consulted.commit();
  assert.throws(() => consulted.setAccess("writable", null), /stays as it is/);
  consulted.close();
  assert.ok(before.equals(await readFile(path)));

  const recovering = InstallationFile.open(path);
  recovering.setValue("written", "true");
  recovering.startRecovery("2026-12-30T12:00:00.000Z", { request: 1 });
  recovering.close();
  const next = InstallationFile.open(path);
  assert.deepEqual([next.access, next.getValue("written"), next.getValue("request")], ["recovering", undefined, 1]);
  next.setAccess("superseded", "2026-12-31T12:00:00.000Z");
  next.close();
  const superseded = InstallationFile.open(path);
  superseded.setValue("written", "true");
  superseded.close();
  const last = InstallationFile.open(path);
  assert.deepEqual([last.access, last.getValue("written")], ["superseded", undefined]);
  last.close();
});

test("a storage failure is reported, not mistaken for missing data", async t => {
  const path = join(await directory(t), "installation.mycontexts");
  const file = InstallationFile.create(path);
  const db = createDatabaseFactory(file)("db");
  await db.put({ _id: "doc" });
  assert.throws(() => file.transaction(() => { throw new Error("disk I/O error"); }), /disk I\/O error/);
  for (const operation of [
    () => db.get("doc"), () => db.get("other"), () => db.allDocs({ include_docs: true }), () => db.put({ _id: "new" }), () => db.info(),
  ]) {
    await assert.rejects(operation(), /Installation storage failed/);
  }
  file.close();
});

test("key-value data persists, and identity keys stay out of the file", async t => {
  const path = join(await directory(t), "installation.mycontexts");
  const pair = await globalThis.crypto.subtle.generateKey({ name: "ECDSA", namedCurve: "P-384" }, true, ["sign", "verify"]);
  const identity = { account: "user", keys: { signingPrivateKey: pair.privateKey } };
  let file = InstallationFile.create(path);
  let values = createKeyValues(file, identity);
  for (const value of ["text", 3, false, null, { nested: ["list"] }]) {
    await values.set("value", value);
    assert.deepEqual(await values.get("value"), value);
  }
  await values.set("removed", 1);
  await values.del("removed");
  assert.equal(await values.get("user_privateKey"), pair.privateKey);
  assert.equal(await values.get("user_publicKey"), undefined);
  await assert.rejects(values.get("someone_privateKey"), /another account/);
  await assert.rejects(values.set("user_privateKey", pair.privateKey), /not stored/);
  await assert.rejects(values.set("other", pair.privateKey), /not stored/);
  const jwk = await globalThis.crypto.subtle.exportKey("jwk", pair.privateKey);
  await assert.rejects(values.set("keyPair", { privateKey: jwk }), /not stored/);
  file.close();
  file = InstallationFile.open(path);
  values = createKeyValues(file, identity);
  assert.deepEqual(await values.get("value"), { nested: ["list"] });
  assert.equal(await values.get("removed"), undefined);
  file.close();
});
