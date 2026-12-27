import assert from "node:assert/strict";
import { mkdtemp, realpath, rm, symlink, chmod } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { diagnosticDatabaseFactory } from "./sidecar/storage.mjs";

test("existing databases preserve revisions, tombstones, attachments and queries", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-contract-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  let db = diagnosticDatabaseFactory(profile)("synthetic");
  await db.put({ _id: "_design/test", views: { byValue: { map: "function(doc) { if (doc.value) emit(doc.value); }" } } });
  const first = await db.put({ _id: "document", value: "before" });
  const second = await db.put({ _id: "document", _rev: first.rev, value: "after" });
  await assert.rejects(db.put({ _id: "document", _rev: first.rev, value: "stale" }), { status: 409 });
  const attachment = await db.putAttachment("document", "file", second.rev, Buffer.from("synthetic bytes"), "text/plain");
  const removed = await db.put({ _id: "removed", value: "deleted" });
  const tombstone = await db.remove("removed", removed.rev);
  await db.close();

  db = diagnosticDatabaseFactory(profile, { existingOnly: true })("synthetic");
  t.after(() => db.close());
  const document = await db.get("document");
  assert.equal(document._rev, attachment.rev);
  assert.equal(document.value, "after");
  assert.equal((await db.getAttachment("document", "file")).toString(), "synthetic bytes");
  await assert.rejects(db.get("removed"), { status: 404 });
  assert.equal((await db.get("removed", { rev: tombstone.rev }))._deleted, true);
  assert.deepEqual((await db.query("test/byValue")).rows.map(row => row.key), ["after"]);
});

test("database paths reject unsafe roots, aliases and symlinks", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-paths-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const factory = diagnosticDatabaseFactory(profile);
  assert.throws(() => factory("\ud800"), /invalid local database name/i);
  assert.throws(() => factory("x".repeat(160)), /invalid local database name/i);
  assert.throws(() => diagnosticDatabaseFactory("relative"), /absolute/);
  const target = join(profile, "target");
  await symlink(target, join(profile, `db-${Buffer.from("synthetic").toString("base64url")}`));
  assert.throws(() => factory("synthetic"), /not a directory/);
  await chmod(profile, 0o755);
  assert.throws(() => diagnosticDatabaseFactory(profile), /private/);
  await chmod(profile, 0o700);
});

test("dependent view paths stay tied to their source database", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-view-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const name = "x".repeat(159);
  const db = diagnosticDatabaseFactory(profile)(name);
  t.after(() => db.close());
  await db.put({ _id: "_design/test", views: { all: { map: "function(doc) { emit(doc._id); }" } } });
  await db.put({ _id: "document" });
  assert.equal((await db.query("test/all")).rows[0].id, "document");

  const source = join(await realpath(profile), `db-${Buffer.from(name).toString("base64url")}`);
  const viewPath = `${source}-mrview-${"a".repeat(32)}`;
  await symlink(join(profile, "target"), viewPath);
  const symlinked = await db.registerDependentDatabase(viewPath);
  await assert.rejects(symlinked.db.info(), /not a directory/i);
  const invalid = await db.registerDependentDatabase(join(profile, "not-a-view"));
  await assert.rejects(invalid.db.info(), /invalid dependent view/i);
});

test("explicit database destruction removes the synthetic store", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-destroy-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const db = diagnosticDatabaseFactory(profile)("synthetic");
  await db.put({ _id: "document" });
  await db.destroy();
  assert.throws(() => diagnosticDatabaseFactory(profile, { existingOnly: true })("synthetic"), /ENOENT/);
});
