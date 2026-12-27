import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import leveldown from "leveldown";
import { diagnosticDatabaseFactory } from "./sidecar/storage.mjs";
import { withSynchronousWrites } from "./sidecar/synchronous-leveldown.mjs";

test("all supported LevelDB write forms require synchronous writes", async () => {
  const calls = [];
  const batch = { _write(options, callback) { calls.push(["chained", options]); callback(); } };
  const database = {
    _get(_key, _options, callback) { callback(null, "value"); },
    _put(_key, _value, options, callback) { calls.push(["put", options]); callback(); },
    _del(_key, options, callback) { calls.push(["del", options]); callback(); },
    _batch(_operations, options, callback) { calls.push(["batch", options]); callback(); },
    _chainedBatch() { return batch; },
    _clear() { throw new Error("unsafe clear must not be called"); },
  };
  withSynchronousWrites(database);
  const done = () => {};
  database._put("key", "value", { sync: false }, done);
  database._del("key", {}, done);
  database._batch([], { sync: false }, done);
  database._chainedBatch()._write({ sync: false }, done);
  assert.deepEqual(calls.map(([name, options]) => [name, options.sync]), [
    ["put", true], ["del", true], ["batch", true], ["chained", true],
  ]);
  await assert.rejects(new Promise((resolve, reject) => {
    database._clear({}, error => error ? reject(error) : resolve());
  }), /does not support synchronous writes/);
  assert.throws(() => withSynchronousWrites({}), /unsupported LevelDB implementation/i);
});

test("PouchDB requests synced batches and reports a failed write", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-sync-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const original = leveldown.prototype._batch;
  const optionsSeen = [];
  let fail = false;
  leveldown.prototype._batch = function (operations, options, callback) {
    optionsSeen.push(options.sync);
    if (fail) return queueMicrotask(() => callback(new Error("synthetic sync failure")));
    return original.call(this, operations, options, callback);
  };
  t.after(() => { leveldown.prototype._batch = original; });

  let db = diagnosticDatabaseFactory(profile)("synthetic");
  t.after(() => db.close());
  await db.info();
  const revision = await db.put({ _id: "document", value: "before" });
  await db.putAttachment("document", "file", revision.rev, Buffer.from("data"), "text/plain");
  assert.ok(optionsSeen.length >= 2);
  assert.ok(optionsSeen.every(value => value === true));
  fail = true;
  await assert.rejects(db.put({ _id: "failed", value: "not stored" }), /synthetic sync failure/);
  fail = false;
  await assert.rejects(db.put({ _id: "retry", value: "not stored" }), /synthetic sync failure/);
  await assert.rejects(db.get("failed"), /synthetic sync failure/);
  await db.close();
  db = diagnosticDatabaseFactory(profile, { existingOnly: true })("synthetic");
  await assert.rejects(db.get("failed"), { status: 404 });
});

test("PouchDB initialization does not hide a LevelDB metadata I/O failure", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-init-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const originalGet = leveldown.prototype._get;
  const originalBatch = leveldown.prototype._batch;
  t.after(() => {
    leveldown.prototype._get = originalGet;
    leveldown.prototype._batch = originalBatch;
  });
  for (const method of ["_get", "_batch"]) {
    leveldown.prototype[method] = function (...args) {
      queueMicrotask(() => args[args.length - 1](new Error(`synthetic ${method} failure`)));
    };
    const db = diagnosticDatabaseFactory(profile)(`synthetic-${method}`);
    await assert.rejects(db.info(), new RegExp(`synthetic ${method} failure`));
    leveldown.prototype[method] = method === "_get" ? originalGet : originalBatch;
    const reopened = diagnosticDatabaseFactory(profile)(`synthetic-${method}`);
    await reopened.info();
    await reopened.close();
  }
});

test("concurrent opens cannot bypass an initialization failure", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-concurrent-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const original = leveldown.prototype._get;
  t.after(() => { leveldown.prototype._get = original; });
  let first = true;
  leveldown.prototype._get = function (...args) {
    if (first) {
      first = false;
      return setTimeout(() => args[args.length - 1](new Error("synthetic read failure")), 20);
    }
    return original.apply(this, args);
  };
  const factory = diagnosticDatabaseFactory(profile);
  const results = await Promise.allSettled([factory("synthetic").info(), factory("synthetic").info()]);
  assert.ok(results.every(result =>
    result.status === "rejected" && /synthetic read failure/.test(result.reason.message)));
  leveldown.prototype._get = original;
  const reopened = factory("synthetic");
  await reopened.info();
  await reopened.close();
});

test("a database read I/O failure prevents further writes until reopen", async t => {
  const profile = await mkdtemp(join(tmpdir(), "mycontexts-storage-read-error-"));
  t.after(() => rm(profile, { recursive: true, force: true }));
  const original = leveldown.prototype._get;
  t.after(() => { leveldown.prototype._get = original; });
  let fail = false;
  leveldown.prototype._get = function (...args) {
    if (fail) return queueMicrotask(() => args[args.length - 1](new Error("synthetic read failure")));
    return original.apply(this, args);
  };
  const factory = diagnosticDatabaseFactory(profile);
  let db = factory("synthetic");
  await db.put({ _id: "document", value: "preserved" });
  await db.put({ _id: "_local/checkpoint", value: "preserved" });
  for (const id of ["document", "_local/checkpoint"]) {
    fail = true;
    await assert.rejects(db.get(id), /synthetic read failure/);
    fail = false;
    await assert.rejects(db.put({ _id: "other", value: "not stored" }), /synthetic read failure/);
    await db.close();
    db = factory("synthetic");
    assert.equal((await db.get(id)).value, "preserved");
    await assert.rejects(db.get("other"), { status: 404 });
  }
  await db.close();
});
