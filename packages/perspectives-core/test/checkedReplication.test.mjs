// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import test from "node:test";
import PouchDB from "pouchdb-core";
import { replicateWithoutCheckpoint } from "../src/core/persistence/checkedReplication.js";
import {
  configureNodeLocalDatabaseFactory,
  createDatabaseImpl,
  replicateDatabaseCheckedImpl,
} from "../src/core/persistence/persistenceAPI.node.js";

test("denied documents are retried even after an older replication checkpoint", async t => {
  const source = new PouchDB(`source-${randomUUID()}`, { adapter: "memory" });
  const target = new PouchDB(`target-${randomUUID()}`, { adapter: "memory" });
  t.after(async () => {
    await source.destroy();
    await target.destroy();
  });
  await source.put({ _id: "synthetic", value: "kept" });
  const bulkDocs = target.bulkDocs.bind(target);
  let deny = true;
  target.bulkDocs = (...args) => {
    if (deny && args[0].new_edits === false) {
      deny = false;
      return Promise.resolve(args[0].docs.map(doc => ({
        id: doc._id, error: true, name: "forbidden", reason: "injected denial",
      })));
    }
    return bulkDocs(...args);
  };

  const previous = await target.replicate.from(source);
  assert.equal(previous.status, "complete");
  assert.equal(previous.doc_write_failures, 1);
  deny = true;
  await assert.rejects(replicateWithoutCheckpoint(source, target), /did not copy every document/);
  await assert.rejects(target.get("synthetic"), { status: 404 });
  await replicateWithoutCheckpoint(source, target);
  assert.equal((await target.get("synthetic")).value, "kept");
});

test("incomplete or malformed replication results fail explicitly", async () => {
  for (const result of [
    { ok: true, status: "cancelled", doc_write_failures: 0, errors: [] },
    { ok: true, status: "complete", doc_write_failures: 1, errors: [] },
    { ok: true, status: "complete", doc_write_failures: 0, errors: [{ name: "forbidden" }] },
    { ok: true, status: "complete" },
  ]) {
    const target = { replicate: { from: async () => result } };
    await assert.rejects(replicateWithoutCheckpoint({}, target), /did not copy every document/);
  }
});

test("cancellation waits for the underlying replication to settle", async () => {
  let finish;
  let requested = false;
  let settled = false;
  const replication = new Promise(resolve => { finish = resolve; });
  replication.cancel = () => { requested = true; };
  const target = { replicate: { from: () => replication } };
  const operation = replicateWithoutCheckpoint({}, target);
  const failed = assert.rejects(operation, /did not copy every document/);
  const cancelled = operation.cancel().then(() => { settled = true; });
  await Promise.resolve();
  assert.equal(requested, true);
  assert.equal(settled, false);
  finish({ ok: true, status: "cancelled", doc_write_failures: 0, errors: [] });
  await cancelled;
  await failed;
});

test("the Node PDR adapter propagates a denied document and retries it", async t => {
  const sourceName = `ffi-source-${randomUUID()}`;
  const targetName = `ffi-target-${randomUUID()}`;
  let deny = true;
  configureNodeLocalDatabaseFactory(name => {
    const db = new PouchDB(name, { adapter: "memory" });
    if (name === targetName) {
      const bulkDocs = db.bulkDocs.bind(db);
      db.bulkDocs = (...args) => {
        if (deny && args[0].new_edits === false) {
          deny = false;
          return Promise.resolve(args[0].docs.map(doc => ({
            id: doc._id, error: true, name: "forbidden", reason: "injected denial",
          })));
        }
        return bulkDocs(...args);
      };
    }
    return db;
  });
  const source = createDatabaseImpl(sourceName, null, null);
  const target = createDatabaseImpl(targetName, null, null);
  t.after(async () => {
    await source.destroy();
    await target.destroy();
  });
  await source.put({ _id: "synthetic", value: "kept" });
  const copy = () => new Promise((resolve, reject) =>
    replicateDatabaseCheckedImpl(sourceName, targetName)(reject, resolve));
  await assert.rejects(copy(), /did not copy every document/);
  await copy();
  assert.equal((await target.get("synthetic")).value, "kept");
});
