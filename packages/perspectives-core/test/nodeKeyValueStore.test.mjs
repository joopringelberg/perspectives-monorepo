import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import test from "node:test";

process.env.PERSPECTIVES_KEYVAL_STORE = "";

test("the Node test default remains memory-only and locks on first use", async () => {
  const keyval = await import("../src/core/idb-keyval.node.js?default");
  const value = { synthetic: true };
  await keyval.set("test", value);
  assert.equal(await keyval.get("test"), value);
  await keyval.del("test");
  assert.equal(await keyval.get("test"), undefined);
  assert.throws(() => keyval.configureNodeKeyValueStore({}), /already configured or in use/);
});

test("the existing file-backed test default still reopens values", async t => {
  const directory = await mkdtemp(join(tmpdir(), "pdr-node-keyval-"));
  t.after(() => rm(directory, { recursive: true, force: true }));
  process.env.PERSPECTIVES_KEYVAL_STORE = join(directory, "store.json");
  try {
    const first = await import("../src/core/idb-keyval.node.js?file-first");
    await first.set("test", "synthetic");
    const reopened = await import("../src/core/idb-keyval.node.js?file-second");
    assert.equal(await reopened.get("test"), "synthetic");
  } finally {
    process.env.PERSPECTIVES_KEYVAL_STORE = "";
  }
});

test("a host selects one complete provider and receives its errors", async () => {
  const keyval = await import("../src/core/idb-keyval.node.js?configured");
  assert.throws(() => keyval.configureNodeKeyValueStore({ get() {} }), /get, set, del and clear/);
  const entries = new Map();
  const failure = new Error("synthetic storage failure");
  const provider = {
    async get(key) { return entries.get(key); },
    async set(key, value) {
      if (key === "failure") throw failure;
      entries.set(key, value);
    },
    del(key) {
      if (key === "failure") throw failure;
      entries.delete(key);
    },
    async clear() { entries.clear(); },
  };
  keyval.configureNodeKeyValueStore(provider);
  assert.throws(() => keyval.configureNodeKeyValueStore(provider), /already configured or in use/);
  await keyval.set("test", "value");
  assert.equal(await keyval.get("test"), "value");
  await assert.rejects(keyval.set("failure", "value"), error => error === failure);
  await assert.rejects(keyval.del("failure"), error => error === failure);
  await keyval.del("test");
  assert.equal(await keyval.get("test"), undefined);
  await keyval.set("test", "value");
  await keyval.clear();
  assert.equal(await keyval.get("test"), undefined);
});
