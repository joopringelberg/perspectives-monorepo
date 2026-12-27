import assert from "node:assert/strict";
import test from "node:test";
import { inspectBlob, inspectIndexedDb, installFixtureFetch, runFixtureValidation } from "./probe/fixture-worker-check.mjs";
import * as keyval from "./fixture-keyval-stub.mjs";

const index = {
  models: [{ id: "model.json", revision: "1-test" }],
  manifests: [{ id: "manifest", revision: "2-test" }],
};

test("reports Blob read failures explicitly", async () => {
  assert.equal(await inspectBlob(globalThis), "read");
  assert.equal(await inspectBlob({ Blob: class { async text() { throw new Error("blocked"); } } }), "failed: blocked");
});

test("the separate diagnostic key-value stub allows only the language read", async () => {
  assert.equal(await keyval.get("currentLanguage"), undefined);
  await assert.rejects(keyval.get("other"), /Unexpected/);
  assert.throws(() => keyval.set(), /disabled/);
  assert.throws(() => keyval.del(), /disabled/);
  assert.throws(() => keyval.clear(), /disabled/);
});

test("reports a synchronous IndexedDB security failure rather than hiding it", async () => {
  const result = await inspectIndexedDb({
    location: { origin: "null" },
    isSecureContext: true,
    indexedDB: { open: () => { throw new Error("invalid security context"); } },
  }, "synthetic");
  assert.deepEqual(result, { origin: "null", secure: true, indexedDB: "failed: invalid security context" });
});

test("writes a synthetic marker once, finds it again and rejects a different marker", async () => {
  let marker;
  const scope = {
    location: { origin: "http://127.0.0.1:38753" },
    isSecureContext: true,
    indexedDB: {
      open() {
        const request = {};
        const db = {
          close() {},
          createObjectStore() {},
          transaction() {
            const transaction = {
              objectStore() {
                return {
                  get() {
                    const read = {};
                    globalThis.queueMicrotask(() => {
                      read.result = marker;
                      read.onsuccess();
                      if (!transaction.aborted) transaction.oncomplete();
                    });
                    return read;
                  },
                  put(value) { marker = value; },
                };
              },
              abort() { this.aborted = true; this.onabort(); },
            };
            return transaction;
          },
        };
        request.result = db;
        globalThis.queueMicrotask(() => { request.onsuccess(); });
        return request;
      },
    },
  };
  assert.equal((await inspectIndexedDb(scope, "synthetic")).indexedDB, "marker written");
  assert.equal((await inspectIndexedDb(scope, "synthetic")).indexedDB, "marker found");
  marker = "unexpected";
  assert.match((await inspectIndexedDb(scope, "synthetic")).indexedDB, /Unexpected IndexedDB marker/);
  assert.equal(marker, "unexpected");
});

test("installs the fail-closed router before validating fixture records", async () => {
  const requests = [];
  const scope = {
    async fetch(url, options) {
      requests.push({ url, options });
      return { ok: true, status: 200, json: async () => index };
    },
  };
  const { localFetch, trace } = installFixtureFetch(scope);
  const validate = models => manifests => async () => {
    await assert.rejects(scope.fetch("https://other.example/"), /denied/);
    await scope.fetch("https://perspectives.domains/models_perspectives_domains/model.json");
    return { models: models.length, manifests: manifests.length };
  };
  const result = await runFixtureValidation(localFetch, validate);
  assert.deepEqual(result, { models: 1, manifests: 1 });
  assert.deepEqual(trace, { requests: 2, last: { status: 200 } });
  assert.deepEqual(requests.map(request => request.url), [
    "http://127.0.0.1:38753/_fixture_index",
    "http://127.0.0.1:38753/models_perspectives_domains/model.json",
  ]);
  assert.ok(requests.every(request => request.options.redirect === "error" && request.options.credentials === "omit"));
});

test("refuses a failed or empty fixture index without loading the runtime", async () => {
  let called = false;
  const validate = () => { called = true; };
  await assert.rejects(runFixtureValidation(async () => ({ ok: false, status: 404 }), validate), /HTTP 404/);
  await assert.rejects(runFixtureValidation(async () => ({ ok: true, json: async () => ({ models: [], manifests: [] }) }), validate), /Invalid or empty/);
  assert.equal(called, false);
});
