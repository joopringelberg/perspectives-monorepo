// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { test } from "node:test";
import {
  databaseInfoImpl,
  ensureDatabaseInfoImpl,
  readDatabaseInfo,
  withDatabaseInfoCache
} from "../src/core/persistence/databaseInfo.js";

const runInfo = (operation, database) => new Promise((resolve, reject) => {
  operation(database)(reject, resolve);
});

test("returns local database info without HTTP", async () => {
  const info = { db_name: "local", doc_count: 3 };
  assert.equal(await readDatabaseInfo({ adapter: "memory", info: async () => info }), info);
});

for (const adapter of ["http", "https"])
{
  test(`returns successful ${adapter} database info`, async () => {
    const database = {
      adapter,
      fetch: async path => {
        assert.equal(path, "");
        return new globalThis.Response(JSON.stringify({ db_name: "remote", doc_count: 4 }));
      }
    };
    assert.deepEqual(await readDatabaseInfo(database), { db_name: "remote", doc_count: 4 });
  });
}

for (const [status, error] of [[401, "unauthorized"], [403, "forbidden"], [404, "not_found"], [500, "internal_server_error"]])
{
  test(`preserves HTTP ${status} instead of returning an invalid DatabaseInfo`, async () => {
    await assert.rejects(readDatabaseInfo({
      adapter: "http",
      fetch: async () => new globalThis.Response(JSON.stringify({ error, reason: "CouchDB rejected the request" }), { status })
    }), rejection => {
      assert.equal(rejection.status, status);
      assert.equal(rejection.name, error);
      assert.equal(rejection.message, "CouchDB rejected the request");
      return true;
    });
  });
}

test("propagates network errors unchanged", async () => {
  const error = new TypeError("Network failure");
  await assert.rejects(readDatabaseInfo({
    adapter: "http",
    fetch: async () => { throw error; }
  }), rejection => rejection === error);
});

test("shares an in-flight existence check and keeps explicit info reads fresh", async () => {
  let checks = 0;
  const database = {
    adapter: "http",
    fetch: async () => {
      checks++;
      return new globalThis.Response(JSON.stringify({ db_name: "remote", doc_count: checks }));
    }
  };
  await Promise.all(Array.from({ length: 10 }, () => runInfo(ensureDatabaseInfoImpl, database)));
  await runInfo(ensureDatabaseInfoImpl, database);
  assert.equal(checks, 1);
  assert.equal((await runInfo(databaseInfoImpl, database)).doc_count, 2);
  assert.equal((await runInfo(databaseInfoImpl, database)).doc_count, 3);
});

for (const status of [401, 403, 404, 500])
{
  test(`does not cache a failed HTTP ${status} existence check`, async () => {
    let checks = 0;
    const database = {
      adapter: "http",
      fetch: async () => {
        checks++;
        return checks === 1
          ? new globalThis.Response(JSON.stringify({ error: "failure", reason: "Rejected" }), { status })
          : new globalThis.Response(JSON.stringify({ db_name: "remote", doc_count: 0 }));
      }
    };
    await assert.rejects(runInfo(ensureDatabaseInfoImpl, database), error => JSON.parse(error.message).status === status);
    await runInfo(ensureDatabaseInfoImpl, database);
    await runInfo(ensureDatabaseInfoImpl, database);
    assert.equal(checks, 2);
  });
}

test("a document 404 invalidates only its connector's existence check", async () => {
  let checks = 0;
  const create = () => withDatabaseInfoCache(
    fetch => ({ adapter: "http", fetch }),
    async path => {
      if (path === "")
      {
        checks++;
        return new globalThis.Response(JSON.stringify({ db_name: "remote", doc_count: 0 }));
      }
      return new globalThis.Response(JSON.stringify({ error: "not_found" }), { status: 404 });
    }
  );
  const first = create();
  const second = create();
  await runInfo(ensureDatabaseInfoImpl, first);
  await runInfo(ensureDatabaseInfoImpl, second);
  await first.fetch("missing-document");
  await runInfo(ensureDatabaseInfoImpl, second);
  assert.equal(checks, 2);
  await runInfo(ensureDatabaseInfoImpl, first);
  assert.equal(checks, 3);
});
