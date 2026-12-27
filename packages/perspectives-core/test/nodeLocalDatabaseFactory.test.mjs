import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import test from "node:test";
import {
  configureNodeLocalDatabaseFactory,
  createDatabaseImpl,
} from "../src/core/persistence/persistenceAPI.node.js";

test("Node keeps its in-memory default and cannot change factory after opening a local database", async () => {
  assert.throws(() => configureNodeLocalDatabaseFactory(null), /factory/i);
  const name = `factory-test-${randomUUID()}`;
  let database = createDatabaseImpl(name);
  assert.equal(database.adapter, "memory");
  await database.put({ _id: "marker", value: "memory" });
  assert.throws(() => configureNodeLocalDatabaseFactory(() => null), /already been opened/i);
  await database.close();
  database = createDatabaseImpl(name);
  assert.equal((await database.get("marker")).value, "memory");
  await database.destroy();
});
