/* global self */

import { inspectBlob, inspectIndexedDb, runFixtureValidation } from "./fixture-worker-check.mjs";
import PouchDB from "pouchdb-browser";

async function inspectPouchDb(databaseName) {
  let db;
  try {
    db = new PouchDB(databaseName);
    let existing;
    try {
      existing = await db.get("marker");
    } catch (error) {
      if (error.status !== 404) throw error;
    }
    if (existing && existing.value !== "fixture-diagnostic") {
      throw new Error("Unexpected PouchDB marker; not modified");
    }
    if (!existing) await db.put({ _id: "marker", value: "fixture-diagnostic" });
    await db.close();
    db = undefined;
    db = new PouchDB(databaseName);
    const reopened = await db.get("marker");
    if (reopened.value !== "fixture-diagnostic") throw new Error("Unexpected reopened PouchDB marker");
    return existing ? "marker found and reopened" : "marker written and reopened";
  } finally {
    if (db) await db.close();
  }
}

export function startFixtureWorker(localFetch, validate, databaseName, trace) {
  let started = false;
  self.onconnect = ({ ports: [port] }) => {
    port.onmessage = async () => {
      if (started) {
        port.postMessage({ error: "This diagnostic accepts only one request" });
        return;
      }
      started = true;
      const storage = await inspectIndexedDb(globalThis, databaseName);
      const blob = await inspectBlob(globalThis);
      let pouch;
      try {
        pouch = await inspectPouchDb(`${databaseName}-pouch`);
      } catch (error) {
        pouch = `failed: ${error.message}`;
      }
      try {
        const result = await runFixtureValidation(localFetch, validate);
        port.postMessage({ storage, blob, pouch, trace, ...result });
      } catch (error) {
        port.postMessage({ storage, blob, pouch, trace, error: error.message });
      }
    };
  };
}
