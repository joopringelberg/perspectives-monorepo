/* global document, indexedDB */

import PouchDB from "pouchdb-browser";
import { markerResult } from "./isolation-marker.mjs";

const profile = document.body.dataset.profile;
const messages = {
  written: "Marker written; quit and reopen to verify.",
  found: "Own marker found. Check the other window too.",
};

function checkIndexedDB() {
  return new Promise((resolve, reject) => {
    const request = indexedDB.open("mycontexts-profile-isolation-idb-v1", 1);
    let blocked = false;
    request.onupgradeneeded = () => request.result.createObjectStore("probe");
    request.onerror = () => reject(request.error);
    request.onblocked = () => { blocked = true; reject(new Error("Database open blocked")); };
    request.onsuccess = () => {
      const db = request.result;
      if (blocked) {
        db.close();
        return;
      }
      try {
        const transaction = db.transaction("probe", "readwrite");
        const store = transaction.objectStore("probe");
        const get = store.get("marker");
        let result;
        let failure;
        get.onsuccess = () => {
          try {
            result = markerResult(profile, get.result);
            if (result === "written") store.add(profile, "marker");
          } catch (error) {
            failure = error;
            transaction.abort();
          }
        };
        transaction.oncomplete = () => { db.close(); resolve(result); };
        transaction.onabort = () => { db.close(); reject(failure || transaction.error || new Error("Transaction aborted")); };
      } catch (error) {
        db.close();
        reject(error);
      }
    };
  });
}

async function checkPouchDB() {
  const db = new PouchDB("mycontexts-profile-isolation-pouch-v1");
  try {
    let existing;
    try {
      existing = await db.get("marker");
    } catch (error) {
      if (error.status !== 404) throw error;
    }
    const result = markerResult(profile, existing?.value);
    if (result === "written") await db.put({ _id: "marker", value: profile });
    const saved = await db.get("marker");
    if (markerResult(profile, saved.value) !== "found") throw new Error("Marker missing after write");
    return result;
  } finally {
    await db.close();
  }
}

async function showResult(id, check) {
  try {
    document.getElementById(id).textContent = messages[await check()];
  } catch (error) {
    document.getElementById(id).textContent = `Failed: ${error.message}`;
  }
}

if (profile !== "A" && profile !== "B") {
  throw new Error("The storage diagnostic requires profile A or B");
}
showResult("indexeddb", checkIndexedDB);
showResult("pouchdb", checkPouchDB);
