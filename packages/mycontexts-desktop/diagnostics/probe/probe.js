/* global clearTimeout, document, indexedDB, navigator, setTimeout, window */

import { getSharedWorkerConnection, SharedWorkerChannelPromise } from "perspectives-proxy";
import PouchDB from "pouchdb-browser";
import { startPDR } from "../../../mycontexts/src/startPDR.tsx";

function show(id, text) {
  document.getElementById(id).textContent = text;
}

function withTimeout(promise, milliseconds, operation) {
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => reject(new Error(`${operation} timed out`)), milliseconds);
    promise.then(
      (value) => { clearTimeout(timer); resolve(value); },
      (error) => { clearTimeout(timer); reject(error); }
    );
  });
}

async function checkServiceWorker() {
  if (!("serviceWorker" in navigator)) {
    show("service-worker", "Unavailable");
    return;
  }
  try {
    await withTimeout(navigator.serviceWorker.register("./relay-sw.js"), 5000, "Registration");
    await withTimeout(navigator.serviceWorker.ready, 5000, "Activation");
    show("service-worker", navigator.serviceWorker.controller ? "Active and controlling" : "Active, not controlling");
  } catch (error) {
    show("service-worker", `Failed: ${error.message}`);
  }
}

async function checkPDR() {
  try {
    startPDR();
    const channel = await withTimeout(SharedWorkerChannelPromise, 15000, "Proxy initialization");
    show("proxy", "Initialized");
    show("transport", getSharedWorkerConnection() ? "SharedWorker" : "Page-hosted relay");
    await withTimeout(channel.channelId, 15000, "Channel handshake");
    show("handshake", "Received");
    const started = await withTimeout(channel.pdrStarted(), 15000, "PDR status request");
    show("request", `Responded (PDR ${started ? "started" : "not started"})`);
  } catch (error) {
    if (document.getElementById("proxy").textContent === "Checking...") {
      show("proxy", `Failed: ${error.message}`);
      show("transport", "Not reached");
      show("handshake", "Not reached");
      show("request", "Not reached");
    } else if (document.getElementById("handshake").textContent === "Checking...") {
      show("handshake", `Failed: ${error.message}`);
      show("request", "Not reached");
    } else {
      show("request", `Failed: ${error.message}`);
    }
  }
}

function checkStorage() {
  if (!("indexedDB" in window)) {
    show("storage", "Unavailable");
    return;
  }
  const request = indexedDB.open("mycontexts-desktop-spike-diagnostic-v1", 1);
  request.onupgradeneeded = () => request.result.createObjectStore("probe");
  request.onerror = () => show("storage", `Open failed: ${request.error?.message}`);
  request.onblocked = () => show("storage", "Open blocked by another connection");
  request.onsuccess = () => {
    const db = request.result;
    let transaction;
    try {
      transaction = db.transaction("probe", "readwrite");
    } catch (error) {
      show("storage", `Transaction failed: ${error.message}`);
      db.close();
      return;
    }
    const store = transaction.objectStore("probe");
    const get = store.get("marker");
    let result = "Marker written; restart to check";
    get.onsuccess = () => {
      if (get.result === undefined) {
        store.put("desktop-diagnostic", "marker");
      } else {
        result = get.result === "desktop-diagnostic"
          ? "Marker found (compare after restart)"
          : "Unexpected marker value; not modified";
      }
    };
    transaction.oncomplete = () => {
      show("storage", result);
      db.close();
    };
    transaction.onerror = () => show("storage", `Transaction failed: ${transaction.error?.message}`);
    transaction.onabort = () => { show("storage", `Transaction aborted: ${transaction.error?.message}`); db.close(); };
  };
}

async function checkPouchDB() {
  let db;
  try {
    db = new PouchDB("mycontexts-desktop-spike-pouch-diagnostic-v1");
    let existing;
    try {
      existing = await db.get("marker");
    } catch (error) {
      if (error.status !== 404) throw error;
    }
    if (existing && existing.value !== "desktop-diagnostic") {
      show("pouch", "Unexpected marker value; not modified");
      return;
    }
    if (!existing) await db.put({ _id: "marker", value: "desktop-diagnostic" });
    await db.close();
    db = new PouchDB("mycontexts-desktop-spike-pouch-diagnostic-v1");
    const reopened = await db.get("marker");
    if (reopened.value !== "desktop-diagnostic") throw new Error("Marker changed after reopening");
    show("pouch", existing ? "Marker found and database reopened" : "Marker written and database reopened; restart to check");
  } catch (error) {
    show("pouch", `Failed: ${error.message}`);
  } finally {
    if (db) {
      try {
        await db.close();
      } catch (error) {
        show("pouch", `Close failed: ${error.message}`);
      }
    }
  }
}

show("protocol", window.location.protocol);
show("secure", window.isSecureContext ? "Yes" : "No");
show("host", window.__MYCONTEXTS_HOST__ ?? "browser");
show("workers", `ServiceWorker: ${"serviceWorker" in navigator}; SharedWorker: ${"SharedWorker" in window}`);
checkStorage();
checkPouchDB();
checkServiceWorker().then(checkPDR);
