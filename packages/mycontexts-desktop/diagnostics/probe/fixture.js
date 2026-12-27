/* global SharedWorker, URL, clearTimeout, document, setTimeout */

import { inspectIndexedDb } from "./fixture-worker-check.mjs";

inspectIndexedDb(globalThis, "mycontexts-fixture-page-marker-v2").then(storage => {
  document.getElementById("page-storage").textContent = JSON.stringify(storage);
});

function runWorker(createWorker, id) {
  const result = document.getElementById(id);
  if (!("SharedWorker" in globalThis)) {
    result.textContent = "Failed: SharedWorker unavailable";
    return;
  }
  let worker;
  try {
    worker = createWorker();
  } catch (error) {
    result.textContent = `Failed: ${error.message}`;
    return;
  }
  const timer = setTimeout(() => {
    result.textContent = "Failed: SharedWorker diagnostic timed out";
    worker.port.close();
  }, 120000);
  worker.onerror = () => {
    clearTimeout(timer);
    result.textContent = "Failed: SharedWorker could not start";
    worker.port.close();
  };
  worker.port.onmessage = ({ data }) => {
    clearTimeout(timer);
    const storage = `IndexedDB: ${JSON.stringify(data.storage)}\nPouchDB: ${data.pouch}; Blob: ${data.blob}\nRequests: ${JSON.stringify(data.trace)}\n`;
    result.textContent = storage + (data.error
      ? `PDR failed: ${data.error}`
      : `PDR decoded ${data.models} models and ${data.manifests} manifests.`);
    worker.port.close();
  };
  worker.port.postMessage("run");
}

runWorker(() => new SharedWorker(new URL("./fixture-worker.js", import.meta.url), { type: "module" }), "result");
runWorker(() => new SharedWorker(new URL("./fixture-worker-no-keyval.js", import.meta.url), { type: "module" }), "no-keyval-result");
