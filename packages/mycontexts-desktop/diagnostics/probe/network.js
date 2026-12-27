/* global SharedWorker, URL, clearTimeout, document, setTimeout, window */

import { runGuestEgressChecks, runNetworkChecks } from "./network-check.mjs";

const probe = window.__NETWORK_PROBE__;
const nativeResults = document.getElementById("native-results");
const windowResults = document.getElementById("window-results");
const workerResults = document.getElementById("worker-results");

async function run() {
  if (!probe) throw new Error("Native diagnostic endpoints were not configured");
  if (probe.externalUrl) {
    document.getElementById("network-description").textContent =
      "This guest-only probe also attempts anonymous external HTTP, redirects and WebSockets. A failed request does not by itself prove network isolation.";
    document.getElementById("network-mode").textContent =
      "Both local endpoints are unrestricted; only run the external probe in a disposable, isolated guest.";
  }
  nativeResults.textContent = JSON.stringify(probe.native, null, 2);
  try {
    const result = await runNetworkChecks(probe);
    if (probe.externalUrl) result.external = await runGuestEgressChecks(probe);
    windowResults.textContent = JSON.stringify(result, null, 2);
  } catch (error) {
    windowResults.textContent = `Failed: ${error.message}`;
  }

  if (!("SharedWorker" in window)) throw new Error("SharedWorker is unavailable");
  const worker = new SharedWorker(new URL("./network-worker.js", import.meta.url), { type: "module" });
  try {
    const result = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(new Error("SharedWorker probe timed out")), 60000);
      worker.onerror = () => { clearTimeout(timer); reject(new Error("SharedWorker failed")); };
      worker.port.onmessage = ({ data }) => {
        clearTimeout(timer);
        if (data.error) reject(new Error(data.error));
        else resolve(data.result);
      };
      worker.port.postMessage(probe);
    });
    workerResults.textContent = JSON.stringify(result, null, 2);
  } finally {
    worker.port.close();
  }
}

run().catch((error) => { workerResults.textContent = `Failed: ${error.message}`; });
