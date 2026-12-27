/* global document, MessageChannel, window */
import { configurePDRproxy, SharedWorkerChannelPromise } from "perspectives-proxy";
import { listenForSidecarMessages } from "./sidecar-events.mjs";

async function run() {
  const { core, event } = window.__TAURI__;
  const label = window.__TAURI__.window.getCurrentWindow().label;
  const ports = new MessageChannel();
  let routingFailed = false;
  await listenForSidecarMessages(event, label, ports.port2, error => {
    routingFailed = true;
    document.getElementById("status").textContent = `Failed: ${error}`;
  });
  await event.listen("sidecar-probe-stopped", ({ payload }) => {
    routingFailed = true;
    document.getElementById("status").textContent = `Failed: ${payload}`;
  });
  ports.port2.onmessage = ({ data }) => {
    core.invoke("sidecar_probe_request", { message: data }).catch(error => {
      routingFailed = true;
      document.getElementById("status").textContent = `Failed: ${error}`;
    });
  };
  configurePDRproxy("messagePortChannel", { messagePort: ports.port1 });
  await core.invoke("sidecar_probe_connect");
  const channel = await SharedWorkerChannelPromise;
  const id = await channel.channelId;
  document.getElementById("channel").textContent = `Connected (${id})`;
  const started = await channel.pdrStarted();
  if (!routingFailed) {
    document.getElementById("status").textContent = `Responded (PDR ${started ? "started" : "not started"})`;
  }
}

run().catch(error => {
  document.getElementById("channel").textContent = `Failed: ${error}`;
});
