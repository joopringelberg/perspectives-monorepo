/* global document, window */
import { runBinaryProbe } from "./binary-check.mjs";

const status = document.getElementById("status");
const command = window.__TAURI__.window.getCurrentWindow().label === "binary-sidecar-probe"
  ? "binary_sidecar_echo" : "binary_probe_echo";
runBinaryProbe(window.__TAURI__.core.invoke, command).then(
  bytes => { status.textContent = `Passed: ${bytes} bytes, including empty and rejected inputs`; },
  error => { status.textContent = `Failed: ${error}`; },
);
