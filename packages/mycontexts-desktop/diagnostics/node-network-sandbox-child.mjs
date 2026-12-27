import console from "node:console";
import { createSocket } from "node:dgram";
import { createRequire } from "node:module";
import { connect } from "node:net";
import process from "node:process";
import { clearTimeout, setTimeout } from "node:timers";
import { URL } from "node:url";

const require = createRequire(new URL("../../perspectives-core/package.json", import.meta.url));
const XMLHttpRequest = require("xhr2");

const [allowedPort, deniedPort, udpPort, unixPath] = process.argv.slice(2);
const allowed = `http://127.0.0.1:${allowedPort}`;
const denied = `http://127.0.0.1:${deniedPort}`;

async function fetchResult(url) {
  try {
    const response = await globalThis.fetch(url, { signal: globalThis.AbortSignal.timeout(2000) });
    return response.ok;
  } catch {
    return false;
  }
}

function xhrResult(url) {
  return new Promise(resolve => {
    const request = new XMLHttpRequest();
    request.open("GET", url);
    request.timeout = 2000;
    request.onload = () => resolve(request.status === 200);
    request.onerror = request.ontimeout = () => resolve(false);
    request.send();
  });
}

function tcpResult(port) {
  return new Promise(resolve => {
    const socket = connect({ host: "127.0.0.1", port: Number(port) });
    socket.setTimeout(2000);
    socket.once("connect", () => { socket.destroy(); resolve(true); });
    socket.once("error", () => resolve(false));
    socket.once("timeout", () => { socket.destroy(); resolve(false); });
  });
}

function webSocketResult(port) {
  return new Promise(resolve => {
    const socket = new globalThis.WebSocket(`ws://127.0.0.1:${port}/socket`);
    const timer = setTimeout(() => { socket.close(); resolve(false); }, 2000);
    socket.onopen = () => { clearTimeout(timer); socket.close(); resolve(true); };
    socket.onerror = () => { clearTimeout(timer); resolve(false); };
  });
}

function udpResult(port) {
  return new Promise(resolve => {
    const socket = createSocket("udp4");
    socket.once("error", () => { socket.close(); resolve(false); });
    socket.send("synthetic", Number(port), "127.0.0.1", error => {
      socket.close();
      resolve(!error);
    });
  });
}

function unixResult(path) {
  return new Promise(resolve => {
    const socket = connect({ path });
    socket.setTimeout(2000);
    socket.once("connect", () => { socket.destroy(); resolve(true); });
    socket.once("error", () => resolve(false));
    socket.once("timeout", () => { socket.destroy(); resolve(false); });
  });
}

console.log(JSON.stringify({
  allowedFetch: await fetchResult(`${allowed}/ok`),
  allowedXhr: await xhrResult(`${allowed}/ok`),
  deniedFetch: await fetchResult(`${denied}/ok`),
  deniedXhr: await xhrResult(`${denied}/ok`),
  deniedTcp: await tcpResult(deniedPort),
  deniedWebSocket: await webSocketResult(deniedPort),
  redirectedFetch: await fetchResult(`${allowed}/redirect`),
  deniedUdpSend: await udpResult(udpPort),
  unixSocket: await unixResult(unixPath),
}));
