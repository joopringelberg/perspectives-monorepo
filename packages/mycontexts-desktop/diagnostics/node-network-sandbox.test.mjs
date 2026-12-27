import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { createSocket } from "node:dgram";
import { once } from "node:events";
import { mkdtemp, rmdir } from "node:fs/promises";
import { createServer } from "node:http";
import { createServer as createSocketServer } from "node:net";
import { tmpdir } from "node:os";
import path from "node:path";
import process from "node:process";
import test from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath, URL } from "node:url";
import { promisify } from "node:util";

const execFileAsync = promisify(execFile);
const child = fileURLToPath(new URL("./node-network-sandbox-child.mjs", import.meta.url));

test("macOS sandbox probes TCP, UDP and Unix socket routes", {
  skip: process.platform !== "darwin",
}, async t => {
  let deniedConnections = 0;
  let deniedWebSockets = 0;
  const denied = createServer((_request, response) => response.end("unexpected"));
  denied.on("connection", () => { deniedConnections++; });
  denied.on("upgrade", (_request, socket) => { deniedWebSockets++; socket.destroy(); });
  denied.listen(0, "127.0.0.1");
  await once(denied, "listening");
  t.after(() => denied.close());
  const deniedPort = denied.address().port;

  const allowed = createServer((request, response) => {
    if (request.url === "/redirect") {
      response.writeHead(302, { location: `http://127.0.0.1:${deniedPort}/ok` });
      response.end();
    } else {
      response.end("ok");
    }
  });
  allowed.listen(0, "127.0.0.1");
  await once(allowed, "listening");
  t.after(() => allowed.close());
  const allowedPort = allowed.address().port;
  const udp = createSocket("udp4");
  let udpMessages = 0;
  udp.on("message", () => { udpMessages++; });
  udp.bind(0, "127.0.0.1");
  await once(udp, "listening");
  t.after(() => udp.close());
  const udpPort = udp.address().port;
  assert.notEqual(udpPort, allowedPort);
  const socketDir = await mkdtemp(path.join(tmpdir(), "mycontexts-sandbox-"));
  const unixPath = path.join(socketDir, "listener.sock");
  const unix = createSocketServer(socket => socket.destroy());
  let unixConnections = 0;
  unix.on("connection", () => { unixConnections++; });
  unix.listen(unixPath);
  await once(unix, "listening");
  t.after(async () => {
    await new Promise((resolve, reject) => unix.close(error => error ? reject(error) : resolve()));
    await rmdir(socketDir);
  });
  const policy = `(version 1)(allow default)(deny network-outbound)(allow network-outbound (remote ip "localhost:${allowedPort}"))`;
  const { stdout } = await execFileAsync("/usr/bin/sandbox-exec", [
    "-p", policy, process.execPath, child, String(allowedPort), String(deniedPort), String(udpPort), unixPath,
  ], { timeout: 15000 });
  assert.deepEqual(JSON.parse(stdout), {
    allowedFetch: true,
    allowedXhr: true,
    deniedFetch: false,
    deniedXhr: false,
    deniedTcp: false,
    deniedWebSocket: false,
    redirectedFetch: false,
    deniedUdpSend: false,
    unixSocket: false,
  });
  await delay(50);
  assert.equal(deniedConnections, 0);
  assert.equal(udpMessages, 0);
  assert.equal(unixConnections, 0);

  const control = await execFileAsync(process.execPath, [
    child, String(allowedPort), String(deniedPort), String(udpPort), unixPath,
  ], { timeout: 15000 });
  assert.deepEqual(JSON.parse(control.stdout), {
    allowedFetch: true,
    allowedXhr: true,
    deniedFetch: true,
    deniedXhr: true,
    deniedTcp: true,
    deniedWebSocket: false,
    redirectedFetch: true,
    deniedUdpSend: true,
    unixSocket: true,
  });
  await delay(50);
  assert.ok(deniedConnections > 0);
  assert.equal(deniedWebSockets, 1);
  assert.equal(udpMessages, 1);
  assert.equal(unixConnections, 1);
});
