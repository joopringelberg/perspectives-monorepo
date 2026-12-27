import assert from "node:assert/strict";
import http from "node:http";
import test from "node:test";
import { runGuestEgressChecks, runNetworkChecks } from "./probe/network-check.mjs";

async function localServers(serveDenied, serveAllowed = true) {
  const counts = { allowed: 0, denied: 0, allowedSockets: 0, externalRedirects: 0 };
  let deniedPort;
  const create = (kind) => {
    const server = http.createServer((request, response) => {
      response.setHeader("Connection", "close");
      if (request.url === "/stats") return response.end(JSON.stringify(counts));
      if (request.url === "/redirect" || request.url === "/redirect-external") {
        if (request.url === "/redirect-external") counts.externalRedirects += 1;
        response.writeHead(302, { Location: `http://127.0.0.1:${deniedPort}/hit` });
        return response.end();
      }
      response.end("ok");
    });
    server.on("connection", () => { counts[kind] += 1; });
    server.on("upgrade", (_request, socket) => {
      if (kind === "allowed") counts.allowedSockets += 1;
      socket.end("HTTP/1.1 400 Bad Request\r\nConnection: close\r\n\r\n");
    });
    return server;
  };
  const listen = (server) => new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const close = (server) => new Promise((resolve, reject) => server.close((error) => error ? reject(error) : resolve()));
  const allowed = create("allowed");
  const denied = create("denied");
  await Promise.all([listen(allowed), listen(denied)]);
  const allowedPort = allowed.address().port;
  deniedPort = denied.address().port;
  if (!serveDenied) await close(denied);
  if (!serveAllowed) await close(allowed);
  return {
    allowedPort,
    deniedPort,
    counts,
    close: async () => {
      if (serveAllowed) await close(allowed);
      if (serveDenied) await close(denied);
    },
  };
}

test("records HTTP, redirects and WebSocket connections in the control", async () => {
  const servers = await localServers(true);
  try {
    const results = await runNetworkChecks(servers);
    assert.equal(results.allowedHttp, "ok");
    assert.equal(results.deniedHttp.outcome, "ok");
    assert.ok(results.deniedHttp.connections >= 1);
    assert.equal(results.redirectToDenied.outcome, "ok");
    assert.ok(results.redirectToDenied.connections >= 1);
    assert.ok(results.allowedWebSocket.connections >= 1);
    assert.ok(results.deniedWebSocket.connections >= 1);
  } finally {
    await servers.close();
  }
});

test("reports externally directed HTTP, redirects and WebSocket attempts", async () => {
  const servers = await localServers(true);
  try {
    const result = await runGuestEgressChecks({
      allowedPort: servers.allowedPort,
      externalUrl: `http://127.0.0.1:${servers.deniedPort}/hit`,
    });
    assert.equal(result.directHttp, "ok");
    assert.equal(result.redirectHttp.outcome, "ok");
    assert.equal(result.redirectHttp.localRedirects, 1);
    assert.equal(result.directWebSocket, "rejected");
    assert.ok(servers.counts.denied >= 3);
  } finally {
    await servers.close();
  }
});

test("surfaces failed external attempts without treating them as proof of isolation", async () => {
  const servers = await localServers(false);
  try {
    const result = await runGuestEgressChecks({
      allowedPort: servers.allowedPort,
      externalUrl: `http://127.0.0.1:${servers.deniedPort}/hit`,
    });
    assert.match(result.directHttp, /^failed:/);
    assert.match(result.redirectHttp.outcome, /^failed:/);
    assert.equal(result.redirectHttp.localRedirects, 1);
    assert.equal(result.directWebSocket, "rejected");
  } finally {
    await servers.close();
  }
});

test("reports an unavailable local redirect counter", async () => {
  const servers = await localServers(true, false);
  try {
    const result = await runGuestEgressChecks({
      allowedPort: servers.allowedPort,
      externalUrl: `http://127.0.0.1:${servers.deniedPort}/hit`,
    });
    assert.equal(result.directHttp, "ok");
    assert.match(result.redirectHttp.outcome, /^failed:/);
    assert.equal(result.redirectHttp.localRedirects, null);
    assert.ok(result.redirectHttp.statisticsError);
  } finally {
    await servers.close();
  }
});

test("continues probing and reports missing statistics when the allowed server is unavailable", async () => {
  const servers = await localServers(true, false);
  try {
    const results = await runNetworkChecks(servers);
    assert.match(results.allowedHttp, /^failed:/);
    assert.equal(results.deniedHttp.outcome, "ok");
    assert.equal(results.deniedHttp.connections, null);
    assert.ok(results.deniedHttp.statisticsError);
  } finally {
    await servers.close();
  }
});

test("reports an unreachable endpoint without treating it as a connection", async () => {
  const servers = await localServers(false);
  try {
    const results = await runNetworkChecks(servers);
    assert.match(results.deniedHttp.outcome, /^failed:/);
    assert.equal(results.deniedHttp.connections, 0);
    assert.match(results.redirectToDenied.outcome, /^failed:/);
    assert.equal(results.redirectToDenied.connections, 0);
    assert.ok(results.allowedWebSocket.connections >= 1);
    assert.equal(results.deniedWebSocket.connections, 0);
  } finally {
    await servers.close();
  }
});
