// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// The network of the tests with several installations. It answers for perspectives.domains,
// joopringelberg.nl and mycontexts.com on this computer: the recorded models, the browser version of
// MyContexts, and the broker service. The messages go through the RabbitMQ server on this computer, in
// a virtual host that is made for the test and removed afterwards.
//
// Each installation has its own line to this network, which can be cut.

import { execFile } from "node:child_process";
import { randomUUID } from "node:crypto";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:https";
import { connect } from "node:net";
import { tmpdir } from "node:os";
import { extname, join } from "node:path";
import { fileURLToPath, URL } from "node:url";
import { promisify } from "node:util";

const run = promisify(execFile);
const HOSTS = ["perspectives.domains", "joopringelberg.nl", "mycontexts.com"];
const BROKER_PORT = 15673;
const RABBIT_WEB_STOMP = 15674;
const EXCHANGE = "model://perspectives.domains#zjuzxbqpgc$ou26ew3npp$External$g27edej5sx";
const pages = fileURLToPath(new URL("../../mycontexts/dist/", import.meta.url));
const TYPES = {
  ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".json": "application/json", ".svg": "image/svg+xml",
  ".png": "image/png", ".woff2": "font/woff2", ".woff": "font/woff", ".webmanifest": "application/manifest+json",
};

const rabbit = async (...parameters) => (await run("rabbitmqctl", ["--quiet", ...parameters], { env: { ...globalThis.process.env, LC_ALL: "en_US.UTF-8" } })).stdout;

// Everything that a test makes there carries this mark, also when it was cut off before it could clean up.
const MARK = "mycontexts-test";
async function removeFromBroker() {
  const read = async (...parameters) => JSON.parse(await rabbit(...parameters, "--formatter", "json"));
  for (const { name } of await read("list_vhosts", "name")) if (name.startsWith(`${MARK}-`)) await rabbit("delete_vhost", name);
  for (const { user, tags } of await read("list_users")) if (tags.includes(MARK)) await rabbit("delete_user", user);
}

async function body(request) {
  let text = "";
  for await (const piece of request.setEncoding("utf8")) text += piece;
  return text;
}

export async function startNetwork({ repository }) {
  const directory = await mkdtemp(join(tmpdir(), "mycontexts-network-"));
  const [keyPath, certificatePath] = ["key.pem", "certificate.pem"].map(name => join(directory, name));
  await run("/usr/bin/openssl", [
    "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "2", "-subj", "/CN=MyContexts test network",
    "-addext", `subjectAltName=${HOSTS.map(host => `DNS:${host}`).join(",")}`, "-keyout", keyPath, "-out", certificatePath,
  ]);
  const [key, cert] = await Promise.all([keyPath, certificatePath].map(path => readFile(path)));
  const virtualHost = `${MARK}-${randomUUID()}`;
  const lines = [];
  await removeFromBroker();
  await rabbit("add_vhost", virtualHost);
  repository.publish("cw_bigbangsdatabase", documents => {
    documents["BigBangsBrokerService$External"].properties[EXCHANGE] = [virtualHost];
  });

  // What the self-registration service of mycontexts.com does.
  async function register({ userName, password, queueName }) {
    if (![userName, password, queueName].every(name => /^[a-z0-9]+$/.test(name))) throw new Error("Unexpected registration");
    await rabbit("add_user", userName, password);
    await rabbit("set_user_tags", userName, MARK);
    await rabbit("set_permissions", "-p", virtualHost, userName, queueName, `${queueName}|amq\\.topic`, `${queueName}|amq\\.topic`);
  }

  async function answer(request) {
    const host = request.headers.host.split(":")[0];
    if (host !== "mycontexts.com") return repository.answer(request.method, host, request.url);
    const { pathname } = new URL(request.url, "https://mycontexts.com");
    if (pathname === "/rbsr/" && request.method === "POST") {
      await register(JSON.parse(await body(request)));
      return { status: 200, type: "application/json", body: "{}" };
    }
    const path = pathname === "/" ? "index.html" : pathname.slice(1);
    if (request.method !== "GET" || path.includes("..")) return { status: 405, body: "" };
    return readFile(join(pages, path)).then(
      content => ({ status: 200, type: TYPES[extname(path)] ?? "application/octet-stream", body: content }),
      () => ({ status: 404, body: "" }));
  }

  async function addLine() {
    let state = "open";
    const sockets = new Set();
    const server = createServer({ key, cert }, (request, response) => {
      const origin = request.headers.origin ?? "*";
      const cors = {
        "access-control-allow-origin": origin, "access-control-allow-credentials": "true",
        "access-control-allow-headers": "content-type, authorization, accept, origin, referer, x-csrf-token",
        "access-control-allow-methods": "GET, HEAD, POST, PUT, DELETE, OPTIONS",
      };
      if (request.method === "OPTIONS") return void response.writeHead(204, cors).end();
      answer(request).then(({ status, type, body: content }) => {
        response.writeHead(status, { ...cors, "content-type": type ?? "text/plain" }).end(request.method === "HEAD" ? undefined : content);
      }, error => {
        repository.missing.add(`${request.headers.host}${request.url}: ${error.message}`);
        response.writeHead(500, cors).end();
      });
    });
    server.on("connection", socket => {
      if (state === "cut") return void socket.destroy();
      // Accepted, but nothing ever comes back.
      if (state === "silent") socket.pause();
      sockets.add(socket);
      socket.on("error", () => {}).on("close", () => sockets.delete(socket));
    });
    server.on("upgrade", (request, socket, head) => {
      if (new URL(request.url, "https://mycontexts.com").pathname !== "/ws") return void socket.destroy();
      const broker = connect(RABBIT_WEB_STOMP, "127.0.0.1", () => {
        const headers = Object.entries(request.headers).map(([name, value]) => `${name}: ${value}\r\n`).join("");
        broker.write(`GET /ws HTTP/1.1\r\n${headers}\r\n`);
        broker.write(head);
        socket.pipe(broker).pipe(socket);
      });
      broker.on("error", () => socket.destroy()).on("close", () => socket.destroy());
      socket.on("error", () => broker.destroy()).on("close", () => broker.destroy());
      socket.broker = broker;
      relayed.add(socket);
      socket.on("close", () => relayed.delete(socket));
    });
    const relayed = new Set();
    await new Promise((resolve, reject) => { server.once("error", reject).listen(0, "127.0.0.1", resolve); });
    const { port } = server.address();
    const line = {
      port,
      certificatePath,
      resolverRules: [
        ...HOSTS.map(host => `MAP ${host}:443 127.0.0.1:${port}`), `MAP mycontexts.com:${BROKER_PORT} 127.0.0.1:${port}`,
        "MAP * ~NOTFOUND", "EXCLUDE 127.0.0.1",
      ].join(","),
      connected: () => relayed.size > 0,
      // The network says that it is gone.
      cut() {
        state = "cut";
        for (const socket of sockets) socket.destroy();
      },
      // Nothing arrives any more and nobody says so, as when a computer sleeps or leaves the wifi.
      silence() {
        state = "silent";
        for (const socket of relayed) {
          socket.unpipe();
          socket.broker.unpipe();
          socket.pause();
          // The broker finds out that this client is gone.
          socket.broker.removeAllListeners("close");
          socket.broker.destroy();
        }
      },
      // New connections work again; those that were silent stay silent.
      restore() {
        state = "open";
      },
      close: () => new Promise(resolve => {
        server.close(resolve);
        for (const socket of sockets) socket.destroy();
      }),
    };
    lines.push(line);
    return line;
  }

  return {
    addLine,
    // The queues with their numbers of waiting messages.
    async queues() {
      const text = await rabbit("list_queues", "-p", virtualHost, "--formatter", "json", "name", "messages", "consumers");
      return Object.fromEntries(JSON.parse(text).map(({ name, ...numbers }) => [name, numbers]));
    },
    // Loses all messages that wait in a queue.
    purge: queue => rabbit("purge_queue", "-p", virtualHost, queue),
    async close() {
      await Promise.all(lines.map(line => line.close()));
      await removeFromBroker();
      await rm(directory, { recursive: true, force: true });
    },
  };
}
