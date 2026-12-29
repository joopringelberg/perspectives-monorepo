// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Test only: loaded into the PDR host with --import. Reads of the public repositories go to
// the local fixture server; every other connection is refused and reported on standard error.
// While there is a file "disk-full" in the directory for faults, nothing can be written.

import { existsSync } from "node:fs";
import http from "node:http";
import https from "node:https";
import { syncBuiltinESMExports } from "node:module";
import net from "node:net";
import { join } from "node:path";
import process from "node:process";
import { DatabaseSync } from "node:sqlite";
import { URL } from "node:url";

const port = Number(process.env.MYCONTEXTS_TEST_FIXTURE_PORT);
const plainRequest = http.request;
const repositories = new Set(["perspectives.domains", "joopringelberg.nl"]);

function describe(input, options) {
  if (typeof input === "string" || input instanceof URL) {
    const url = new URL(input);
    return { ...options, hostname: url.hostname, path: url.pathname + url.search };
  }
  return { ...input };
}

https.request = function (input, second, third) {
  const callback = typeof second === "function" ? second : third;
  const options = describe(input, typeof second === "function" ? {} : second);
  const host = options.hostname ?? options.host;
  const method = (options.method ?? "GET").toUpperCase();
  const allowed = repositories.has(host) && ["GET", "HEAD"].includes(method);
  if (!allowed) {
    process.stderr.write(`FIXTURE NETWORK REFUSED ${method} https://${host}${options.path}\n`);
  }
  return plainRequest({
    method, path: options.path, headers: { accept: "application/json", "x-repository": host }, host: "127.0.0.1",
    port: allowed ? port : 1,
  }, callback);
};
https.get = (...parameters) => {
  const request = https.request(...parameters);
  request.end();
  return request;
};

const connect = net.Socket.prototype.connect;
net.Socket.prototype.connect = function (...parameters) {
  const [options] = Array.isArray(parameters[0]) ? parameters[0] : parameters;
  const target = typeof options === "object" ? options : { port: options, host: parameters[1] };
  if (target.path === undefined && Number(target.port) !== port) {
    process.stderr.write(`FIXTURE NETWORK REFUSED ${target.host ?? "localhost"}:${target.port}\n`);
    process.nextTick(() => this.destroy(Object.assign(new Error("Network access refused by the test"), { code: "ECONNREFUSED" })));
    return this;
  }
  return connect.apply(this, parameters);
};
syncBuiltinESMExports();

const faults = process.env.MYCONTEXTS_TEST_FAULTS;
if (faults) {
  const { exec } = DatabaseSync.prototype;
  DatabaseSync.prototype.exec = function (sql) {
    if (sql.startsWith("BEGIN") && existsSync(join(faults, "disk-full"))) {
      throw Object.assign(new Error("database or disk is full"), { code: "ERR_SQLITE_ERROR", errcode: 13 });
    }
    return exec.call(this, sql);
  };
}
