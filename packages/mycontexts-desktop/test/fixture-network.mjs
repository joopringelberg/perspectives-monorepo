// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Test only: loaded into the PDR host with --import. Reads of the public repositories go to
// the local fixture server; every other connection is refused and reported on standard error.
// With a line to the network of test-network.mjs, mycontexts.com is reached through that line.
// The directory for faults can contain two files. While there is "disk-full", nothing can be written.
// "crash-after-writing" holds a text: the process is killed directly after it has written that somewhere.

import { Buffer } from "node:buffer";
import { existsSync, readFileSync, unlinkSync } from "node:fs";
import http from "node:http";
import https from "node:https";
import { syncBuiltinESMExports } from "node:module";
import net from "node:net";
import { join } from "node:path";
import process from "node:process";
import { DatabaseSync, StatementSync } from "node:sqlite";
import { URL } from "node:url";

const port = Number(process.env.MYCONTEXTS_TEST_FIXTURE_PORT);
const line = Number(process.env.MYCONTEXTS_TEST_LINE);
const plainRequest = http.request;
const secureRequest = https.request;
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
  if (line && host === "mycontexts.com") return secureRequest(input, second, third);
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
  if (line && target.host === "mycontexts.com") {
    Object.assign(target, { host: "127.0.0.1", port: line });
    return connect.apply(this, parameters);
  }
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
  const crash = join(faults, "crash-after-writing");
  const { run } = StatementSync.prototype;
  StatementSync.prototype.run = function (...values) {
    const result = run.apply(this, values);
    if (existsSync(crash)) {
      const text = readFileSync(crash, "utf8");
      if (values.some(value => Buffer.isBuffer(value) && value.includes(text))) {
        unlinkSync(crash);
        process.kill(process.pid, "SIGKILL");
      }
    }
    return result;
  };
}
