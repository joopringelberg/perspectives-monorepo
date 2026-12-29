// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// A local stand-in for the public repositories at perspectives.domains and joopringelberg.nl.
// It replays recorded responses. While recording, an unknown read is fetched anonymously
// from the real repository and added; writes are never forwarded.

import { existsSync, readFileSync } from "node:fs";
import { mkdir, readFile, rename, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { dirname } from "node:path";
import { fileURLToPath, URL } from "node:url";

export const recordingPath = fileURLToPath(new URL("./.fixtures/model-repository.json", import.meta.url));
const READABLE = /^\/(?:models|cw)_[a-z_]+\/(?:[^/_][^/]*(?:\/[^/]+)?)?$/;

function requestKey(address) {
  const url = new URL(address, "http://localhost");
  url.searchParams.delete("_");
  url.searchParams.delete("_nonce");
  url.searchParams.sort();
  return url.pathname + url.search;
}

// With a purpose, reads are only recorded until that purpose has been marked as fully recorded.
export async function startModelRepository({ record = false, purpose } = {}) {
  const recording = record && !existsSync(recordingPath) ? {} : JSON.parse(await readFile(recordingPath, "utf8"));
  const recorded = `recorded for ${purpose}`;
  if (purpose) record = !recording[recorded];
  let answersLeft = Infinity;
  const missing = new Set();
  const published = new Map();

  async function answer(method, host, address) {
    const path = requestKey(address);
    const [, database, document] = new URL(path, "http://localhost").pathname.split("/");
    if (host === "perspectives.domains" && published.has(database)) {
      const documents = published.get(database);
      const content = document ? documents[decodeURIComponent(document)] : { db_name: database, doc_count: Object.keys(documents).length, update_seq: 1 };
      if (content && (method === "GET" || method === "HEAD")) return { status: 200, type: "application/json", body: JSON.stringify(content) };
    }
    const key = host === "perspectives.domains" ? path : `//${host}${path}`;
    if (method !== "GET" && method !== "HEAD") return { status: 405, type: "application/json", body: '{"error":"method_not_allowed"}' };
    if (!recording[key] && record && READABLE.test(new URL(path, "http://localhost").pathname)) {
      const response = await globalThis.fetch(`https://${host}${path}`, { headers: { accept: "application/json" }, credentials: "omit", redirect: "error" });
      if (response.status !== 200 && response.status !== 404) throw new Error(`HTTP ${response.status} for ${key}`);
      recording[key] = { status: response.status, type: response.headers.get("content-type"), body: await response.text() };
    }
    if (recording[key]) return recording[key];
    missing.add(key);
    return { status: 404, type: "application/json", body: '{"error":"not_found","reason":"missing"}' };
  }

  const server = createServer((request, response) => {
    if (answersLeft-- <= 0) return void response.writeHead(503).end();
    answer(request.method, request.headers["x-repository"], request.url).then(({ status, type, body }) => {
      response.writeHead(status, { "content-type": type ?? "application/json" }).end(request.method === "HEAD" ? undefined : body);
    }, error => {
      missing.add(`${request.url}: ${error.message}`);
      response.writeHead(500).end();
    });
  });
  await new Promise((resolve, reject) => server.once("error", reject).listen(0, "127.0.0.1", resolve));
  return {
    port: server.address().port,
    answer,
    // Serves a small database from test/fixtures instead of the recording.
    publish(database, change) {
      const documents = JSON.parse(readFileSync(new URL(`./fixtures/${database}.json`, import.meta.url), "utf8"));
      change(documents);
      published.set(database, documents);
    },
    // Reads that were not in the recording.
    missing,
    // How the readable names in a model, normally System, correspond to the stable ones.
    mapping(model = "tiodn6tcyc") {
      const key = Object.keys(recording).find(name => name.includes(`-${model}%40`) && name.includes("/stableIdMapping.json"));
      if (!key) throw new Error(`The recording does not contain model ${model}`);
      return JSON.parse(recording[key].body);
    },
    // Fails every request after the given number of answers, as when the connection is lost.
    failAfter(count) {
      answersLeft = count;
    },
    async save() {
      if (!record) return;
      if (purpose) recording[recorded] = true;
      await mkdir(dirname(recordingPath), { recursive: true });
      await writeFile(`${recordingPath}.new`, JSON.stringify(recording));
      await rename(`${recordingPath}.new`, recordingPath);
    },
    close: () => new Promise(resolve => {
      server.close(resolve);
      server.closeAllConnections();
    }),
  };
}
