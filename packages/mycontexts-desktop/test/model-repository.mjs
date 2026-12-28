// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// A local stand-in for the public model repository at perspectives.domains.
// It replays recorded responses. While recording, an unknown read is fetched anonymously
// from the real repository and kept; writes are never forwarded.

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

export async function startModelRepository({ record = false } = {}) {
  const recording = record ? {} : JSON.parse(await readFile(recordingPath, "utf8"));
  const missing = new Set();

  async function answer(method, address) {
    const key = requestKey(address);
    if (method !== "GET" && method !== "HEAD") return { status: 405, type: "application/json", body: '{"error":"method_not_allowed"}' };
    if (!recording[key] && record && READABLE.test(new URL(key, "http://localhost").pathname)) {
      const response = await globalThis.fetch(`https://perspectives.domains${key}`, { headers: { accept: "application/json" }, credentials: "omit", redirect: "error" });
      if (response.status !== 200 && response.status !== 404) throw new Error(`HTTP ${response.status} for ${key}`);
      recording[key] = { status: response.status, type: response.headers.get("content-type"), body: await response.text() };
    }
    if (recording[key]) return recording[key];
    missing.add(key);
    return { status: 404, type: "application/json", body: '{"error":"not_found","reason":"missing"}' };
  }

  const server = createServer((request, response) => {
    answer(request.method, request.url).then(({ status, type, body }) => {
      response.writeHead(status, { "content-type": type ?? "application/json" }).end(request.method === "HEAD" ? undefined : body);
    }, error => {
      missing.add(`${request.url}: ${error.message}`);
      response.writeHead(500).end();
    });
  });
  await new Promise((resolve, reject) => server.once("error", reject).listen(0, "127.0.0.1", resolve));
  return {
    port: server.address().port,
    // Reads that were not in the recording.
    missing,
    // How the readable names in model System correspond to the stable ones.
    mapping() {
      const key = Object.keys(recording).find(name => /-tiodn6tcyc%40.*\/stableIdMapping\.json/.test(name));
      if (!key) throw new Error("The recording does not contain model System");
      return JSON.parse(recording[key].body);
    },
    async save() {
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
