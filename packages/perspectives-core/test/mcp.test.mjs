// SPDX-FileCopyrightText: 2026 Joop Ringelberg
// SPDX-License-Identifier: GPL-3.0-or-later

import test from "node:test";
import assert from "node:assert/strict";
import { setTimeout } from "node:timers";
import { Client } from "@modelcontextprotocol/sdk/client/index.js";
import { InMemoryTransport } from "@modelcontextprotocol/sdk/inMemory.js";
import { createServer } from "../scripts/mcp-server.mjs";

async function connected(send) {
  const server = createServer(send);
  const client = new Client({ name: "test", version: "1.0.0" });
  const [clientTransport, serverTransport] = InMemoryTransport.createLinkedPair();
  await server.connect(serverTransport);
  await client.connect(clientTransport);
  return client;
}

test("MCP exposes compiler diagnostics and read-only inspection using LSP", async () => {
  const calls = [];
  const client = await connected(async (request) => {
    calls.push(request);
    if (request.method === "textDocument/didOpen") {
      return [JSON.stringify({ method: "textDocument/publishDiagnostics", params: {
        uri: request.params.textDocument.uri, diagnostics: [{ severity: 2, message: "provenance warning" }],
      } })];
    }
    if (request.id !== undefined) return [JSON.stringify({ id: request.id, result: { members: [] } })];
    return [];
  });
  try {
    const tools = await client.listTools();
    assert.deepEqual(tools.tools.map((tool) => tool.name), ["arc_analyze", "arc_inspect", "arc_model_source"]);
    const analyzed = await client.callTool({ name: "arc_analyze", arguments: { source: "source" } });
    assert.equal(JSON.parse(analyzed.content[0].text)[0].message, "provenance warning");
    const inspected = await client.callTool({ name: "arc_inspect", arguments: {
      source: "source", operation: "members", line: 2, character: 4,
    } });
    assert.deepEqual(JSON.parse(inspected.content[0].text).result, { members: [] });
    assert.equal(calls[3].method, "perspectives/members");
    assert.deepEqual(calls[3].params.position, { line: 2, character: 4 });
    assert.equal(calls[4].method, "textDocument/didClose");
    const model = await client.callTool({ name: "arc_model_source", arguments: { modelUri: "model://example#X" } });
    assert.deepEqual(JSON.parse(model.content[0].text), { members: [] });
    assert.equal(calls[5].params.uri, "perspectives-model:model://example#X");
  } finally { await client.close(); }
});

test("MCP reports missing diagnostics and closes the temporary document", async () => {
  const calls = [];
  const client = await connected(async (request) => { calls.push(request); return []; });
  try {
    const response = await client.callTool({ name: "arc_analyze", arguments: { source: "broken" } });
    assert.equal(response.isError, true);
    assert.match(response.content[0].text, /did not return compiler diagnostics/);
    assert.equal(calls[1].method, "textDocument/didClose");
  } finally { await client.close(); }
});

test("concurrent analyses do not overlap PDR document sessions", async () => {
  const methods = [];
  const client = await connected(async (request) => {
    methods.push(request.method);
    if (request.method === "textDocument/didOpen") {
      await new Promise((resolve) => setTimeout(resolve, 10));
      return [JSON.stringify({ method: "textDocument/publishDiagnostics", params: {
        uri: request.params.textDocument.uri, diagnostics: [],
      } })];
    }
    return [];
  });
  try {
    const responses = await Promise.all(["one", "two"].map((source) =>
      client.callTool({ name: "arc_analyze", arguments: { source } })));
    assert.ok(responses.every((response) => !response.isError));
    assert.deepEqual(methods, [
      "textDocument/didOpen", "textDocument/didClose",
      "textDocument/didOpen", "textDocument/didClose",
    ]);
  } finally { await client.close(); }
});
