#!/usr/bin/env node
// SPDX-FileCopyrightText: 2026 Joop Ringelberg
// SPDX-License-Identifier: GPL-3.0-or-later

import { randomUUID } from "node:crypto";
import console from "node:console";
import { realpathSync } from "node:fs";
import process from "node:process";
import { Writable } from "node:stream";
import { fileURLToPath } from "node:url";
import { McpServer } from "@modelcontextprotocol/sdk/server/mcp.js";
import { StdioServerTransport } from "@modelcontextprotocol/sdk/server/stdio.js";
import { z } from "zod";

const result = (value) => ({ content: [{ type: "text", text: JSON.stringify(value, null, 2) }] });
const failed = (error) => ({ isError: true, content: [{ type: "text", text: String(error.message ?? error) }] });

export function createServer(send) {
  const server = new McpServer({ name: "perspectives-pdr", version: "1.0.0" });
  let queue = Promise.resolve();
  const serial = (work) => {
    const operation = queue.then(work);
    queue = operation.catch(() => {});
    return operation;
  };
  const call = async (method, params, id) => {
    const messages = (await send({ jsonrpc: "2.0", method, params, ...(id === undefined ? {} : { id }) })).map(JSON.parse);
    if (id !== undefined) {
      const response = messages.find((message) => message.id === id);
      if (!response) throw new Error(`PDR did not respond to ${method}`);
      if (response.error) throw new Error(response.error.message);
      return response.result;
    }
    return messages;
  };
  const withDocument = (source, action) => serial(async () => {
    const uri = `untitled:arc-mcp-${randomUUID()}`;
    try {
      const messages = await call("textDocument/didOpen", { textDocument: { uri, languageId: "arc", version: 1, text: source } });
      const diagnostics = messages.find((message) => message.method === "textDocument/publishDiagnostics" && message.params?.uri === uri);
      if (!diagnostics) throw new Error("PDR did not return compiler diagnostics");
      return await action(uri, diagnostics.params.diagnostics);
    } finally {
      await call("textDocument/didClose", { textDocument: { uri } });
    }
  });
  server.registerTool("arc_analyze", {
    description: "Compile ARC source using the PDR and return errors and warnings. Compilation does not install the model.",
    inputSchema: { source: z.string().describe("Complete ARC source, including its versioned domain declaration") },
    annotations: { readOnlyHint: true },
  }, async ({ source }) => {
    try { return result(await withDocument(source, async (_uri, diagnostics) => diagnostics)); }
    catch (error) { return failed(error); }
  });
  server.registerTool("arc_inspect", {
    description: "Inspect an ARC document at a zero-based line and character, using the PDR language server.",
    inputSchema: {
      source: z.string().describe("Complete ARC source"),
      line: z.number().int().nonnegative(),
      character: z.number().int().nonnegative(),
      operation: z.enum(["definition", "references", "completion", "members", "perspectivesOn"]),
    },
    annotations: { readOnlyHint: true },
  }, async ({ source, line, character, operation }) => {
    try {
      return result(await withDocument(source, async (uri, diagnostics) => ({
        diagnostics,
        result: await call(
          operation === "members" || operation === "perspectivesOn" ? `perspectives/${operation}` : `textDocument/${operation}`,
          { textDocument: { uri }, position: { line, character } },
          1,
        ),
      })));
    } catch (error) { return failed(error); }
  });
  server.registerTool("arc_model_source", {
    description: "Read the source of a model installed in this PDR, given its model:// URI.",
    inputSchema: { modelUri: z.string().startsWith("model://") },
    annotations: { readOnlyHint: true },
  }, async ({ modelUri }) => {
    try { return result(await serial(() => call("perspectives/modelSource", { uri: `perspectives-model:${modelUri}` }, 1))); }
    catch (error) { return failed(error); }
  });
  return server;
}

export async function runStdio() {
  const writeProtocol = process.stdout.write.bind(process.stdout);
  process.stdout.write = process.stderr.write.bind(process.stderr);
  const stdout = new Writable({ write(chunk, encoding, callback) { writeProtocol(chunk, encoding, callback); } });
  process.env.PERSPECTIVES_KEYVAL_STORE = "";
  const runtime = await import("../dist/mcp.runtime.node.js");
  const invoke = (fn, ...args) => new Promise((resolve, reject) => {
    args.reduce((f, arg) => f(arg), fn)((message) => () => reject(new Error(message)))((value) => () => resolve(value))();
  });
  let instance;
  let starting;
  const getInstance = () => starting ??= invoke(runtime.start).then((pdr) => (instance = pdr));
  const server = createServer(async (message) => invoke(runtime.send, await getInstance(), JSON.stringify(message)));
  await server.connect(new StdioServerTransport(process.stdin, stdout));
  process.stdin.on("end", async () => {
    try {
      if (starting) await starting;
      if (instance) await invoke(runtime.stop, instance);
    } catch (error) {
      console.error(error);
    } finally {
      process.exit(0);
    }
  });
}

if (process.argv[1] && realpathSync(process.argv[1]) === fileURLToPath(import.meta.url)) {
  runStdio().catch((error) => { console.error(error); process.exitCode = 1; });
}
