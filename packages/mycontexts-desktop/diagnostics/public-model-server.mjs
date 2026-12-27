import { createServer } from "node:http";
import { Buffer } from "node:buffer";
import console from "node:console";
import { lstat, readFile, readdir } from "node:fs/promises";
import { isAbsolute, join } from "node:path";
import process from "node:process";
import { URL, pathToFileURL } from "node:url";

const databases = new Set(["models_perspectives_domains", "cw_perspectives_domains"]);

function indexFixtures(fixture) {
  if (fixture?.format !== "mycontexts-public-model-fixtures-v1" ||
      !fixture.resources || typeof fixture.resources !== "object" || Array.isArray(fixture.resources)) {
    throw new Error("Invalid public model fixture");
  }
  const index = new Map([...databases].map(name => [name, new Map()]));
  for (const [address, document] of Object.entries(fixture.resources)) {
    const url = new URL(address);
    const parts = url.pathname.split("/");
    if (url.origin !== "https://perspectives.domains" || url.username || url.password || parts.length !== 3 ||
        !databases.has(parts[1]) || url.hash ||
        [...url.searchParams.keys()].some(key => key !== "attachments") ||
        url.searchParams.getAll("attachments").some(value => value !== "true") ||
        url.searchParams.getAll("attachments").length > 1) {
      throw new Error(`Unsupported fixture URL: ${address}`);
    }
    const id = decodeURIComponent(parts[2]);
    if (!id || id.includes("/") || document?._id !== id ||
        typeof document._rev !== "string" || !document._rev || index.get(parts[1]).has(id)) {
      throw new Error(`Invalid or duplicate fixture document: ${address}`);
    }
    for (const [name, attachment] of Object.entries(document._attachments ?? {})) {
      if (!name || name.includes("/") || typeof attachment?.content_type !== "string" ||
          !/^[\x20-\x7e]+$/.test(attachment.content_type) || typeof attachment.data !== "string" ||
          Buffer.from(attachment.data, "base64").toString("base64") !== attachment.data) {
        throw new Error(`Invalid attachment ${name} in ${id}`);
      }
    }
    index.get(parts[1]).set(id, document);
  }
  if ([...index.values()].every(documents => documents.size === 0)) throw new Error("Empty public model fixture");
  return index;
}

function respond(request, response, status, body, contentType = "application/json") {
  const bytes = Buffer.isBuffer(body) ? body : Buffer.from(JSON.stringify(body));
  response.writeHead(status, {
    "content-type": contentType,
    "content-length": bytes.length,
    "cache-control": "no-store",
    "access-control-allow-origin": "*",
  });
  response.end(request.method === "HEAD" ? undefined : bytes);
}

async function loadDiagnosticAssets(directory) {
  if (directory === undefined) return new Map();
  if (!isAbsolute(directory) ||
      !(await lstat(join(directory, "probe", "fixture.html"))).isFile() ||
      !(await lstat(join(directory, "assets"))).isDirectory()) {
    throw new Error("Invalid diagnostic assets directory");
  }
  const assets = new Map([
    ["/probe/fixture.html", {
      body: await readFile(join(directory, "probe", "fixture.html")),
      contentType: "text/html; charset=utf-8",
    }],
  ]);
  for (const entry of await readdir(join(directory, "assets"), { withFileTypes: true })) {
    if (entry.isFile() && /^[A-Za-z0-9._-]+\.js$/.test(entry.name)) {
      assets.set(`/assets/${entry.name}`, {
        body: await readFile(join(directory, "assets", entry.name)),
        contentType: "text/javascript; charset=utf-8",
      });
    }
  }
  if (assets.size === 1) throw new Error("Missing diagnostic JavaScript assets");
  return assets;
}

function handler(index, assets, request, response) {
  if (request.method !== "GET" && request.method !== "HEAD") {
    respond(request, response, 405, { error: "method_not_allowed" });
    return;
  }
  if (!request.url.startsWith("/") || request.url.startsWith("//")) {
    respond(request, response, 400, { error: "bad_request" });
    return;
  }
  const url = new URL(request.url, "http://127.0.0.1");
  if (!url.search && assets.has(url.pathname)) {
    const asset = assets.get(url.pathname);
    respond(request, response, 200, asset.body, asset.contentType);
    return;
  }
  if (url.pathname === "/_fixture_index" && !url.search) {
    const records = name => [...index.get(name).values()].map(document => ({ id: document._id, revision: document._rev }));
    respond(request, response, 200, {
      models: records("models_perspectives_domains"),
      manifests: records("cw_perspectives_domains"),
    });
    return;
  }
  const parts = url.pathname.split("/");
  if (parts.at(-1) === "") parts.pop();
  if (parts.length < 2 || parts.length > 4 || !index.has(parts[1]) ||
      [...url.searchParams.keys()].some(key => !["rev", "attachments", "_"].includes(key)) ||
      ["rev", "attachments", "_"].some(key => url.searchParams.getAll(key).length > 1) ||
      (url.searchParams.has("attachments") && url.searchParams.get("attachments") !== "true")) {
    respond(request, response, 404, { error: "not_found" });
    return;
  }
  const documents = index.get(parts[1]);
  if (parts.length === 2) {
    if (url.searchParams.has("rev") || url.searchParams.has("attachments")) {
      respond(request, response, 404, { error: "not_found" });
    } else {
      respond(request, response, 200, { db_name: parts[1], doc_count: documents.size });
    }
    return;
  }
  let id;
  let attachmentName;
  try {
    id = decodeURIComponent(parts[2]);
    attachmentName = parts.length === 4 ? decodeURIComponent(parts[3]) : undefined;
  } catch {
    respond(request, response, 400, { error: "bad_request" });
    return;
  }
  const document = documents.get(id);
  if (!document || (url.searchParams.has("rev") && url.searchParams.get("rev") !== document._rev)) {
    respond(request, response, 404, { error: "not_found", reason: "missing" });
    return;
  }
  if (attachmentName !== undefined) {
    const attachment = Object.hasOwn(document._attachments ?? {}, attachmentName)
      ? document._attachments[attachmentName]
      : undefined;
    if (!attachment || url.searchParams.has("attachments")) {
      respond(request, response, 404, { error: "not_found", reason: "missing" });
      return;
    }
    respond(request, response, 200, Buffer.from(attachment.data, "base64"), attachment.content_type);
    return;
  }
  if (url.searchParams.get("attachments") === "true" || !document._attachments) {
    respond(request, response, 200, document);
    return;
  }
  const attachments = Object.fromEntries(Object.entries(document._attachments).map(([name, attachment]) => {
    const { data, ...metadata } = attachment;
    return [name, { ...metadata, length: Buffer.from(data, "base64").length, stub: true }];
  }));
  respond(request, response, 200, { ...document, _attachments: attachments });
}

export async function startPublicModelServer(fixture, { port = 0, assetDirectory } = {}) {
  if (!Number.isInteger(port) || port < 0 || port > 65535) throw new Error("Invalid fixture server port");
  const index = indexFixtures(fixture);
  const assets = await loadDiagnosticAssets(assetDirectory);
  const server = createServer((request, response) => handler(index, assets, request, response));
  await new Promise((resolve, reject) => {
    server.once("error", reject);
    server.listen(port, "127.0.0.1", resolve);
  });
  return { server, origin: `http://127.0.0.1:${server.address().port}` };
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  if (process.argv.length < 3 || process.argv.length > 5 ||
      (process.argv[3] !== undefined && !/^[0-9]+$/.test(process.argv[3]))) {
    throw new Error("Usage: node public-model-server.mjs /absolute/path/to/fixture.json [port [diagnostic-assets-directory]]");
  }
  const fixture = JSON.parse(await readFile(process.argv[2], "utf8"));
  const { origin } = await startPublicModelServer(fixture, {
    port: process.argv[3] === undefined ? 0 : Number(process.argv[3]),
    assetDirectory: process.argv[4],
  });
  console.log(origin);
}
