import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { once } from "node:events";
import { mkdtemp, mkdir, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { createOfflineFixtureFetch } from "./offline-fixture-fetch.mjs";
import { startPublicModelServer } from "./public-model-server.mjs";

const { fetch, structuredClone } = globalThis;
const id = "perspectives_domains-test@1.0.json";
const attachment = "stableIdMapping.json";
const revision = "2-synthetic";
const contents = '{"modelIdentifier":"model://perspectives.domains#test"}';
const fixture = {
  format: "mycontexts-public-model-fixtures-v1",
  resources: {
    [`https://perspectives.domains/models_perspectives_domains/${encodeURIComponent(id)}?attachments=true`]: {
      _id: id,
      _rev: revision,
      _attachments: { [attachment]: { content_type: "application/json", data: Buffer.from(contents).toString("base64") } },
    },
    "https://perspectives.domains/cw_perspectives_domains/test%24External": {
      _id: "test$External",
      _rev: "1-synthetic",
    },
  },
};

test("serves only captured revisions, including document stubs and attachment bytes", async (t) => {
  const { server, origin } = await startPublicModelServer(fixture);
  t.after(async () => { server.close(); await once(server, "close"); });
  const database = `${origin}/models_perspectives_domains`;
  const document = `${database}/${encodeURIComponent(id)}`;

  assert.deepEqual(await (await fetch(`${origin}/_fixture_index`)).json(), {
    models: [{ id, revision }],
    manifests: [{ id: "test$External", revision: "1-synthetic" }],
  });
  assert.equal((await fetch(`${origin}/_fixture_index?other=true`)).status, 404);
  assert.deepEqual(await (await fetch(database)).json(), { db_name: "models_perspectives_domains", doc_count: 1 });
  const stub = await (await fetch(document)).json();
  assert.equal(stub._rev, revision);
  assert.deepEqual(stub._attachments[attachment], { content_type: "application/json", length: Buffer.byteLength(contents), stub: true });
  const inline = await (await fetch(`${document}?attachments=true&rev=${revision}`)).json();
  assert.equal(Buffer.from(inline._attachments[attachment].data, "base64").toString(), contents);
  const response = await fetch(`${document}/${attachment}?rev=${revision}`);
  assert.equal(response.headers.get("content-type"), "application/json");
  assert.equal(response.headers.get("access-control-allow-origin"), "*");
  assert.equal(await response.text(), contents);
  assert.equal((await fetch(document, { method: "HEAD" })).status, 200);
  assert.equal((await fetch(`${document}?rev=1-old`)).status, 404);
  assert.equal((await fetch(`${document}/missing`)).status, 404);
  assert.equal((await fetch(`${document}/constructor`)).status, 404);
  assert.equal((await fetch(`${document}?rev=${revision}&rev=1-old`)).status, 404);
  assert.equal((await fetch(`${origin}/other/database`)).status, 404);
  assert.equal((await fetch(`${database}/_all_docs`)).status, 404);
  assert.equal((await fetch(`${document}?open_revs=all`)).status, 404);
  assert.equal((await fetch(document, { method: "PUT", body: "{}" })).status, 405);
  const fixtureFetch = createOfflineFixtureFetch(origin);
  const routed = await fixtureFetch(`https://perspectives.domains/models_perspectives_domains/${encodeURIComponent(id)}`);
  assert.equal((await routed.json())._rev, revision);
});

test("rejects foreign, duplicate, malformed and empty fixture input before listening", async () => {
  await assert.rejects(startPublicModelServer(fixture, { port: 65536 }), /Invalid fixture server port/);
  await assert.rejects(startPublicModelServer({ ...fixture, resources: {} }), /Empty/);
  await assert.rejects(startPublicModelServer({
    ...fixture,
    resources: { "https://other.example/models_perspectives_domains/a": { _id: "a", _rev: "1-x" } },
  }), /Unsupported fixture URL/);
  await assert.rejects(startPublicModelServer({
    ...fixture,
    resources: { "https://user@perspectives.domains/models_perspectives_domains/a": { _id: "a", _rev: "1-x" } },
  }), /Unsupported fixture URL/);
  const resources = { ...fixture.resources };
  resources[`https://perspectives.domains/models_perspectives_domains/${encodeURIComponent(id)}`] = resources[Object.keys(resources)[0]];
  await assert.rejects(startPublicModelServer({ ...fixture, resources }), /duplicate/);
  const document = structuredClone(fixture.resources[Object.keys(fixture.resources)[0]]);
  document._attachments[attachment].data = "bad!";
  await assert.rejects(startPublicModelServer({ ...fixture, resources: {
    [Object.keys(fixture.resources)[0]]: document,
  } }), /Invalid attachment/);
});

test("refuses to start when the selected port is already in use", async (t) => {
  const { server } = await startPublicModelServer(fixture);
  t.after(() => server.close());
  await assert.rejects(startPublicModelServer(fixture, { port: server.address().port }), { code: "EADDRINUSE" });
});

test("optionally serves only the fixed diagnostic HTML and JavaScript assets", async (t) => {
  const directory = await mkdtemp(join(tmpdir(), "mycontexts-fixture-assets-"));
  t.after(() => rm(directory, { recursive: true }));
  await mkdir(join(directory, "probe"));
  await mkdir(join(directory, "assets"));
  await writeFile(join(directory, "probe", "fixture.html"), "<h1>diagnostic</h1>");
  await writeFile(join(directory, "assets", "worker.js"), "export {};");
  await writeFile(join(directory, "assets", "private.txt"), "not exposed");
  await symlink(join(directory, "assets", "private.txt"), join(directory, "assets", "link.js"));
  const { server, origin } = await startPublicModelServer(fixture, { assetDirectory: directory });
  t.after(() => server.close());
  const html = await fetch(`${origin}/probe/fixture.html`);
  assert.equal(html.headers.get("content-type"), "text/html; charset=utf-8");
  assert.equal(await html.text(), "<h1>diagnostic</h1>");
  assert.equal((await fetch(`${origin}/assets/worker.js`)).headers.get("content-type"), "text/javascript; charset=utf-8");
  assert.equal((await fetch(`${origin}/assets/private.txt`)).status, 404);
  assert.equal((await fetch(`${origin}/assets/link.js`)).status, 404);
  assert.equal((await fetch(`${origin}/probe/fixture.html?unexpected=true`)).status, 404);
});
