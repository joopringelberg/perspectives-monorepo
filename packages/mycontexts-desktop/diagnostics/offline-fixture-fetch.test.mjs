import assert from "node:assert/strict";
import { once } from "node:events";
import { createServer } from "node:http";
import test from "node:test";
import { createOfflineFixtureFetch } from "./offline-fixture-fetch.mjs";

const { fetch } = globalThis;

test("rewrites public repository reads to loopback without forwarding credentials or redirects", async () => {
  const requests = [];
  const fixtureFetch = createOfflineFixtureFetch("http://127.0.0.1:12345", async (...args) => {
    requests.push(args);
    return "fixture";
  });
  const result = await fixtureFetch("https://perspectives.domains/models_perspectives_domains/doc?rev=1-x", {
    headers: { authorization: "synthetic-secret" },
    credentials: "include",
    redirect: "follow",
  });
  assert.equal(result, "fixture");
  assert.equal(requests[0][0], "http://127.0.0.1:12345/models_perspectives_domains/doc?rev=1-x");
  assert.equal(requests[0][1].method, "GET");
  assert.equal(requests[0][1].credentials, "omit");
  assert.equal(requests[0][1].redirect, "error");
  assert.equal(requests[0][1].headers, undefined);
});

test("denies writes and unrelated destinations without making a network request", async () => {
  let requests = 0;
  const fixtureFetch = createOfflineFixtureFetch("http://127.0.0.1:12345", () => { requests++; });
  for (const [url, init] of [
    ["https://perspectives.domains/models_perspectives_domains/doc", { method: "PUT" }],
    ["https://perspectives.domains/private/doc", {}],
    ["https://other.example/models_perspectives_domains/doc", {}],
    ["http://127.0.0.1:12345/models_perspectives_domains/doc", {}],
    ["https://perspectives.domains.evil.example/models_perspectives_domains/doc", {}],
  ]) {
    await assert.rejects(fixtureFetch(url, init), /Offline fixture request denied/);
  }
  assert.equal(requests, 0);
});

test("requires a loopback server origin with an explicit port", () => {
  for (const origin of [
    "https://127.0.0.1:12345",
    "http://localhost:12345",
    "http://127.0.0.1",
    "http://127.0.0.1:12345/path",
    "http://127.0.0.1:12345?other",
  ]) {
    assert.throws(() => createOfflineFixtureFetch(origin), /loopback origin/);
  }
});

test("does not follow a fixture server redirect", async (t) => {
  let followed = 0;
  const destination = createServer((_request, response) => {
    followed++;
    response.end();
  });
  destination.listen(0, "127.0.0.1");
  await once(destination, "listening");
  t.after(() => destination.close());
  const redirect = createServer((_request, response) => {
    response.writeHead(302, { location: `http://127.0.0.1:${destination.address().port}/` });
    response.end();
  });
  redirect.listen(0, "127.0.0.1");
  await once(redirect, "listening");
  t.after(() => redirect.close());
  const fixtureFetch = createOfflineFixtureFetch(`http://127.0.0.1:${redirect.address().port}`, fetch);
  await assert.rejects(fixtureFetch("https://perspectives.domains/models_perspectives_domains/doc"));
  assert.equal(followed, 0);
});
