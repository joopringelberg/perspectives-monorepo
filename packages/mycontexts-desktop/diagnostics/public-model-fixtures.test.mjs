import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import test from "node:test";
import { URL } from "node:url";
import { collectPublicModels } from "./public-model-fixtures.mjs";

const versionProperty = "model://test#version";
const uri = (name) => `model://perspectives.domains#${name}`;
const attachment = (data) => ({ content_type: "application/json", data: Buffer.from(JSON.stringify(data)).toString("base64") });

function fixtureServer(graph) {
  const requests = [];
  return {
    requests,
    fetchDocument: async (url) => {
      requests.push(url);
      const { pathname, searchParams, origin } = new URL(url);
      assert.equal(origin, "https://perspectives.domains");
      const id = decodeURIComponent(pathname.split("/").at(-1));
      const match = /^perspectives_domains-([A-Za-z0-9_-]+)(?:@([0-9.]+))?(\.json|\$External)$/.exec(id);
      if (!match || !Object.hasOwn(graph, match[1])) throw new Error(`Unknown fixture: ${id}`);
      const [name, version, kind] = match.slice(1);
      const revision = "1-synthetic";
      if (kind === "$External") return {
        _id: id,
        _rev: revision,
        properties: { [versionProperty]: ["1.0"] },
      };
      assert.equal(searchParams.get("attachments"), "true");
      const dependencies = graph[name].map(modelId => ({ modelId }));
      return {
        _id: id,
        _rev: revision,
        id: uri(name),
        namespace: `model://perspectives.domains#${name}`,
        referredModels: graph[name],
        modelDependencies: dependencies,
        _attachments: {
          "stableIdMapping.json": attachment({ modelIdentifier: uri(name) }),
          "storedQueries.json": attachment([]),
          "modelDependencies.json": attachment(dependencies),
          "translationtable.json": attachment({}),
        },
        version,
      };
    },
  };
}

test("collects each public model once, including equivalent versioned references and cycles", async () => {
  const server = fixtureServer({ A: [uri("B")], B: [uri("A")] });
  const result = await collectPublicModels({ roots: [uri("A"), `${uri("A")}@1.0`], versionProperty, ...server });
  assert.deepEqual(result.models.map(model => model.modelUri), [uri("A"), uri("B")]);
  assert.equal(server.requests.length, 6);
  assert.equal(Object.keys(result.resources).length, 6);
  assert.ok(result.models.every(model => model.revision === "1-synthetic"));
});

test("uses an explicitly requested model version while retaining its current manifest", async () => {
  const server = fixtureServer({ A: [] });
  const result = await collectPublicModels({ roots: [`${uri("A")}@2.0`], versionProperty, ...server });
  assert.equal(result.models[0].version, "2.0");
  assert.ok(server.requests.some(url => url.includes("%401.0%24External")));
  assert.ok(server.requests.some(url => url.includes("%402.0.json")));
});

test("rejects foreign authorities before requesting them", async () => {
  const server = fixtureServer({ A: ["model://other.example#private"] });
  await assert.rejects(collectPublicModels({ roots: [uri("A")], versionProperty, ...server }), /Unsupported model URI/);
  assert.ok(server.requests.every(url => url.startsWith("https://perspectives.domains/")));
});

for (const [description, modify, error] of [
  ["missing attachment", document => { delete document._attachments["stableIdMapping.json"]; }, /Missing inline attachment/],
  ["invalid base64", document => { document._attachments["stableIdMapping.json"].data = "bad!"; }, /Invalid base64/],
  ["mismatched mapping", document => { document._attachments["stableIdMapping.json"] = attachment({ modelIdentifier: uri("B") }); }, /Stable mapping belongs/],
  ["mismatched dependencies", document => { document.modelDependencies = [{ modelId: uri("B") }]; }, /dependency attachment does not match/],
  ["missing revision", document => { delete document._rev; }, /Missing or invalid revisioned document/],
]) {
  test(`rejects a bundle with ${description}`, async () => {
    const server = fixtureServer({ A: [] });
    const original = server.fetchDocument;
    server.fetchDocument = async (url) => {
      const document = await original(url);
      if (url.includes("/models_perspectives_domains/")) modify(document);
      return document;
    };
    await assert.rejects(collectPublicModels({ roots: [uri("A")], versionProperty, ...server }), error);
  });
}

test("propagates document-fetch failures", async () => {
  await assert.rejects(
    collectPublicModels({ roots: [uri("A")], versionProperty, fetchDocument: async () => { throw new Error("unavailable"); } }),
    /unavailable/,
  );
});
