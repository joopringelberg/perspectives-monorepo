import { Buffer } from "node:buffer";
import { URL } from "node:url";
import { isDeepStrictEqual } from "node:util";

const origin = "https://perspectives.domains";
const modelPattern = /^model:\/\/perspectives\.domains#([A-Za-z0-9_-]+)(?:@([0-9]+(?:\.[0-9]+){1,2}))?$/;
const versionPattern = /^[0-9]+(?:\.[0-9]+){1,2}$/;
const requiredAttachments = [
  "stableIdMapping.json",
  "storedQueries.json",
  "modelDependencies.json",
  "translationtable.json",
];

function documentUrl(database, id, includeAttachments = false) {
  const url = new URL(`/${database}/${encodeURIComponent(id)}`, origin);
  if (includeAttachments) url.searchParams.set("attachments", "true");
  return url.href;
}
function requireDocument(document, id) {
  if (!document || document._id !== id || typeof document._rev !== "string" || !document._rev) {
    throw new Error(`Missing or invalid revisioned document: ${id}`);
  }
}

function attachmentJson(document, name) {
  const attachment = document._attachments?.[name];
  if (!attachment || typeof attachment.data !== "string" || typeof attachment.content_type !== "string") {
    throw new Error(`Missing inline attachment ${name} in ${document._id}`);
  }
  const bytes = Buffer.from(attachment.data, "base64");
  if (bytes.toString("base64") !== attachment.data) {
    throw new Error(`Invalid base64 attachment ${name} in ${document._id}`);
  }
  try {
    return JSON.parse(bytes.toString("utf8"));
  } catch {
    throw new Error(`Invalid JSON attachment ${name} in ${document._id}`);
  }
}

function inspectModel(document, id, modelUri) {
  requireDocument(document, id);
  if (document.id !== modelUri || typeof document.namespace !== "string" ||
      !document.namespace.startsWith("model://perspectives.domains#")) {
    throw new Error(`Unexpected model identity in ${id}`);
  }
  const attachments = Object.fromEntries(requiredAttachments.map(name => [name, attachmentJson(document, name)]));
  if (attachments["stableIdMapping.json"]?.modelIdentifier !== modelUri) {
    throw new Error(`Stable mapping belongs to another model: ${id}`);
  }
  if (!Array.isArray(attachments["storedQueries.json"])) {
    throw new Error(`Invalid stored queries: ${id}`);
  }
  const dependencies = document.modelDependencies ?? null;
  const savedDependencies = attachments["modelDependencies.json"];
  if (!isDeepStrictEqual(savedDependencies, dependencies) &&
      !(dependencies === null && Array.isArray(savedDependencies) && savedDependencies.length === 0)) {
    throw new Error(`Model dependency attachment does not match: ${id}`);
  }
  if (!attachments["translationtable.json"] || typeof attachments["translationtable.json"] !== "object" ||
      Array.isArray(attachments["translationtable.json"])) {
    throw new Error(`Invalid translation table: ${id}`);
  }
  if (!Array.isArray(document.referredModels) ||
      (dependencies !== null && !Array.isArray(dependencies))) {
    throw new Error(`Invalid model dependencies: ${id}`);
  }
  for (const [name, attachment] of Object.entries(document._attachments ?? {})) {
    if (typeof attachment.data !== "string" || typeof attachment.content_type !== "string" ||
        Buffer.from(attachment.data, "base64").toString("base64") !== attachment.data) {
      throw new Error(`Missing or invalid inline attachment ${name} in ${id}`);
    }
  }
  return [...document.referredModels, ...(dependencies ?? []).map(item => item.modelId)];
}

export async function collectPublicModels({ roots, versionProperty, fetchDocument }) {
  if (!Array.isArray(roots) || roots.length === 0 || typeof versionProperty !== "string" || !versionProperty) {
    throw new Error("Bootstrap model roots and the runtime version property are required");
  }
  const resources = {};
  const models = [];
  const pending = [...roots];
  const processed = new Set();
  const read = async (url) => {
    if (!Object.hasOwn(resources, url)) resources[url] = await fetchDocument(url);
    return resources[url];
  };
  while (pending.length) {
    const requested = pending.shift();
    if (typeof requested !== "string") throw new Error("A model dependency is not a URI");
    const match = modelPattern.exec(requested);
    if (!match) throw new Error(`Unsupported model URI: ${requested}`);
    if (processed.has(requested)) continue;
    if (processed.size >= 100) throw new Error("Bootstrap model limit exceeded");
    processed.add(requested);

    const baseUri = `model://perspectives.domains#${match[1]}`;
    const prefix = `perspectives_domains-${match[1]}`;
    const manifestId = `${prefix}$External`;
    const manifest = await read(documentUrl("cw_perspectives_domains", manifestId));
    requireDocument(manifest, manifestId);
    const installedVersion = manifest.properties?.[versionProperty]?.[0];
    if (typeof installedVersion !== "string" || !versionPattern.test(installedVersion)) {
      throw new Error(`Missing or invalid installation version: ${manifestId}`);
    }
    const versionedManifestId = `${prefix}@${installedVersion}$External`;
    const versionedManifest = await read(documentUrl("cw_perspectives_domains", versionedManifestId));
    requireDocument(versionedManifest, versionedManifestId);

    const version = match[2] ?? installedVersion;
    if (models.some(model => model.modelUri === baseUri && model.version === version)) continue;
    const documentId = `${prefix}@${version}.json`;
    const model = await read(documentUrl("models_perspectives_domains", documentId, true));
    const dependencies = inspectModel(model, documentId, baseUri);
    pending.push(...dependencies);
    models.push({ requested, modelUri: baseUri, version, revision: model._rev });
  }
  return { format: "mycontexts-public-model-fixtures-v1", models, resources };
}
