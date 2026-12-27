// SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { readFileSync } from "node:fs";
import process from "node:process";
import { URL } from "node:url";

function fixtureData() {
  const file = process.env.MYCONTEXTS_PUBLIC_MODEL_FIXTURES;
  if (!file) throw new Error("MYCONTEXTS_PUBLIC_MODEL_FIXTURES must name a captured fixture file");
  const fixture = JSON.parse(readFileSync(file, "utf8"));
  if (fixture.format !== "mycontexts-public-model-fixtures-v1" || !fixture.models?.length) {
    throw new Error("Invalid or empty public model fixture");
  }
  return fixture;
}

export const readFixtures = () => {
  const fixture = fixtureData();
  const resources = Object.values(fixture.resources);
  return fixture.models.map(model => {
    const id = `perspectives_domains-${model.modelUri.split("#")[1]}@${model.version}.json`;
    const matches = resources.filter(document => document._id === id && document._rev === model.revision);
    if (matches.length !== 1) throw new Error(`Missing or ambiguous captured model: ${id}`);
    const { _rev, ...document } = matches[0];
    return { id, document };
  });
};

export const readManifestFixtures = () => {
  const manifests = Object.entries(fixtureData().resources)
    .filter(([url]) => new URL(url).pathname.startsWith("/cw_perspectives_domains/"))
    .map(([, document]) => ({ id: document._id, revision: document._rev }));
  if (!manifests.length) throw new Error("Missing captured manifests");
  return manifests;
};

export const putFixture = database => document => async () => {
  await database.put(document);
};

export const fixtureDatabase = () => process.env.MYCONTEXTS_PUBLIC_MODEL_DATABASE ?? "";
export const fixtureManifestDatabase = () => process.env.MYCONTEXTS_PUBLIC_MANIFEST_DATABASE ?? "";
