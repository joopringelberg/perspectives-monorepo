// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Makes an installation file from what a browser has put in its backup; see moveFile.ts of mycontexts.
//
// That is a row of records. Each has a length (4 bytes) and JSON, and after a document the contents of its
// attachments. The first record is { values, databases }: the settings and the names of all databases. Then
// comes a record { database, document, attachments } for each current revision of each document, with its
// history, and at last { counts }: how many there are in each database.

import { Buffer } from "node:buffer";
import { createHash } from "node:crypto";
import { InstallationFile } from "./installation-file.mjs";
import { holdsKeyMaterial, identityKey } from "./key-values.mjs";
import { createDatabaseFactory } from "./pouch-storage.mjs";

const TOGETHER = 100;
const ENOUGH = 16 * 1024 * 1024;

const expect = (condition, problem) => { if (!condition) throw new Error(`The documents of the browser are not complete: ${problem}`); };

// Gives the next so many bytes of what arrives in chunks of any size.
function createReader(source) {
  const chunks = source[Symbol.asyncIterator]();
  let rest = Buffer.alloc(0);
  return {
    async read(length) {
      const parts = [];
      let missing = length;
      for (;;) {
        const part = rest.subarray(0, missing);
        parts.push(part);
        rest = rest.subarray(part.length);
        missing -= part.length;
        if (missing === 0) return Buffer.concat(parts);
        const { done, value } = await chunks.next();
        expect(!done, "the end is missing");
        rest = value;
      }
    },
    async isAtEnd() {
      while (rest.length === 0) {
        const { done, value } = await chunks.next();
        if (done) return true;
        rest = value;
      }
      return false;
    },
  };
}

async function readRecord(reader) {
  return JSON.parse(await reader.read((await reader.read(4)).readUInt32BE(0)));
}

async function readDocument(reader, { document, attachments }) {
  if (attachments.length === 0) return document;
  const files = {};
  for (const { name, details, length } of attachments) {
    const data = await reader.read(length);
    expect(details.digest === `md5-${createHash("md5").update(data).digest("base64")}`, `an attachment of ${document._id}`);
    files[name] = { content_type: details.content_type, revpos: details.revpos, data };
  }
  return { ...document, _attachments: files };
}

// source gives the records. The file is complete when this returns the account of the installation.
export async function importDocuments(source, path) {
  const reader = createReader(source);
  const file = InstallationFile.create(path);
  try {
    // All of it becomes permanent at once.
    file.groupWrites();
    const open = createDatabaseFactory(file);
    const { values, databases: names } = await readRecord(reader);
    const databases = new Map(names.map(name => [name, { database: open(name), waiting: [], size: 0 }]));
    for (const { database } of databases.values()) await database.info();

    async function write(entry) {
      // The documents keep their revisions, as in replication. Only failures are returned.
      const [failure] = await entry.database.bulkDocs(entry.waiting, { new_edits: false });
      if (failure) throw new Error(`A document of the browser cannot be stored: ${failure.message ?? failure.name}`);
      Object.assign(entry, { waiting: [], size: 0 });
    }
    let record;
    while (!(record = await readRecord(reader)).counts) {
      const entry = databases.get(record.database);
      expect(entry, "an unknown database");
      entry.waiting.push(await readDocument(reader, record));
      entry.size += record.attachments.reduce((size, { length }) => size + length, 0);
      if (entry.waiting.length >= TOGETHER || entry.size > ENOUGH) await write(entry);
    }
    expect(await reader.isAtEnd(), "there is more after the end");
    for (const [name, entry] of databases) {
      await write(entry);
      const { results } = await entry.database.changes({ style: "all_docs" });
      const count = results.reduce((sum, { changes }) => sum + changes.length, 0);
      expect(count === record.counts[name], `${count} of ${record.counts[name]} documents in ${name}`);
      await entry.database.close();
    }

    expect(values.installationComplete === true, "it was not a finished installation");
    for (const [key, value] of Object.entries(values)) {
      if (identityKey(key) || holdsKeyMaterial(value)) throw new Error("Identity keys are not stored in the installation file");
    }
    file.markComplete(values);
    return values.perspectivesUserId;
  } finally {
    file.close();
  }
}
