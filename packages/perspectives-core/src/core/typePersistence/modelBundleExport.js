// SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { strToU8, zipSync } from "fflate";

export const archiveBundle = document => attachments => async () => {
  const canonical = value => {
    if (Array.isArray(value)) return value.map(canonical);
    if (value && typeof value === "object") {
      return Object.fromEntries(Object.keys(value).sort().map(key => [key, canonical(value[key])]));
    }
    return value;
  };
  const files = { "document.json": strToU8(JSON.stringify(canonical(JSON.parse(document)))) };
  const index = [];
  let number = 0;
  for (const [name, attachment] of Object.entries(attachments).sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0)) {
    const path = `attachments/${number++}-${encodeURIComponent(name)}`;
    const body = attachment.body;
    let bytes;
    if (body instanceof Uint8Array) bytes = body;
    else if (body instanceof ArrayBuffer) bytes = new Uint8Array(body);
    else if (typeof body?.arrayBuffer === "function") bytes = new Uint8Array(await body.arrayBuffer());
    else throw new Error(`Unsupported attachment body: ${name}`);
    files[path] = bytes;
    index.push({ name, path, contentType: attachment.contentType });
  }
  files["attachments.json"] = strToU8(JSON.stringify(index, null, 2));
  return zipSync(files, { mtime: new Date(1980, 0, 1) });
};
