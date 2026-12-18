// SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { strFromU8, unzipSync } from "fflate";

export const inspectArchive = archive => () => {
  const entries = unzipSync(archive);
  const index = JSON.parse(strFromU8(entries["attachments.json"]));
  const translation = index.find(item => item.name === "translationtable.json");
  const binary = index.find(item => item.name === "binary.dat");
  return {
    document: strFromU8(entries["document.json"]),
    names: index.map(item => item.name),
    translation: translation ? strFromU8(entries[translation.path]) : "",
    binary: binary ? Array.from(entries[binary.path]) : [],
    binaryType: binary ? binary.contentType : ""
  };
};

export const binaryData = () => Uint8Array.of(0, 255, 13, 128);
