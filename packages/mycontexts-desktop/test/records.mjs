// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Reads what an installation has recorded, directly from its file. The application must have quit.

import { Buffer } from "node:buffer";
import { DatabaseSync } from "node:sqlite";

// The documents in the database whose name ends in this way.
function documents(db, name) {
  const found = new Map();
  const rows = db.prepare(`
    SELECT key, value FROM entries JOIN databases ON databases.id = entries.db
    WHERE databases.name LIKE '%' || ? ORDER BY entries.key`).all(name);
  for (const { key, value } of rows) {
    // Later revisions of a document come later.
    if (!Buffer.from(key).toString().includes("by-sequence")) continue;
    const content = JSON.parse(Buffer.from(value).toString());
    if (content._deleted) found.delete(content._id);
    else found.set(content._id, content);
  }
  return found;
}

export function records(path) {
  const db = new DatabaseSync(path, { readOnly: true });
  try {
    const deltas = [...documents(db, "_deltastore").values()].map(({ resourceKey, resourceVersion, author, deltaId, deltaType, signedDelta }) => {
      const { causal, roleInstance, filled, property, id } = JSON.parse(signedDelta.encryptedDelta);
      // Each role has counters of its own.
      const count = causal && [roleInstance ?? filled ?? (property && id), causal.dot.actor, causal.dot.counter].join(" ");
      return { resourceKey, resourceVersion, author, deltaId, deltaType, count };
    });
    // What has been sent to others.
    const shared = new Set([...documents(db, "_peerdelivery").keys()].map(id => JSON.parse(id)[1]));
    return { deltas, shared, pending: [...documents(db, "_pendingtransactions").values()] };
  } finally {
    db.close();
  }
}
