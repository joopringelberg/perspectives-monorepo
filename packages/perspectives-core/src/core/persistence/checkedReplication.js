// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// PouchDB advances replication checkpoints even when individual documents are denied.
export function replicateWithoutCheckpoint(source, target) {
  const replication = target.replicate.from(source, { live: false, checkpoint: false });
  const operation = Promise.resolve(replication).then(result => {
    if (result?.ok !== true || result.status !== "complete" ||
        result.doc_write_failures !== 0 || !Array.isArray(result.errors) || result.errors.length !== 0) {
      throw new Error("Replication did not copy every document");
    }
  });
  operation.cancel = () => {
    replication.cancel();
    return Promise.resolve(replication).then(() => undefined, () => undefined);
  };
  return operation;
}
