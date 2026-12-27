// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import PouchDB from "pouchdb-core";

export function temporarySnapshot(onError, onSuccess) {
  mkdtemp(join(tmpdir(), "pdr-snapshot-recovery-test-")).then(directory => {
    onSuccess({
      directory,
      cleanup: (failure, success) => {
        rm(directory, { recursive: true }).then(success, failure);
        return (_error, _cancelError, cancelSuccess) => cancelSuccess();
      },
    });
  }, onError);
  return (_error, _cancelError, cancelSuccess) => cancelSuccess();
}

export function writeTestAttachment(systemIdentifier) {
  return (onError, onSuccess) => {
    const db = new PouchDB(`${systemIdentifier}_models`, { adapter: "memory" });
    db.get("marker")
      .then(doc => db.putAttachment("marker", "synthetic.txt", doc._rev, Buffer.from("synthetic bytes"), "text/plain"))
      .finally(() => db.close())
      .then(onSuccess, onError);
    return (_error, _cancelError, cancelSuccess) => cancelSuccess();
  };
}

export function readTestAttachment(systemIdentifier) {
  return (onError, onSuccess) => {
    const db = new PouchDB(`${systemIdentifier}_models`, { adapter: "memory" });
    db.getAttachment("marker", "synthetic.txt")
      .then(data => data.toString())
      .finally(() => db.close())
      .then(onSuccess, onError);
    return (_error, _cancelError, cancelSuccess) => cancelSuccess();
  };
}

export function removeTestSnapshotStore(directory) {
  return systemIdentifier => (onError, onSuccess) => {
    if (!/^[a-zA-Z0-9_-]+$/.test(systemIdentifier)) {
      onError(new Error("Invalid synthetic system identifier"));
      return (_error, _cancelError, cancelSuccess) => cancelSuccess();
    }
    rm(join(directory, `${systemIdentifier}_causal.json`)).then(onSuccess, onError);
    return (_error, _cancelError, cancelSuccess) => cancelSuccess();
  };
}

export function makeLegacyTestSnapshot(directory) {
  return systemIdentifier => (onError, onSuccess) => {
    if (!/^[a-zA-Z0-9_-]+$/.test(systemIdentifier)) {
      onError(new Error("Invalid synthetic system identifier"));
      return (_error, _cancelError, cancelSuccess) => cancelSuccess();
    }
    Promise.all(["_pendingtransactions", "_peerdelivery", "_causal", "_quarantinedtransactions"]
      .map(suffix => rm(join(directory, `${systemIdentifier}${suffix}.json`))))
      .then(() => writeFile(join(directory, "snapshot.complete"), "done"))
      .then(onSuccess, onError);
    return (_error, _cancelError, cancelSuccess) => cancelSuccess();
  };
}
