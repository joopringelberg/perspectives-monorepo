// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Makes or opens one backup in a thread of its own, so that the PDR can go on meanwhile.

import { rmSync } from "node:fs";
import { DatabaseSync } from "node:sqlite";
import { parentPort, workerData } from "node:worker_threads";
import { BackupError, readBackup, writeBackup } from "./backup-file.mjs";
import { InstallationFile } from "./installation-file.mjs";

// Turns an installation file with its log into a single file.
function join(path) {
  const db = new DatabaseSync(path);
  try {
    db.exec("PRAGMA journal_mode = DELETE");
  } finally {
    db.close();
  }
}

function remove(path) {
  for (const part of ["", "-wal", "-shm"]) rmSync(path + part, { force: true });
}

// Opening an installation file checks all of it.
function check(path, prepare = () => {}) {
  let file;
  try {
    file = InstallationFile.open(path);
    if (file.state !== "complete") throw new Error("The installation was never completed");
    prepare(file);
  } catch (error) {
    throw new BackupError(error.newer ? "newer" : "damaged", { cause: error });
  } finally {
    file?.close();
  }
}

// copy is a copy of the installation. The backup is only as good as what can be restored from it, so it
// is restored to prove that. Nobody but the caller knows about target until this has succeeded.
async function make({ copy, target, secret, ...details }) {
  const restored = `${copy}.check`;
  try {
    join(copy);
    const written = await writeBackup({ source: copy, target, secret, ...details });
    const { hash } = await readBackup({ source: target, target: restored, secret });
    if (hash !== written) throw new BackupError("damaged");
    check(restored);
  } catch (error) {
    remove(target);
    throw error;
  } finally {
    remove(copy);
    remove(restored);
  }
}

async function restore({ source, target, passphrase }) {
  remove(target);
  try {
    const result = await readBackup({ source, target, passphrase });
    // Only what the last state was can go on; anything else has been overtaken by later messages.
    const access = result.kind === "final" && !result.used ? "writable" : "readonly";
    check(target, file => file.setRestoredAccess(access, access === "readonly" ? result.made : null));
    return { ...result, access };
  } catch (error) {
    remove(target);
    throw error;
  }
}

const task = { make, restore }[workerData.task];
task(workerData).then(
  result => parentPort.postMessage({ result }),
  error => parentPort.postMessage({ error: { message: error.message, code: error.code, cause: String(error.cause ?? "") } }),
);
