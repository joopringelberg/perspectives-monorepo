// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Makes backups of the installation while it is in use, in a folder that the user has chosen.

import console from "node:console";
import { closeSync, existsSync, fsyncSync, openSync, readFileSync, renameSync, rmSync, statSync, writeFileSync } from "node:fs";
import { hostname } from "node:os";
import { dirname, join } from "node:path";
import { clearInterval, setInterval } from "node:timers";
import { URL } from "node:url";
import { Worker } from "node:worker_threads";
import { BackupError, setStage, STAGE } from "./backup-file.mjs";

const MINUTE = 60_000;
const HOUR = 60 * MINUTE;
const DAY = 24 * HOUR;
const EVERY = 4 * HOUR;
const AFTER_FAILURE = 10 * MINUTE;
const TOO_OLD = 3 * DAY;
const KEEP_LATEST = 6;
const KEEP_DAYS = 14;

const age = moment => Date.now() - Date.parse(moment);

// Which backups are no longer needed: all but the latest ones and the last one of each day.
export function superseded(backups, now = Date.now()) {
  const newestFirst = [...backups].sort((a, b) => b.made.localeCompare(a.made));
  const days = new Set();
  return newestFirst.filter(({ made }, index) => {
    const day = new Date(made).toDateString();
    const lastOfDay = !days.has(day);
    days.add(day);
    return index >= KEEP_LATEST && !(lastOfDay && now - Date.parse(made) < KEEP_DAYS * DAY);
  });
}

function problemWith({ code, message }) {
  if (["ENOENT", "ENOTDIR", "EACCES", "EPERM", "EROFS", "EIO", "ENXIO"].includes(code)) return "folder";
  if (["ENOSPC", "EDQUOT"].includes(code) || /No space left/.test(message)) return "full";
  return code ?? message;
}

// Makes a change of name in this directory permanent.
export function saveDirectory(path) {
  const descriptor = openSync(path, "r");
  try {
    fsyncSync(descriptor);
  } finally {
    closeSync(descriptor);
  }
}

// Runs a task of backup-worker.mjs. Ending the thread makes the result an error.
export function startTask(task, data) {
  const worker = new Worker(new URL("./backup-worker.mjs", import.meta.url), { workerData: { ...data, task } });
  const result = new Promise((resolve, reject) => {
    worker.once("message", ({ result, error }) => {
      if (!error) return resolve(result);
      const cause = error.cause && new Error(error.cause);
      reject(error.message.startsWith("backup:") ? new BackupError(error.code, { cause }) : Object.assign(new Error(error.message, { cause }), { code: error.code }));
    });
    worker.once("error", reject);
    worker.once("exit", () => reject(new Error("The backup was interrupted")));
  });
  return { result, end: () => worker.terminate() };
}

export class Backups {
  #file;
  #copy;
  #settingsPath;
  #settings = {};
  #secret;
  #identity;
  #timer;
  #task;
  #running;
  #stopped = false;
  #lastAttempt = 0;
  // The state of the file that the last backup has; unknown when this starts.
  #backedUp;
  #started = Date.now();

  // identity has the account and the keys that go into the backup. pause is the time between looking
  // whether a backup is needed, and before doing that for the first time.
  constructor({ file, directory, identity, pause = MINUTE }) {
    this.#file = file;
    this.#identity = identity;
    this.#copy = join(directory, "backup-copy");
    this.#settingsPath = join(directory, "backup.json");
    if (existsSync(this.#settingsPath)) {
      try {
        this.#settings = JSON.parse(readFileSync(this.#settingsPath, "utf8"));
      } catch (error) {
        // The user has to choose the folder again.
        console.error("The settings of the backup are damaged:", error);
      }
    }
    this.#removeRemains();
    if (file.access === "writable") this.#timer = setInterval(() => this.#makeIfNeeded(), pause).unref();
  }

  #save(changes) {
    this.#settings = { ...this.#settings, ...changes };
    const next = `${this.#settingsPath}.next`;
    writeFileSync(next, JSON.stringify(this.#settings, undefined, 2), { mode: 0o600, flush: true });
    renameSync(next, this.#settingsPath);
  }

  // What an interrupted backup has left behind.
  #removeRemains() {
    for (const part of ["", "-wal", "-shm", ".check", ".check-wal", ".check-shm"]) rmSync(this.#copy + part, { force: true });
    const { unfinished = [] } = this.#settings;
    const remaining = unfinished.filter(path => {
      try {
        // On a disk that is not connected it has to be removed later.
        if (!existsSync(dirname(path))) return true;
        rmSync(path, { force: true });
        return false;
      } catch (error) {
        console.error("Could not remove an unfinished backup:", error.message);
        return true;
      }
    });
    if (remaining.length !== unfinished.length) this.#save({ unfinished: remaining });
  }

  // Whether the installation has moved and the file for that has been made.
  get hasFinal() {
    return this.#file.access === "retired" && this.#settings.last?.final === true;
  }

  get isSetUp() {
    return this.#settings.folder !== undefined && this.#secret !== undefined;
  }

  // What is not given stays as it is. make tells whether to start with a backup right away.
  configure({ folder, secret, make }) {
    if (this.#file.access === "readonly" || this.#file.access === "superseded") throw new Error("There are no backups of a backup");
    if (secret) this.#secret = secret;
    if (folder) this.#save({ folder, problem: undefined });
    if (make && this.#file.access === "writable") this.make().catch(() => { /* The status tells. */ });
  }

  status() {
    const { folder, last, problem } = this.#settings;
    let warning;
    if (this.#file.access === "writable" && this.#file.state === "complete") {
      const settled = problem || Date.now() - this.#started > AFTER_FAILURE;
      if (!this.isSetUp) warning = "notSetUp";
      else if (!last && problem) warning = "failed";
      else if (last && age(last.made) > TOO_OLD && settled && this.#hasChanged()) warning = "old";
    }
    return { folder, hasPassphrase: this.#secret !== undefined, last, problem, warning, busy: this.#running !== undefined };
  }

  #hasChanged() {
    return this.#file.changes !== this.#backedUp;
  }

  #makeIfNeeded() {
    const { last, problem } = this.#settings;
    if (!this.isSetUp || this.#running || this.#file.state !== "complete" || !this.#hasChanged()) return;
    // The clock can have been set back.
    const elapsed = last ? Math.abs(age(last.made)) : Infinity;
    if (problem ? Math.abs(Date.now() - this.#lastAttempt) > AFTER_FAILURE : elapsed > EVERY) this.make().catch(() => { /* The status tells. */ });
  }

  // Makes a backup of this moment and resolves when it has been verified.
  make() {
    if (this.#stopped) return Promise.reject(new Error("The PDR is stopping"));
    this.#running ??= this.#make("ordinary").finally(() => { this.#running = undefined; });
    return this.#running;
  }

  // Makes the last backup of this process, after the PDR has stopped. After one of the kind "final" the
  // installation can only go on where that is restored.
  async makeLast(kind) {
    await this.stop();
    await this.#make(kind);
  }

  async #make(kind) {
    const isLast = this.#stopped;
    try {
      if (!this.isSetUp) throw new BackupError("notSetUp");
      const { folder } = this.#settings;
      if (!statSync(folder).isDirectory()) throw new BackupError("folder");
      this.#lastAttempt = Date.now();
      this.#removeRemains();
      const changes = this.#file.changes;
      const now = new Date();
      const made = now.toISOString();
      const device = hostname().split(".")[0];
      const two = number => String(number).padStart(2, "0");
      const day = [now.getFullYear(), two(now.getMonth() + 1), two(now.getDate())].join("-");
      const time = [two(now.getHours()), two(now.getMinutes()), two(now.getSeconds())].join(".");
      const name = `MyContexts ${device.replaceAll(/[/:\\]/g, "-")} ${day} ${time}${kind === "final" ? " (move)" : ""}.mycontexts-backup`;
      const target = join(folder, name);
      const unfinished = `${target}.partial`;
      this.#save({ unfinished: [...this.#settings.unfinished ?? [], unfinished] });
      this.#file.copyTo(this.#copy);
      const { account, bundle } = this.#identity;
      this.#task = startTask("make", { copy: this.#copy, target: unfinished, secret: this.#secret, kind, made, device, account, keys: bundle });
      await this.#task.result;
      // From here on this installation can never be used again, whatever happens to the file.
      if (kind === "final") this.#file.setAccess("retired", made);
      await setStage(unfinished, STAGE.usable);
      renameSync(unfinished, target);
      saveDirectory(folder);
      this.#backedUp = changes;
      const backup = { name, made, final: kind === "final" };
      const others = this.#settings.backups ?? [];
      this.#save({ last: backup, problem: undefined, unfinished: this.#settings.unfinished.filter(path => path !== unfinished), backups: kind === "final" ? others : [backup, ...others] });
      this.#removeSuperseded(folder);
    } catch (error) {
      if (this.#stopped && !isLast) throw error;
      console.error("The backup failed:", error);
      this.#removeRemains();
      this.#save({ problem: { code: problemWith(error), when: new Date().toISOString() } });
      throw error;
    } finally {
      this.#task = undefined;
    }
  }

  #removeSuperseded(folder) {
    const old = new Set(superseded(this.#settings.backups));
    for (const { name } of old) {
      try {
        rmSync(join(folder, name), { force: true });
      } catch (error) {
        console.error("Could not remove an old backup:", error.message);
        return;
      }
    }
    this.#save({ backups: this.#settings.backups.filter(backup => !old.has(backup)) });
  }

  // Gives up a backup that is being made.
  async stop() {
    this.#stopped = true;
    clearInterval(this.#timer);
    await this.#task?.end();
    await this.#running?.catch(() => {});
    this.#removeRemains();
  }

  cancelMove() {
    this.#removeRemains();
    this.#save({ problem: undefined });
  }

  // The next installation here needs settings of its own.
  forget() {
    rmSync(this.#settingsPath, { force: true });
  }
}
