// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// One SQLite file holds a complete installation: every PDR database and the key-value data.
// A copy of that file therefore captures all of them at a single moment.

import { Buffer } from "node:buffer";
import { execFileSync } from "node:child_process";
import { closeSync, constants, existsSync, fchmodSync, lstatSync, openSync, unlinkSync } from "node:fs";
import { isAbsolute } from "node:path";
import process from "node:process";
import { DatabaseSync } from "node:sqlite";

/* global __PDRVersion__ -- filled in by rollup, as in the PDR */

const APPLICATION_ID = 0x4d594358; // "MYCX"
// Unknown in tests that do not use the built host.
const pdrVersion = () => typeof __PDRVersion__ === "undefined" ? undefined : __PDRVersion__;
// The PDR records here which version has upgraded the data.
const DATA_VERSION = "CurrentPDRVersion";
export const SCHEMA_VERSION = 4;
// access tells what may be done with this copy of the installation, since accessSince:
//   writable: everything. readonly: this is an earlier state, opened from a backup; it never changes.
//   retiring: the last backup is being made, to move to another computer; the PDR no longer runs.
//   retired: the installation has moved; it can never be used here again.
//   recovering: the user goes on with this backup, but first it has to learn what happened after it was made.
//   superseded: the user has gone on with a backup of this installation elsewhere. It never changes any more.
const accessIn = (...values) => `
  access TEXT NOT NULL DEFAULT 'writable' CHECK (access IN (${values.map(value => `'${value}'`).join(", ")}))`;
const FIRST_ACCESS = accessIn("writable", "readonly", "retiring", "retired");
const ACCESS = accessIn("writable", "readonly", "retiring", "retired", "recovering", "superseded");
const ACCESS_SINCE = "accessSince TEXT";
const INSTALLATION = `(id INTEGER PRIMARY KEY CHECK (id = 1), state TEXT NOT NULL CHECK (state IN ('installing', 'complete')), clean INTEGER NOT NULL DEFAULT 1, ${ACCESS}, ${ACCESS_SINCE})`;
const SCHEMA = `
  CREATE TABLE installation ${INSTALLATION};
  INSERT INTO installation (id, state) VALUES (1, 'installing');
  CREATE TABLE databases (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL UNIQUE, required INTEGER NOT NULL DEFAULT 0);
  CREATE TABLE entries (id INTEGER PRIMARY KEY, db INTEGER NOT NULL REFERENCES databases (id), key BLOB NOT NULL, value BLOB NOT NULL, UNIQUE (db, key));
  CREATE TABLE keyval (key TEXT PRIMARY KEY, value TEXT NOT NULL);
`;
// UPGRADES[n] brings a file of version n to version n + 1.
const UPGRADES = {
  1: "ALTER TABLE installation ADD COLUMN clean INTEGER NOT NULL DEFAULT 1;",
  2: `ALTER TABLE installation ADD COLUMN ${FIRST_ACCESS}; ALTER TABLE installation ADD COLUMN ${ACCESS_SINCE};`,
  3: `
    CREATE TABLE nextInstallation ${INSTALLATION};
    INSERT INTO nextInstallation SELECT id, state, clean, access, accessSince FROM installation;
    DROP TABLE installation;
    ALTER TABLE nextInstallation RENAME TO installation;`,
};
const UNCHANGING = new Set(["readonly", "superseded"]);
const SQLITE_BUSY = 5;
const ITERATOR_PAGE = 100;
const VIEW_MARK = "-mrview-";

// Another version has changed the form of the data. This one could damage them.
const newerVersion = () => Object.assign(new Error("newerVersion"), { newer: true });
const isHigher = (version, other) => version.localeCompare(other, "en", { numeric: true }) > 0;

function checkFile(path) {
  let info;
  try {
    info = lstatSync(path);
  } catch (error) {
    if (error.code === "ENOENT") throw new Error(`The installation file is missing: ${path}`, { cause: error });
    throw error;
  }
  if (!info.isFile() || (process.getuid && info.uid !== process.getuid())) {
    throw new Error(`Not an installation file owned by this user: ${path}`);
  }
  if (process.platform !== "win32" && (info.mode & 0o077) !== 0) {
    throw new Error(`The installation file is accessible to other users: ${path}`);
  }
}

export class InstallationFile {
  #db;
  #statements = new Map();
  #ids = new Map();
  #failure;
  // While writes are grouped, they become permanent when commit is called, as one whole.
  #grouping = false;
  #groupOpen = false;
  // Counts the commits, to see whether anything has changed.
  changes = 0;
  // Called when the file can no longer be read or written.
  onFailure = () => {};

  // Creating refuses an existing file; opening refuses a missing or damaged one.
  static create(path) {
    if (!isAbsolute(path)) throw new Error("Expected an absolute installation path");
    const descriptor = openSync(path, constants.O_CREAT | constants.O_EXCL | constants.O_RDWR, 0o600);
    try {
      fchmodSync(descriptor, 0o600);
    } finally {
      closeSync(descriptor);
    }
    try {
      return new InstallationFile(path, true);
    } catch (error) {
      unlinkSync(path);
      throw error;
    }
  }

  static open(path) {
    if (!isAbsolute(path)) throw new Error("Expected an absolute installation path");
    checkFile(path);
    return new InstallationFile(path, false);
  }

  constructor(path, creating) {
    this.path = path;
    this.#db = new DatabaseSync(path);
    try {
      // Only effective when set before the first read.
      this.#db.exec("PRAGMA locking_mode = EXCLUSIVE");
      if (creating) this.#initialise();
      else this.#validate();
      // Until markStopped is called, this use of the file has not ended well.
      const { clean, access, accessSince } = this.#db.prepare("SELECT * FROM installation").get() ?? {};
      Object.assign(this, { stoppedCleanly: clean === 1, access, accessSince });
      if (this.#isInUse) this.#db.exec("UPDATE installation SET clean = 0");
    } catch (error) {
      this.#db.close();
      this.#db = undefined;
      if (creating) throw error;
      if (error.newer) throw error;
      if (error.errcode === SQLITE_BUSY) throw Object.assign(new Error("The installation is in use by another copy of MyContexts", { cause: error }), { inUse: true });
      throw new Error(`The installation file is damaged or not recognised: ${error.message}`, { cause: error });
    }
  }

  #configure() {
    this.#db.exec("PRAGMA journal_mode = WAL; PRAGMA synchronous = FULL; PRAGMA fullfsync = ON; PRAGMA foreign_keys = ON;");
  }

  #initialise() {
    this.#configure();
    this.#db.exec(`BEGIN IMMEDIATE; ${SCHEMA} PRAGMA application_id = ${APPLICATION_ID}; PRAGMA user_version = ${SCHEMA_VERSION}; COMMIT;`);
  }

  #validate() {
    // Identify the file before changing anything in it.
    if (this.#db.prepare("PRAGMA application_id").get().application_id !== APPLICATION_ID) {
      throw new Error("it is not a MyContexts installation");
    }
    const version = this.#db.prepare("PRAGMA user_version").get().user_version;
    if (version > SCHEMA_VERSION) throw newerVersion();
    if (version < 1) throw new Error(`unsupported version ${version}`);
    const { value } = this.#db.prepare("SELECT value FROM keyval WHERE key = ?").get(DATA_VERSION) ?? {};
    if (value && pdrVersion() && isHigher(JSON.parse(value), pdrVersion())) throw newerVersion();
    this.#configure();
    const { access } = version >= 3 && this.#db.prepare("SELECT access FROM installation").get() || {};
    if (UNCHANGING.has(access)) {
      // The PDR writes while it starts and reads. All of that stays in one transaction that is never committed.
      this.#db.exec("BEGIN IMMEDIATE");
      this.#grouping = this.#groupOpen = true;
      this.access = access;
    }
    const [check] = this.#db.prepare("PRAGMA integrity_check(1)").all();
    if (check.integrity_check !== "ok") throw new Error(check.integrity_check);
    this.#upgrade();
    if (this.state === "complete") {
      const required = this.#db.prepare(
        "SELECT name, EXISTS (SELECT 1 FROM entries WHERE db = databases.id) AS filled FROM databases WHERE required = 1",
      ).all();
      if (required.length === 0) throw new Error("its list of databases is missing");
      const missing = required.filter(row => !row.filled).map(row => row.name);
      if (missing.length > 0) throw new Error(`missing data in ${missing.join(", ")}`);
    }
  }

  #upgrade() {
    const { user_version: version } = this.#db.prepare("PRAGMA user_version").get();
    for (let current = version; current < SCHEMA_VERSION; current++) {
      const upgrade = `${UPGRADES[current]} PRAGMA user_version = ${current + 1};`;
      this.#db.exec(this.#groupOpen ? upgrade : `BEGIN IMMEDIATE; ${upgrade} COMMIT;`);
    }
  }

  get #isUnchanging() {
    return UNCHANGING.has(this.access);
  }

  get #isInUse() {
    return this.access === "writable" || this.access === "recovering";
  }

  get state() {
    const row = this.#db.prepare("SELECT state FROM installation WHERE id = 1").get();
    if (!row) throw new Error("the installation state is missing");
    return row.state;
  }

  // Only for an installation that was never completed.
  forgetDatabases() {
    this.transaction(() => {
      if (this.state !== "installing") throw new Error("A complete installation cannot be emptied");
      this.#db.exec("DELETE FROM entries; DELETE FROM databases;");
      this.#ids.clear();
    });
  }

  // From now on, opening this file requires every database that exists at this moment.
  markComplete(values = {}) {
    this.transaction(() => {
      if (this.state !== "installing") throw new Error("The installation is already complete");
      this.#db.prepare("UPDATE databases SET required = 1 WHERE instr(name, ?) = 0").run(VIEW_MARK);
      this.#db.exec("UPDATE installation SET state = 'complete' WHERE id = 1");
      for (const [key, value] of Object.entries(values)) this.setValue(key, JSON.stringify(value));
    });
    this.commit();
  }

  // PouchDB's LevelDB layer reports every read error as a missing document. After a failure
  // nothing may be read or written any more, or missing data would be mistaken for empty data.
  get failure() {
    return this.#failure;
  }

  // Tries whether the file can be used again, for example because there is room on the disk again.
  // The file is then as it was at the last commit. Whoever wrote after that must start again.
  retry() {
    if (!this.#failure) return;
    this.#failure = undefined;
    this.#grouping = false;
    this.#rollBack();
    if (this.#isUnchanging) return;
    // Whoever tries this hears of a failure from the exception.
    const report = this.onFailure;
    this.onFailure = () => {};
    try {
      this.transaction(() => this.#db.exec("UPDATE installation SET clean = 0"));
    } finally {
      this.onFailure = report;
    }
  }

  groupWrites() {
    this.#grouping = true;
  }

  commit() {
    if (this.#failure) throw this.#failure;
    if (!this.#groupOpen || this.#isUnchanging) return;
    this.#guard(() => {
      this.#db.exec("COMMIT");
      this.#groupOpen = false;
      this.changes += 1;
    });
  }

  #rollBack() {
    this.#groupOpen = false;
    // After some errors SQLite has already done this itself.
    try { this.#db.exec("ROLLBACK"); } catch { /* There is no transaction. */ }
  }

  #guard(action) {
    if (this.#failure) throw this.#failure;
    if (!this.#db) throw new Error("The installation file is closed");
    try {
      return action();
    } catch (error) {
      this.#failure = new Error(`Installation storage failed: ${error.message}`, { cause: error });
      this.onFailure(this.#failure);
      throw this.#failure;
    }
  }

  #statement(sql) {
    let statement = this.#statements.get(sql);
    if (!statement) this.#statements.set(sql, statement = this.#db.prepare(sql));
    return statement;
  }

  transaction(action) {
    return this.#guard(() => {
      if (!this.#groupOpen) this.#db.exec("BEGIN IMMEDIATE");
      this.#groupOpen = this.#grouping;
      try {
        const result = action();
        if (!this.#groupOpen) this.#db.exec("COMMIT");
        return result;
      } catch (error) {
        // An error makes the file unusable until retry, so the rest of the group is lost as well.
        this.#rollBack();
        throw error;
      }
    });
  }

  databaseNames() {
    return this.#guard(() => this.#statement("SELECT name FROM databases ORDER BY name").all().map(row => row.name));
  }

  openDatabase(name) {
    return this.#guard(() => {
      this.#statement("INSERT INTO databases (name) VALUES (?) ON CONFLICT (name) DO NOTHING").run(name);
      this.#ids.set(name, this.#statement("SELECT id FROM databases WHERE name = ?").get(name).id);
    });
  }

  destroyDatabase(name) {
    this.transaction(() => {
      this.#statement("DELETE FROM entries WHERE db = (SELECT id FROM databases WHERE name = ?)").run(name);
      // A required database that is emptied on purpose is recreated immediately; until then the file does not open.
      this.#statement("DELETE FROM databases WHERE name = ? AND required = 0").run(name);
      this.#ids.delete(name);
    });
  }

  #id(name) {
    const id = this.#ids.get(name);
    if (id === undefined) throw new Error(`Database ${name} is not open`);
    return id;
  }

  get(name, key) {
    return this.#guard(() => {
      const row = this.#statement("SELECT value FROM entries WHERE db = ? AND key = ?").get(this.#id(name), key);
      return row && Buffer.from(row.value.buffer, row.value.byteOffset, row.value.byteLength);
    });
  }

  write(name, operations) {
    this.transaction(() => {
      const id = this.#id(name);
      for (const { type, key, value } of operations) {
        if (type === "del") this.#statement("DELETE FROM entries WHERE db = ? AND key = ?").run(id, key);
        else this.#statement("INSERT INTO entries (db, key, value) VALUES (?, ?, ?) ON CONFLICT (db, key) DO UPDATE SET value = excluded.value").run(id, key, value);
      }
    });
  }

  // Bounds are inclusive or exclusive buffers, or undefined.
  page(name, { lower, lowerOpen, upper, upperOpen, reverse, limit = ITERATOR_PAGE }) {
    return this.#guard(() => {
      const conditions = ["db = ?"];
      const parameters = [this.#id(name)];
      if (lower) { conditions.push(`key ${lowerOpen ? ">" : ">="} ?`); parameters.push(lower); }
      if (upper) { conditions.push(`key ${upperOpen ? "<" : "<="} ?`); parameters.push(upper); }
      return this.#statement(
        `SELECT key, value FROM entries WHERE ${conditions.join(" AND ")} ORDER BY key ${reverse ? "DESC" : "ASC"} LIMIT ?`,
      ).all(...parameters, limit).map(({ key, value }) => ({
        key: Buffer.from(key.buffer, key.byteOffset, key.byteLength),
        value: Buffer.from(value.buffer, value.byteOffset, value.byteLength),
      }));
    });
  }

  getValue(key) {
    return this.#guard(() => {
      const row = this.#statement("SELECT value FROM keyval WHERE key = ?").get(key);
      return row ? JSON.parse(row.value) : undefined;
    });
  }

  setValue(key, text) {
    this.#guard(() => this.#statement("INSERT INTO keyval VALUES (?, ?) ON CONFLICT (key) DO UPDATE SET value = excluded.value").run(key, text));
  }

  deleteValue(key) {
    this.#guard(() => this.#statement("DELETE FROM keyval WHERE key = ?").run(key));
  }

  clearValues() {
    this.#guard(() => this.#statement("DELETE FROM keyval").run());
  }

  // Records that everything was saved. Nothing may be written after this.
  markStopped() {
    if (!this.#isInUse) return;
    this.transaction(() => this.#db.exec("UPDATE installation SET clean = 1"));
    this.commit();
  }

  setAccess(access, since) {
    if (this.#isUnchanging || (this.access === "retired" && access !== "retired")) throw new Error(`A ${this.access} installation stays as it is`);
    this.#changeAccess(access, since);
  }

  // Makes a copy that did not change until now ready to go on. The values are for the PDR.
  startRecovery(since, values) {
    if (!this.#isUnchanging && this.access !== "recovering") throw new Error(`A ${this.access} installation has nothing to recover`);
    if (this.#isUnchanging) {
      this.#grouping = false;
      this.#rollBack();
      this.access = "recovering";
      this.#statements.clear();
      this.#guard(() => this.#upgrade());
    }
    this.#changeAccess("recovering", since, values);
  }

  // Only for a copy that has just been restored from a backup.
  setRestoredAccess(access, since) {
    this.#changeAccess(access, since);
  }

  #changeAccess(access, since, values = {}) {
    this.transaction(() => {
      this.#db.prepare("UPDATE installation SET access = ?, accessSince = ?").run(access, since);
      for (const [key, value] of Object.entries(values)) this.setValue(key, JSON.stringify(value));
    });
    this.commit();
    // The file must say this even if it gets separated from its log.
    this.#guard(() => this.#db.exec("PRAGMA wal_checkpoint(TRUNCATE)"));
    Object.assign(this, { access, accessSince: since });
  }

  // Copies the installation as it was at the last commit, while it is in use. Nothing can be written
  // meanwhile, because this does not return before the copy is there.
  copyTo(target) {
    if (this.#failure) throw this.#failure;
    for (const part of ["", "-wal"]) {
      // Another process has to do this: if this one closes the file, the operating system drops the
      // lock with which SQLite keeps others out.
      if (existsSync(this.path + part)) execFileSync("/bin/cp", ["-c", this.path + part, target + part], { stdio: "pipe" });
    }
  }

  close() {
    if (!this.#db) return;
    this.#statements.clear();
    this.#db.close();
    this.#db = undefined;
  }
}
