// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Lets PouchDB store its databases in an InstallationFile, through PouchDB's own LevelDB adapter.

import { AbstractIterator, AbstractLevelDOWN } from "abstract-leveldown";
import { Buffer } from "node:buffer";
import process from "node:process";
import LevelPouch from "pouchdb-adapter-leveldb-core";
import PouchDB from "pouchdb-core";
import mapreduce from "pouchdb-mapreduce";
import replication from "pouchdb-replication";

// Bundled with the PDR this is the same PouchDB, which already has these plugins.
if (!("query" in PouchDB.prototype)) PouchDB.plugin(mapreduce);
if (!("replicate" in PouchDB.prototype)) PouchDB.plugin(replication);

const asBuffer = value => Buffer.isBuffer(value) ? value : Buffer.from(String(value));

function attempt(callback, action) {
  let result;
  try {
    result = action();
  } catch (error) {
    process.nextTick(callback, error);
    return;
  }
  process.nextTick(callback, null, result);
}

class FileIterator extends AbstractIterator {
  constructor(db, options) {
    super(db);
    const { gt, gte, lt, lte, reverse, limit } = options;
    this.options = options;
    this.range = {
      lower: gte ?? gt, lowerOpen: gte === undefined, upper: lte ?? lt, upperOpen: lte === undefined, reverse,
    };
    if (this.range.lower !== undefined) this.range.lower = asBuffer(this.range.lower);
    if (this.range.upper !== undefined) this.range.upper = asBuffer(this.range.upper);
    this.remaining = limit === undefined || limit < 0 ? Infinity : limit;
    this.rows = [];
    this.index = 0;
  }

  _next(callback) {
    let row;
    try {
      if (this.index === this.rows.length && this.remaining > 0) {
        const limit = Math.min(this.remaining, 100);
        this.rows = this.db.file.page(this.db.name, { ...this.range, limit });
        this.index = 0;
        this.remaining = this.rows.length < limit ? 0 : this.remaining - limit;
        const last = this.rows.at(-1);
        if (last) Object.assign(this.range, this.range.reverse ? { upper: last.key, upperOpen: true } : { lower: last.key, lowerOpen: true });
      }
      row = this.rows[this.index++];
    } catch (error) {
      process.nextTick(callback, error);
      return;
    }
    if (!row) {
      this.index = this.rows.length;
      process.nextTick(callback);
      return;
    }
    process.nextTick(callback, null,
      this.options.keyAsBuffer === false ? row.key.toString() : row.key,
      this.options.valueAsBuffer === false ? row.value.toString() : row.value);
  }
}

class FileLevelDOWN extends AbstractLevelDOWN {
  constructor(file, name) {
    super(name);
    this.file = file;
    this.name = name;
  }
  _serializeKey(key) { return asBuffer(key); }
  _serializeValue(value) { return asBuffer(value ?? ""); }
  _open(_options, callback) { attempt(callback, () => this.file.openDatabase(this.name)); }
  _get(key, options, callback) {
    let value;
    try {
      value = this.file.get(this.name, key);
    } catch (error) {
      process.nextTick(callback, error);
      return;
    }
    if (value === undefined) process.nextTick(callback, new Error("NotFound"));
    else process.nextTick(callback, null, options.asBuffer === false ? value.toString() : value);
  }
  _put(key, value, _options, callback) { attempt(callback, () => this.file.write(this.name, [{ type: "put", key, value }])); }
  _del(key, _options, callback) { attempt(callback, () => this.file.write(this.name, [{ type: "del", key }])); }
  _batch(operations, _options, callback) { attempt(callback, () => this.file.write(this.name, operations)); }
  _iterator(options) { return new FileIterator(this, options); }
}

// The adapter swallows some storage errors. Report the file's failure from every operation instead.
function reportFailures(api, file) {
  for (const method of [
    "_id", "_info", "_get", "_getAttachment", "_bulkDocs", "_allDocs",
    "_getRevisionTree", "_doCompaction", "_getLocal", "_putLocal", "_removeLocal",
  ]) {
    const operation = api[method];
    if (typeof operation !== "function") throw new Error(`Unsupported PouchDB adapter: missing ${method}`);
    api[method] = function (...parameters) {
      const callback = parameters.pop();
      return operation.call(this, ...parameters, (...result) => file.failure ? callback(file.failure) : callback(...result));
    };
  }
}

let adapterCount = 0;

export function createDatabaseFactory(file) {
  const label = `mycontexts-sqlite-${++adapterCount}`;
  const store = name => new FileLevelDOWN(file, name);
  // The adapter caches open databases by the name of this function.
  Object.defineProperty(store, "name", { value: label });
  store.destroy = (name, callback) => attempt(callback, () => file.destroyDatabase(name));

  function Adapter(options, callback) {
    LevelPouch.call(this, { ...options, db: store }, (error, api) => {
      if (error ?? file.failure) return callback(error ?? file.failure);
      reportFailures(api, file);
      callback(null, api);
    });
  }
  Adapter.valid = () => true;
  Adapter.use_prefix = false;
  PouchDB.adapter(label, Adapter, false);
  return name => {
    if (typeof name !== "string" || !name) throw new Error("Invalid local database name");
    return new PouchDB(name, { adapter: label });
  };
}
