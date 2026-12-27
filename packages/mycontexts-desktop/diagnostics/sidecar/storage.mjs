import PouchDB from "pouchdb-core";
import LevelPouch from "pouchdb-adapter-leveldb-core";
import mapreduce from "pouchdb-mapreduce";
import replication from "pouchdb-replication";
import { Buffer } from "node:buffer";
import { lstatSync, realpathSync } from "node:fs";
import process from "node:process";
import { isAbsolute, join } from "node:path";
import { diagnosticLeveldownState, synchronousDiagnosticLeveldown } from "./synchronous-leveldown.mjs";

const openingDatabases = new Map();

// LevelPouch can translate a failed read into a missing document.
function guardDatabaseCallbacks(api, state) {
  for (const method of [
    "_id", "_info", "_get", "_getAttachment", "_bulkDocs", "_allDocs",
    "_getRevisionTree", "_doCompaction", "_getLocal", "_putLocal", "_removeLocal",
  ]) {
    const operation = api[method];
    if (typeof operation !== "function") throw new Error(`Unsupported PouchDB adapter: missing ${method}`);
    api[method] = function (...args) {
      const callbackIndex = args.length - 1;
      const callback = args[callbackIndex];
      if (typeof callback !== "function") return operation.apply(this, args);
      const failure = state.failure;
      if (failure) return queueMicrotask(() => callback(failure));
      args[callbackIndex] = (...result) => {
        const failure = state.failure;
        if (failure) callback(failure);
        else callback(...result);
      };
      return operation.apply(this, args);
    };
  }
}

function openDiagnosticLevel(options, callback) {
  const pending = openingDatabases.get(options.name);
  if (pending) {
    pending.then(error => error ? callback(error) : openDiagnosticLevel.call(this, options, callback));
    return;
  }
  let resolveOpen;
  const opening = new Promise(resolve => { resolveOpen = resolve; });
  openingDatabases.set(options.name, opening);
  let finished = false;
  const finish = (error, api) => {
    finished = true;
    openingDatabases.delete(options.name);
    resolveOpen(error);
    callback(error, api);
  };
  try {
    LevelPouch.call(this, { ...options, db: synchronousDiagnosticLeveldown }, (error, api) => {
      if (error) return finish(error);
      const state = diagnosticLeveldownState(options.name);
      let failure = state ? state.failure : new Error("Missing LevelDB connection state");
      if (!failure) {
        try {
          guardDatabaseCallbacks(api, state);
        } catch (error) {
          failure = error;
        }
      }
      if (!failure) return finish(null, api);
      api._close(closeError => {
        finish(closeError ? new AggregateError([failure, closeError], "Database initialization and close failed") : failure);
      });
    });
  } catch (error) {
    if (finished) throw error;
    finish(error);
  }
}

function DiagnosticLevelPouch(options, callback) {
  openDiagnosticLevel.call(this, options, callback);
}
DiagnosticLevelPouch.valid = () => true;
DiagnosticLevelPouch.use_prefix = false;
PouchDB.adapter("diagnostic-level", DiagnosticLevelPouch, false);
function DiagnosticViewLevelPouch(options, callback) {
  const prefix = `${options.sourceDatabasePath}-mrview-`;
  if (typeof options.sourceDatabasePath !== "string" ||
      typeof options.name !== "string" || !options.name.startsWith(prefix) ||
      !/^(?:temp|[0-9a-f]{32})$/.test(options.name.slice(prefix.length))) {
    callback(new Error("Invalid dependent view database name"));
    return;
  }
  try {
    if (!lstatSync(options.name).isDirectory()) throw new Error("View database path is not a directory");
  } catch (error) {
    if (error.code !== "ENOENT") {
      callback(error);
      return;
    }
  }
  openDiagnosticLevel.call(this, { ...options, createIfMissing: true }, callback);
}
DiagnosticViewLevelPouch.valid = () => true;
DiagnosticViewLevelPouch.use_prefix = false;
PouchDB.adapter("diagnostic-view-level", DiagnosticViewLevelPouch, false);
PouchDB.plugin(mapreduce);
PouchDB.plugin(replication);

export function diagnosticDatabaseFactory(profile, { existingOnly = false } = {}) {
  if (typeof profile !== "string" || !isAbsolute(profile)) throw new Error("Expected an absolute database profile");
  if (typeof existingOnly !== "boolean") throw new Error("Invalid database open mode");
  const profileInfo = lstatSync(profile);
  if (!profileInfo.isDirectory() || (profileInfo.mode & 0o077) !== 0 ||
      typeof process.geteuid !== "function" || profileInfo.uid !== process.geteuid()) {
    throw new Error("Database profile must be a private, user-owned directory");
  }
  const root = realpathSync(profile);
  return name => {
    if (typeof name !== "string" || !name) throw new Error("Invalid local database name");
    const bytes = Buffer.from(name, "utf8");
    // Reserve room in a 255-byte filename for PouchDB's view-index suffix.
    if (bytes.toString("utf8") !== name || bytes.length > 159) throw new Error("Invalid local database name");
    const path = join(root, `db-${bytes.toString("base64url")}`);
    try {
      if (!lstatSync(path).isDirectory()) throw new Error("Local database path is not a directory");
    } catch (error) {
      if (error.code !== "ENOENT" || existingOnly) throw error;
    }
    return new PouchDB(path, {
      adapter: "diagnostic-level",
      view_adapter: "diagnostic-view-level",
      sourceDatabasePath: path,
      createIfMissing: !existingOnly,
    });
  };
}
