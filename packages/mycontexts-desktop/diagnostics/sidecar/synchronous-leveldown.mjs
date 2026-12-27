import leveldown from "leveldown";

const activeDatabases = new Map();

function requireMethod(object, name) {
  if (typeof object[name] !== "function") throw new Error(`Unsupported LevelDB implementation: missing ${name}`);
  return object[name];
}

export function withSynchronousWrites(database, state = { failure: null }) {
  const recordFailure = error => {
    if (error && !state.failure) state.failure = error;
  };
  const get = requireMethod(database, "_get");
  database._get = function (key, options, callback) {
    return get.call(this, key, options, (error, value) => {
      if (error && !error.notFound && error.name !== "NotFoundError" &&
          !/^NotFound:/.test(error.message)) recordFailure(error);
      callback(error, value);
    });
  };
  for (const name of ["_put", "_del", "_batch"]) {
    const write = requireMethod(database, name);
    database[name] = function (...args) {
      const optionsIndex = args.length - 2;
      const callback = args[args.length - 1];
      if (state.failure) return queueMicrotask(() => callback(state.failure));
      args[optionsIndex] = { ...args[optionsIndex], sync: true };
      args[args.length - 1] = error => {
        recordFailure(error);
        callback(error);
      };
      return write.apply(this, args);
    };
  }
  const chainedBatch = requireMethod(database, "_chainedBatch");
  database._chainedBatch = function () {
    const batch = chainedBatch.call(this);
    const write = requireMethod(batch, "_write");
    batch._write = function (options, callback) {
      if (state.failure) return queueMicrotask(() => callback(state.failure));
      return write.call(this, { ...options, sync: true }, error => {
        recordFailure(error);
        callback(error);
      });
    };
    return batch;
  };
  requireMethod(database, "_clear");
  database._clear = function (_options, callback) {
    queueMicrotask(() => callback(new Error("LevelDB range clearing does not support synchronous writes")));
  };
  return database;
}

export function synchronousDiagnosticLeveldown(location) {
  const state = { failure: null };
  const database = withSynchronousWrites(leveldown(location), state);
  const open = requireMethod(database, "_open");
  database._open = function (options, callback) {
    return open.call(this, options, error => {
      if (error && activeDatabases.get(location) === state) activeDatabases.delete(location);
      callback(error);
    });
  };
  const close = requireMethod(database, "_close");
  database._close = function (callback) {
    return close.call(this, error => {
      if (!error && activeDatabases.get(location) === state) activeDatabases.delete(location);
      callback(error);
    });
  };
  activeDatabases.set(location, state);
  return database;
}
synchronousDiagnosticLeveldown.destroy = leveldown.destroy;

export function diagnosticLeveldownState(location) {
  return activeDatabases.get(location);
}
