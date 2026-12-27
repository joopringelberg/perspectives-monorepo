// SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later
//
// Node.js-compatible stub for idb-keyval (https://www.npmjs.com/package/idb-keyval).
//
// This file is used by the Node.js build (rollup.node.config.js) and by the
// spago test runner.  It replaces the browser IndexedDB-backed implementation
// with a plain in-memory Map that is optionally persisted to a JSON file.
//
// The file path for persistence can be overridden by setting the environment
// variable PERSPECTIVES_KEYVAL_STORE.  Defaults to ./idb-keyval-store.json in
// the current working directory.  Set to "" to disable persistence (memory-only).

import { readFileSync, writeFileSync, existsSync } from 'fs';
import process from 'node:process';

const STORE_FILE = process.env.PERSPECTIVES_KEYVAL_STORE !== undefined
  ? process.env.PERSPECTIVES_KEYVAL_STORE
  : './idb-keyval-store.json';

function load() {
  if (STORE_FILE && existsSync(STORE_FILE)) {
    try {
      return new Map(Object.entries(JSON.parse(readFileSync(STORE_FILE, 'utf8'))));
    } catch (e) {
      // Non-fatal: a corrupted or empty store file is treated as a fresh store.
      // This can happen if the process was killed while writing.
      console.warn('[idb-keyval.node] Could not load store file, starting fresh:', e.message);
      return new Map();
    }
  }
  return new Map();
}

let store;

function save() {
  if (STORE_FILE) {
    try {
      writeFileSync(STORE_FILE, JSON.stringify(Object.fromEntries(store)), 'utf8');
    } catch (e) {
      // Non-fatal: if we cannot persist, continue in-memory.
      console.warn('[idb-keyval.node] Could not persist store:', e.message);
    }
  }
}

const defaultStore = {
  get(key) {
    return Promise.resolve(store.has(key) ? store.get(key) : undefined);
  },
  set(key, value) {
    store.set(key, value);
    save();
    return Promise.resolve();
  },
  del(key) {
    store.delete(key);
    save();
    return Promise.resolve();
  },
  clear() {
    store.clear();
    save();
    return Promise.resolve();
  }
};

let configuredStore;
let storeInUse = false;

// A Node host must select its provider before the PDR accesses any key-value data.
export function configureNodeKeyValueStore(provider) {
  if (storeInUse || configuredStore) throw new Error('Node key-value store is already configured or in use');
  if (!provider || !['get', 'set', 'del', 'clear'].every(method => typeof provider[method] === 'function')) {
    throw new TypeError('Expected a key-value provider with get, set, del and clear methods');
  }
  configuredStore = provider;
}

function activeStore() {
  storeInUse = true;
  if (!configuredStore) {
    store = load();
    configuredStore = defaultStore;
  }
  return configuredStore;
}

function invoke(method, ...args) {
  const provider = activeStore();
  try {
    return Promise.resolve(provider[method](...args));
  } catch (error) {
    return Promise.reject(error);
  }
}

// Match the idb-keyval API used by the compiled PureScript FFI.
export function get(key) { return invoke('get', key); }
export function set(key, value) { return invoke('set', key, value); }
export function del(key) { return invoke('del', key); }
export function clear() { return invoke('clear'); }
