import assert from 'node:assert/strict';
import { webcrypto } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { URL } from 'node:url';
import { runInNewContext } from 'node:vm';
import ts from 'typescript';

// Loads the real modules together; only the browser store and the desktop host are replaced.
function load(host) {
  const browser = new Map();
  const modules = {
    'idb-keyval': {
      get: async key => browser.get(key), set: async (key, value) => { browser.set(key, value); },
      del: async key => { browser.delete(key); }, clear: async () => browser.clear(),
    },
  };
  const window = { __MYCONTEXTS_HOST__: host, crypto: webcrypto };
  for (const name of ['desktopHost', 'keyValueStore', 'identityKeys']) {
    const source = readFileSync(new URL(`../src/${name}.ts`, import.meta.url), 'utf8');
    const { outputText } = ts.transpileModule(source, { compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS } });
    const exports = {};
    runInNewContext(outputText, { exports, window, Uint8Array, Error, Promise, require: id => modules[id] });
    modules[`./${name}`] = exports;
  }
  return { ...modules['./keyValueStore'], ...modules['./identityKeys'], browser };
}

test('the browser stores private keys that work but cannot be exported', async () => {
  const { generateKeyPair, storeIdentityKeys, browser } = load();
  await storeIdentityKeys('user', await generateKeyPair());
  assert.deepEqual([...browser.keys()].sort(), ['user_privateKey', 'user_publicKey', 'user_transportPrivateKey', 'user_transportPublicKey']);
  assert.equal(browser.get('user_privateKey').extractable, false);
  assert.equal(browser.get('user_transportPrivateKey').extractable, false);
  const data = new Uint8Array([1, 2, 3]);
  const algorithm = { name: 'ECDSA', hash: 'SHA-384' };
  const signature = await webcrypto.subtle.sign(algorithm, browser.get('user_privateKey'), data);
  assert.ok(await webcrypto.subtle.verify(algorithm, browser.get('user_publicKey'), signature, data));
});

test('the desktop gives keys and settings to its host and nothing to the browser store', async () => {
  const values = new Map();
  let stored;
  const { generateKeyPair, storeIdentityKeys, get, set, del, clear, browser } = load({
    keyValues: {
      get: async key => values.get(key), set: async (key, value) => { values.set(key, value); }, del: async key => { values.delete(key); },
    },
    storeIdentity: async (...identity) => { stored = identity; },
  });
  const pair = await generateKeyPair();
  await storeIdentityKeys('user', pair);
  assert.equal(stored[0], 'user');
  assert.equal(stored[1].signingPrivateKey, pair.privateKey);
  assert.equal(stored[1].transportPrivateKey, pair.transportPrivateKey);
  await set('deviceName', 'mac');
  assert.equal(await get('deviceName'), 'mac');
  assert.equal(await get('unknown'), undefined);
  await del('deviceName');
  assert.equal(values.size, 0);
  await assert.rejects(clear(), /cannot remove/);
  assert.equal(browser.size, 0);
});
