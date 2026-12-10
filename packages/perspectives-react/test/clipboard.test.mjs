import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const source = readFileSync(new URL('../src/cardbehaviour.tsx', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
}).outputText;
const dependencies = {
  WWWUser: 'ShellUser', itemsOnClipboard: 'Clipboard', system: 'System',
  itemOnClipboardSelected: 'Selected', itemOnClipboardClipboardData: 'ClipboardData'
};

function loadClipboard(bind) {
  const mocks = {
    react: React,
    'perspectives-proxy': { PDRproxy: Promise.resolve({ bind }) },
    './urifunctions': { deconstructContext: () => 'installation' },
    './modelDependencies': { default: dependencies, __esModule: true },
    './userMessaging.js': {},
    i18next: {},
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected clipboard dependency: ${name}`);
      return mocks[name];
    }
  });
  return exports.addRoleToClipboard;
}

test('copying uses shell authority but retains the source role in the stored card', async () => {
  let binding;
  const copy = loadClipboard(async (...args) => { binding = args; return true; });
  const card = { rolinstance: 'source', cardTitle: 'A contact', myroletype: 'SourceAuthor' };
  await copy('source', card, 'installation$External');

  assert.deepEqual(binding.slice(0, 3), ['installation', 'Clipboard', 'System']);
  assert.equal(binding[3].binding, 'source');
  assert.deepEqual(Array.from(binding[3].properties.Selected), ['true']);
  assert.deepEqual(JSON.parse(binding[3].properties.ClipboardData[0]), card);
  assert.deepEqual(binding.slice(4), ['ShellUser', 'provided']);
});

test('clipboard mutation failures reach the caller', async () => {
  const failure = new Error('Clipboard authorization failed');
  const copy = loadClipboard(async () => { throw failure; });
  await assert.rejects(copy('source', { myroletype: 'SourceAuthor' }, 'installation$External'),
    error => error === failure);
});
