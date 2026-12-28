import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import ts from 'typescript';

const source = readFileSync(new URL('../src/themeManagement.ts', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, esModuleInterop: true }
}).outputText;

function loadThemes(storedTheme, saveError) {
  const styles = [];
  const storage = new Map(storedTheme === undefined ? [] : [['appearanceTheme', storedTheme]]);
  const mocks = {
    './keyValueStore': {
      get: async key => storage.get(key),
      set: async (key, value) => {
        if (saveError) throw saveError;
        storage.set(key, value);
      },
    },
    './styles/wwwgen-theme.css?inline': 'business stylesheet',
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    document: {
      createElement: () => ({}),
      head: { appendChild: style => styles.push(style) },
    },
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected theme dependency: ${name}`);
      return mocks[name];
    },
  });
  return { themes: exports, styles, storage };
}

test('switches between Business and Classic without accumulating stylesheets', async () => {
  const { themes, styles, storage } = loadThemes();
  await themes.initializeThemes();
  assert.equal(themes.getCurrentTheme(), 'business');
  assert.equal(styles[0].media, 'all');

  await themes.selectTheme('classic');
  assert.equal(styles[0].media, 'not all');
  assert.equal(storage.get('appearanceTheme'), 'classic');

  await themes.selectTheme('business');
  assert.equal(styles[0].media, 'all');
  assert.equal(storage.get('appearanceTheme'), 'business');
  assert.equal(styles.length, 1);
});

test('restores a saved Classic choice at startup', async () => {
  const { themes, styles } = loadThemes('classic');
  await themes.initializeThemes();
  assert.equal(themes.getCurrentTheme(), 'classic');
  assert.equal(styles[0].media, 'not all');
});

test('reports persistence failure without applying an unsaved theme', async () => {
  const error = new Error('Storage unavailable');
  const { themes, styles } = loadThemes(undefined, error);
  await themes.initializeThemes();
  await assert.rejects(themes.selectTheme('classic'), error);
  assert.equal(themes.getCurrentTheme(), 'business');
  assert.equal(styles[0].media, 'all');
});
