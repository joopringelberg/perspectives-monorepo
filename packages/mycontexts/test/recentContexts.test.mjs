import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const dependencies = {
  WWWUser: 'ShellUser', sysUser: 'SystemUser', system: 'System',
  recentContexts: 'History', lastShownOnScreen: 'LastShown'
};
const settle = () => new Promise(resolve => setImmediate(resolve));

function loadComponent(file, proxy) {
  const source = readFileSync(new URL(`../src/${file}`, import.meta.url), 'utf8');
  const code = ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const mocks = {
    react: React,
    'perspectives-proxy': { PDRproxy: Promise.resolve(proxy) },
    'perspectives-react': {
      ModelDependencies: dependencies, PerspectivesComponent: React.Component, PerspectiveTable: 'PerspectiveTable',
      deconstructContext: value => value,
    },
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected history dependency: ${name}`);
      return mocks[name];
    }
  });
  return exports;
}

function loadHistory(proxy, roleInstances = {}) {
  const history = new (loadComponent('recentContexts.tsx', proxy).RecentContexts)({
    systemIdentifier: 'installation', systemuser: 'user', openContext: 'context$External'
  });
  history.state.perspective = { roleInstances };
  history.setState = state => Object.assign(history.state, state);
  return history;
}

test('bookmarks and history hide their table column titles', () => {
  const Bookmarks = loadComponent('pinnedContexts.tsx', {}).PinnedContexts;
  const bookmarks = new Bookmarks({ systemuser: 'user' });
  bookmarks.state.perspective = { roleInstances: {} };
  const history = loadHistory({});
  for (const component of [bookmarks, history]) {
    const table = component.render();
    assert.equal(table.props.noColumnTitles, true);
    assert.equal(table.props.showAsAccordionItem, true);
  }
  assert.equal(history.render().props.sortOnHiddenProperty, 'LastShown');
});

test('new recent entries are created on behalf of WWWUser', async () => {
  let binding;
  const history = loadHistory({ bind: async (...args) => { binding = args; } });
  history.componentDidUpdate({ openContext: undefined });
  await settle();
  assert.deepEqual(binding.slice(0, 3), ['installation', 'History', 'System']);
  assert.equal(binding[3].binding, 'context$External');
  assert.ok(Number(binding[3].properties.LastShown[0]) > 0);
  assert.equal(binding[4], 'ShellUser');
});

test('existing entries are reused and timestamped on behalf of WWWUser', async () => {
  let update;
  const history = loadHistory({ setProperty: async (...args) => { update = args; } }, {
    previous: { roleId: 'previous', filler: 'context$External' }
  });
  history.componentDidUpdate({ openContext: undefined });
  await settle();
  assert.deepEqual(update.slice(0, 2), ['previous', 'LastShown']);
  assert.ok(Number(update[2]) > 0);
  assert.equal(update[3], 'ShellUser');
});

test('history subscriptions and pruning use WWWUser and retain the newest existing entries', async () => {
  let subscription;
  let removal;
  const roleInstances = Object.fromEntries([1, 2, 3].map(n => [`entry${n}`, {
    roleId: `entry${n}`, propertyValues: { LastShown: { values: [String(n)] } }
  }]));
  const history = loadHistory({
    getPerspectiveForUser: (...args) => {
      subscription = args;
      args[3]([{ roleInstances }]);
      return Promise.resolve({});
    },
    removeRoles: async (...args) => { removal = args; },
  });
  history.subscribeToHistory(2);
  await settle();
  assert.deepEqual(subscription.slice(0, 3), ['user', 'History', 'ShellUser']);
  assert.equal(removal[0], 'History');
  assert.deepEqual(Array.from(removal[1]), ['entry1']);
  assert.equal(removal[2], 'ShellUser');
  assert.deepEqual(Object.keys(history.state.perspective.roleInstances), ['entry3', 'entry2']);
});
