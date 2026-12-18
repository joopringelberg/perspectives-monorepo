import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const source = readFileSync(new URL('../src/myRoleTypes.tsx', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
}).outputText;

function loadComponent(proxy, props = {}) {
  const notifications = [];
  class PerspectivesComponent extends React.Component {
    componentWillUnmount() {}
  }
  const mocks = {
    react: React,
    'perspectives-proxy': { PDRproxy: Promise.resolve(proxy) },
    'perspectives-react': {
      PerspectivesComponent,
      AppContext: React.createContext(null),
      UserMessagingPromise: Promise.resolve({ addMessageForEndUser: notification => notifications.push(notification) }),
    },
    i18next: { t: key => key },
    'react-bootstrap': { Dropdown: { Item: 'Item', ItemText: 'ItemText' }, Table: 'Table' },
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected dependency: ${name}`);
      return mocks[name];
    },
  });
  const component = new exports.MyRoleTypes({
    externalRoleId: 'context-a',
    title: 'Context A',
    currentroletype: 'role-a',
    presentation: 'dropdown',
    ...props,
  });
  component.setState = state => Object.assign(component.state, state);
  return { component, notifications };
}

const flush = () => new Promise(resolve => setImmediate(resolve));

test('dropdown loads roles, marks the current role and uses the existing preference API', async () => {
  const selections = [];
  const { component } = loadComponent({
    getAllMyRoleTypes: async context => {
      assert.equal(context, 'context-a');
      return { 'role-a': 'Member', 'role-b': 'Chair' };
    },
    setPreferredUserRoleType: async (...args) => selections.push(args),
  });
  component.componentDidMount();
  assert.equal(component.render().props.children, 'findContext_loading');
  await flush();
  const items = component.render().props.children;
  assert.equal(items.length, 2);
  assert.equal(items[0].props.active, true);
  assert.equal(items[0].props['aria-current'], 'true');
  assert.equal(items[1].props.active, false);
  items[1].props.onClick();
  await flush();
  assert.deepEqual(selections, [['context-a', 'role-b']]);
});

test('role results from an old context or an unmounted menu are ignored', async () => {
  const requests = {};
  const { component } = loadComponent({
    getAllMyRoleTypes: context => new Promise(resolve => { requests[context] = resolve; }),
  });
  component.componentDidMount();
  await flush();
  const previous = component.props;
  component.props = { ...previous, externalRoleId: 'context-b' };
  component.componentDidUpdate(previous);
  await flush();
  requests['context-a']({ 'old-role': 'Old' });
  await flush();
  assert.equal(component.state.loading, true);
  requests['context-b']({ 'new-role': 'New' });
  await flush();
  assert.equal(component.render().props.children[0].props.children[0], 'New');

  component.loadRoleTypes();
  await flush();
  component.componentWillUnmount();
  requests['context-b']({ 'late-role': 'Late' });
  await flush();
  assert.equal(component.state.loading, true);
});

test('empty and failed role requests are visible and failures are reported', async () => {
  const empty = loadComponent({ getAllMyRoleTypes: async () => ({}) });
  empty.component.componentDidMount();
  await flush();
  assert.equal(empty.component.render().props.children, 'myroles_empty');

  const failed = loadComponent({ getAllMyRoleTypes: async () => { throw new Error('offline'); } });
  failed.component.componentDidMount();
  await flush();
  assert.equal(failed.component.render().props.children, 'app_myroletypes_message');
  assert.equal(failed.notifications.length, 1);
  assert.match(failed.notifications[0].error, /offline/);
});

test('the original table still switches roles and reports preference errors', async () => {
  const { component, notifications } = loadComponent({
    getAllMyRoleTypes: async () => ({ 'role-b': 'Chair' }),
    setPreferredUserRoleType: async () => { throw new Error('cannot save'); },
  }, { presentation: 'table' });
  component.componentDidMount();
  await flush();
  const table = component.render();
  const rows = table.props.children[1].props.children;
  assert.equal(rows[0].props.children.props.children[0], 'Chair');
  rows[0].props.onClick();
  await flush();
  assert.equal(notifications.length, 1);
  assert.match(notifications[0].error, /cannot save/);
});
