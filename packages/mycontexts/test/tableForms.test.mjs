import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const source = readFileSync(new URL('../src/tableForms.tsx', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
}).outputText;
const mocks = {
  react: React,
  'perspectives-proxy': {},
  'perspectives-react': { buildForm() {}, buildMarkDown() {}, buildTable() {} },
  'react-bootstrap': { Accordion: 'Accordion' },
  './mscomponent': { default: 'MSComponent', __esModule: true },
  './helpTypes': { HelpModeContext: { Consumer: 'HelpConsumer' } },
};
const exports = {};
runInNewContext(code, {
  exports,
  require(name) {
    assert.ok(Object.hasOwn(mocks, name), `Unexpected dependency: ${name}`);
    return mocks[name];
  },
});

function table(id, roleType, roleIds, contextInstance = 'context') {
  return {
    form: {},
    markdown: [],
    table: {
      widgetCommonFields: {
        perspective: {
          id, roleType, contextInstance, roleInstances: Object.fromEntries(roleIds.map(roleId => [roleId, { roleId }])),
        },
      },
    },
  };
}

function setup(screenelements, contextInstance = 'context') {
  const component = new exports.TableForms({ contextInstance, screenelements, showTablesAndForm: true });
  let stateUpdates = 0;
  component.setState = update => {
    stateUpdates++;
    Object.assign(component.state, typeof update === 'function' ? update(component.state, component.props) : update);
  };
  return {
    component,
    update(next, context = contextInstance) {
      const previous = component.props;
      component.props = { ...previous, screenelements: next, contextInstance: context };
      component.componentDidUpdate(previous);
    },
    get stateUpdates() { return stateUpdates; },
  };
}

test('a newly appearing role or context opens its master-detail accordion', () => {
  const existing = table('people-perspective', 'People', ['alice']);
  const locations = table('locations-perspective', 'Locations', []);
  const view = setup([existing, locations]);

  view.update([existing, table('locations-perspective', 'Locations', ['room'])]);
  assert.ok(view.component.state.activeKeys.includes('Locations'));

  view.component.setState({ activeKeys: [] });
  view.update([table('people-perspective', 'People', ['alice', 'bob']), locations]);
  assert.deepEqual(Array.from(view.component.state.activeKeys), ['People']);
});

test('the accordion does not toggle closed on additions or reopen on edits and removals', () => {
  const view = setup([table('people-perspective', 'People', ['alice'])]);
  view.component.setState({ activeKeys: ['People'] });
  const initialUpdates = view.stateUpdates;
  view.update([table('people-perspective', 'People', ['alice', 'bob'])]);
  assert.deepEqual(Array.from(view.component.state.activeKeys), ['People']);
  assert.equal(view.stateUpdates, initialUpdates);

  view.component.setState({ activeKeys: [] });
  view.update([table('people-perspective', 'People', ['bob', 'alice'])]);
  view.update([table('people-perspective', 'People', ['bob'])]);
  assert.deepEqual(Array.from(view.component.state.activeKeys), []);
});

test('a new master-detail perspective opens, but switching contexts is not an addition', () => {
  const view = setup([table('people-perspective', 'People', ['alice'])]);
  view.update([
    table('people-perspective', 'People', ['alice']),
    table('locations-perspective', 'Locations', ['room']),
  ]);
  assert.ok(view.component.state.activeKeys.includes('Locations'));

  view.component.setState({ activeKeys: [] });
  view.update([table('people-perspective', 'People', ['alice'])], 'another-context');
  view.update([table('people-perspective', 'People', ['carol'], 'another-context')], 'another-context');
  assert.deepEqual(Array.from(view.component.state.activeKeys), []);
});

test('one update adding items to multiple views opens each affected accordion', () => {
  const view = setup([
    table('people-perspective', 'People', []),
    table('locations-perspective', 'Locations', []),
  ]);
  view.component.setState({ activeKeys: [] });
  view.update([
    table('people-perspective', 'People', ['alice']),
    table('locations-perspective', 'Locations', ['room']),
  ]);
  assert.deepEqual(Array.from(view.component.state.activeKeys), ['People', 'Locations']);
});

test('manual accordion selection remains under user control', () => {
  const view = setup([table('people-perspective', 'People', ['alice'])]);
  const helpConsumer = view.component.render().props.children[0];
  const accordion = helpConsumer.props.children({ active: false });
  assert.deepEqual(Array.from(accordion.props.activeKey), ['0']);
  accordion.props.onSelect(['0', 'People']);
  assert.deepEqual(Array.from(view.component.state.activeKeys), ['People']);
  accordion.props.onSelect([]);
  assert.deepEqual(Array.from(view.component.state.activeKeys), []);
});

test('the Where accordion supports normal opening and closing with a single active key', () => {
  const whereSource = readFileSync(new URL('../src/where.tsx', import.meta.url), 'utf8');
  const whereCode = ts.transpileModule(whereSource, {
    compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const whereMocks = {
    react: React,
    'perspectives-proxy': {},
    'perspectives-react': { PerspectivesComponent: React.Component, PSContext: { Consumer: 'PSConsumer' } },
    'react-bootstrap': { Accordion: 'Accordion' },
    './tableForms': {}, './pinnedContexts': {}, './recentContexts': {},
    './widerContexts': {}, './NavigationGraphView': {},
  };
  const whereExports = {};
  runInNewContext(whereCode, {
    exports: whereExports,
    require(name) {
      assert.ok(Object.hasOwn(whereMocks, name), `Unexpected dependency: ${name}`);
      return whereMocks[name];
    },
  });
  const where = new whereExports.Where({ screenelements: { markdown: [], contextRoles: [] } });
  where.setState = update => Object.assign(where.state, update);
  const accordion = () => {
    const root = where.render().props.children({ contextinstance: 'context', myroletype: 'user' });
    const find = element => {
      if (!React.isValidElement(element)) return undefined;
      if (element.type === 'Accordion') return element;
      return React.Children.toArray(element.props.children).map(find).find(Boolean);
    };
    return find(root);
  };
  assert.equal(accordion().props.activeKey, null);
  accordion().props.onSelect('Pinned');
  assert.equal(accordion().props.activeKey, 'Pinned');
  accordion().props.onSelect(null);
  assert.equal(accordion().props.activeKey, null);
});
