import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const utilitiesSource = readFileSync(new URL('../src/utilities.ts', import.meta.url), 'utf8');
const utilitiesCode = ts.transpileModule(utilitiesSource, {
  compilerOptions: { module: ts.ModuleKind.CommonJS }
}).outputText;
const utilities = {};
runInNewContext(utilitiesCode, { exports: utilities });

function loadTable() {
  const source = readFileSync(new URL('../src/perspectivetable.tsx', import.meta.url), 'utf8');
  const code = ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const component = name => ({ default: name, __esModule: true });
  const mocks = {
    'react': React,
    'perspectives-proxy': {},
    './modelDependencies': { default: { sortedRoleIndex: 'Index' }, __esModule: true },
    './rankedTable': {},
    './userMessaging.js': {},
    'i18next': {},
    './perspectivesComponent': { default: React.Component, __esModule: true },
    './maproleverbstobehaviours.js': {},
    './tablerow.js': component('TableRow'),
    './tablecontrols.js': component('TableControls'),
    'react-bootstrap': { Table: 'table', Form: { Control: 'Form.Control' } },
    '././styles/components.css': {},
    './adorningComponentWrapper': {},
    './reactcontexts': {},
    './tableItemContextMenu': component('TableItemContextMenu'),
    './utilities': utilities
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected table dependency: ${name}`);
      return mocks[name];
    }
  });
  return exports.default;
}

const PerspectiveTable = loadTable();
const constraint = (property, columnWeight) => ({
  propertyType: { tag: 'ENP', value: property },
  columnWeight
});

function renderTable(fieldConstraints, propertyOrder = ['Status', 'Title', 'Description'], sortOnHiddenProperty, noColumnTitles) {
  return new PerspectiveTable({
    perspective: {
      id: 'table', roleInstances: {}, identifyingProperty: 'Title',
      propertyOrder,
      properties: Object.fromEntries(propertyOrder.map(id => [id, { id, displayName: id }]))
    },
    fieldConstraints,
    sortOnHiddenProperty,
    noColumnTitles
  }).constructTable();
}

test('column titles are visible by default and visually hidden when requested', () => {
  for (const [option, expected] of [[undefined, undefined], [false, undefined], [true, 'visually-hidden']]) {
    const table = renderTable([constraint('Title', 2)], ['Title', 'Status'], undefined, option);
    const header = React.Children.toArray(table.props.children).find(child => child.type === 'thead');
    assert.equal(header.props.className, expected);
    const cells = React.Children.toArray(header.props.children.props.children);
    assert.deepEqual(cells.map(cell => cell.props.children), ['Title', 'Status']);
    assert.equal(columns(table).length, 2);
  }
});

test('both screen interpreters pass the table display option through', () => {
  const loadScreen = file => {
    const source = readFileSync(new URL(`../src/${file}`, import.meta.url), 'utf8');
    const code = ts.transpileModule(source, {
      compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
    }).outputText;
    const exports = {};
    const mocks = {
      react: React,
      'perspectives-proxy': {},
      './perspectivesComponent': { default: React.Component, __esModule: true },
      './reactcontexts.js': {},
      './perspectivebasedform.js': {},
      './perspectivetable.js': { default: 'PerspectiveTable', __esModule: true },
      './perspectivestabs.js': {},
      './userMessaging.js': {},
      'i18next': {},
      './roletypeaheadfiller.js': {},
      './roletypeaheadform.js': {},
      'react-bootstrap': {},
      './markdownWidget.js': {},
      './smartfieldcontrol.js': {},
      './chatcomponent.js': {},
      './urifunctions.js': {},
      './modelDependencies': {},
      './utilities': {}
    };
    runInNewContext(code, {
      exports,
      require(name) {
        assert.ok(Object.hasOwn(mocks, name), `Unexpected screen dependency: ${name}`);
        return mocks[name];
      }
    });
    return exports;
  };
  const freeForm = loadScreen('freeformscreen.tsx');
  const Interpreter = loadScreen('screendefinitioninterpreter.tsx').default;
  for (const option of [undefined, false, true]) {
    const definition = { markdown: [], widgetCommonFields: { perspective: { id: 'table' }, noColumnTitles: option } };
    const fragment = freeForm.buildTable(definition, false, true);
    const table = React.Children.toArray(fragment.props.children).find(child => child.type === 'PerspectiveTable');
    assert.equal(table.props.noColumnTitles, option);
    assert.equal(table.props.showAsAccordionItem, true);
    assert.equal(new Interpreter({}).buildTable(definition).props.noColumnTitles, option);
  }
});

function columns(table) {
  const group = React.Children.toArray(table.props.children).find(child => child.type === 'colgroup');
  return React.Children.toArray(group.props.children);
}

test('table columns receive normalized 1:2:3 widths in display order', () => {
  const table = renderTable([constraint('Description', 3), constraint('Status', 1), constraint('Title', 2)]);
  assert.match(table.props.className, /weighted-columns/);
  assert.deepEqual(columns(table).map(col => Number.parseFloat(col.props.style.width)), [100 / 6, 200 / 6, 50]);
});

test('unspecified columns default to weight one and hidden properties consume no width', () => {
  const table = renderTable(
    [constraint('Title', 2), constraint('Hidden', 100), constraint('SortKey', 100)],
    ['Description', 'Title', 'Status', 'SortKey'],
    'SortKey'
  );
  assert.deepEqual(columns(table).map(col => col.props.style.width), ['25%', '50%', '25%']);
});

test('weights do not activate fixed layout when no visible column specifies one', () => {
  for (const constraints of [undefined, [], [constraint('Hidden', 3)], [{ ...constraint('Title'), minLines: 2 }]]) {
    const table = renderTable(constraints);
    assert.equal(table.props.className, 'mb-0');
    assert.equal(React.Children.toArray(table.props.children).some(child => child.type === 'colgroup'), false);
  }
});

test('a single weighted column occupies the full table width', () => {
  assert.deepEqual(columns(renderTable([constraint('Title', 3)], ['Title'])).map(col => col.props.style.width), ['100%']);
});

test('table rendering, initial selection and keyboard navigation follow query order', () => {
  const instance = id => ({ roleId: id, propertyValues: {} });
  const table = new PerspectiveTable({
    perspective: {
      id: 'table', roleInstances: { a: instance('a'), b: instance('b') },
      roleInstanceOrder: ['b', 'a'], identifyingProperty: 'Title',
      propertyOrder: ['Title'], properties: { Title: { id: 'Title', displayName: 'Title' } }
    }
  });
  assert.equal(table.state.row, 'b');
  table.getCardRepresentation = () => 'RoleCard';
  const body = React.Children.toArray(table.constructTable().props.children).find(child => child.type === 'tbody');
  assert.deepEqual(React.Children.toArray(body.props.children).map(row => row.props.roleinstance), ['b', 'a']);
  table.setState = update => { table.state = { ...table.state, ...update }; };
  table.handleKeyDown({ key: 'ArrowDown', target: null, preventDefault() {} });
  assert.equal(table.state.row, 'a');
});

test('older perspectives without a role order retain their existing order', () => {
  const instances = { a: { roleId: 'a' }, b: { roleId: 'b' } };
  assert.deepEqual(Array.from(utilities.orderedRoleInstances({ roleInstances: instances }), role => role.roleId), ['a', 'b']);
});
