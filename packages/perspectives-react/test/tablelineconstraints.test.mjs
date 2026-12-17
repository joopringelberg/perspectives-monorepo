import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const modules = {
  react: React,
  './perspectivesComponent': { default: React.Component, __esModule: true },
  'perspectives-proxy': { mapRange: () => 'text' },
  'react-bootstrap': { Table: 'table', Form: { Control: 'control' } },
  '././styles/components.css': {},
  './reactcontexts': { PSRol: React.createContext({}) },
  './maproleverbstobehaviours.js': { mapRoleVerbsToBehaviourNames: () => [] },
  './tablecontrols.js': { default: 'TableControls', __esModule: true },
  './tableItemContextMenu': { default: 'TableItemContextMenu', __esModule: true },
  './roleinstance.js': { default: 'RoleInstance', __esModule: true },
  './urifunctions.js': { isInPublicScheme: () => false },
  './modelDependencies': { default: {}, __esModule: true },
  './rankedTable': {},
  './userMessaging.js': {},
  './perspectivesFile.js': {},
  './markdownWidget.js': {},
  i18next: { t: key => key },
  './utilities': {
    formatPropertyValue: values => values.join(', '),
    orderPropertiesByPerspective: p => p.propertyOrder.map(id => p.properties[id]),
    orderedRoleInstances: p => Object.values(p.roleInstances)
  }
};
modules['./utilities.js'] = modules['./utilities'];

function load(filename) {
  const source = readFileSync(new URL(`../src/${filename}`, import.meta.url), 'utf8');
  const code = ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(modules, name), `Unexpected ${filename} dependency: ${name}`);
      return modules[name];
    }
  });
  return exports;
}

modules['./perspectivesComponent'] = load('perspectivesComponent.tsx');
modules['./smartfieldcontrol.js'] = load('smartfieldcontrol.tsx');
const cellModule = load('tablecell.tsx');
modules['./tablecell.js'] = cellModule;
modules['./tablerow.js'] = load('tablerow.tsx');
const { AdornWithBehaviour } = load('adornwithbehaviour.tsx');
modules['./adorningComponentWrapper'] = {
  CardWithFixedBehaviour: Card => props => React.createElement(AdornWithBehaviour, { ...props, Card, addedBehaviour: [] })
};
const { default: PerspectiveTable } = load('perspectivetable.tsx');

function controls(element, editing) {
  if (!React.isValidElement(element)) return [];
  if (typeof element.type === 'function') {
    if (element.type.prototype?.render) {
      const instance = new element.type(element.props);
      if (instance instanceof cellModule.default) instance.state.editable = editing;
      return controls(instance.render(), editing);
    }
    return controls(element.type(element.props), editing);
  }
  if (element.type === 'control') return [element.props];
  return React.Children.toArray(element.props.children).flatMap(child => controls(child, editing));
}

function renderControls(fieldConstraints, editing = false) {
  const propertyOrder = ['Title', 'Description'];
  const row = {
    roleId: 'item',
    propertyValues: Object.fromEntries(propertyOrder.map(id => [id, {
      values: [id], propertyVerbs: ['Consult', 'SetPropertyValue']
    }]))
  };
  const table = new PerspectiveTable({
    perspective: {
      id: 'table', identifyingProperty: 'Title', displayName: 'Items',
      propertyOrder, verbs: [],
      properties: Object.fromEntries(propertyOrder.map(id => [id, { id, range: 'PString', constrainingFacets: {} }])),
      roleInstances: { item: row }
    },
    fieldConstraints
  });
  return controls(table.constructTable(), editing);
}

for (const editing of [false, true]) {
  test(`table line constraints reach ordinary and identifying controls (editing: ${editing})`, () => {
    const fields = [
      { propertyType: { tag: 'ENP', value: 'Title' }, minLines: 2, maxLines: 4 },
      { propertyType: { tag: 'CP', value: 'Description' }, minLines: 3, maxLines: 6 }
    ];
    const rendered = renderControls(fields, editing);
    assert.equal(rendered.length, 2);
    for (const [index, control] of rendered.entries()) {
      assert.equal(control.as, 'textarea');
      assert.equal(control.rows, fields[index].minLines);
      assert.equal(control.style.maxHeight, `${fields[index].maxLines * 1.5}em`);
      assert.equal(control.style.overflowY, 'auto');
      assert.equal(control.readOnly, !editing);
    }
  });
}

test('table fields without line constraints retain their single-line controls', () => {
  for (const control of renderControls(undefined)) {
    assert.equal(control.as, 'input');
    assert.equal(control.rows, undefined);
  }
});

function synchronousState(component) {
  component.setState = (change, callback) => {
    Object.assign(component.state, change);
    callback?.();
  };
}

test('a created row is selected when its subscription arrives, even if the response arrived first', () => {
  const perspective = {
    id: 'table', identifyingProperty: 'Title', verbs: [],
    properties: { Title: { id: 'Title' } }, roleInstances: {}
  };
  const table = new PerspectiveTable({ perspective });
  synchronousState(table);
  table.state.pendingCreatedRow = 'new-row';
  assert.notEqual(table.render(), null);
  table.componentDidUpdate({ perspective });
  assert.equal(table.state.pendingCreatedRow, 'new-row');
  perspective.roleInstances['new-row'] = { roleId: 'new-row', propertyValues: {} };
  table.componentDidUpdate({ perspective });
  assert.equal(table.state.row, 'new-row');
  assert.equal(table.state.column, 'Title');
  assert.equal(table.state.editCreatedRow, 'new-row');
  assert.equal(table.state.pendingCreatedRow, undefined);
  assert.notEqual(table.render(), null);
  table.state.editCreatedRow = undefined;
  assert.notEqual(table.render(), null);
});

test('Alt+Insert and Command+Option+N activate the table add control without intercepting other keys', () => {
  const table = new PerspectiveTable({ perspective: {
    properties: { Title: { id: 'Title' } }, identifyingProperty: 'Title', roleInstances: {}
  } });
  let clicks = 0, prevented = 0;
  table.addControl.current = { querySelector: () => ({ click: () => clicks++ }) };
  const event = {
    key: 'Insert', altKey: true, ctrlKey: false, metaKey: false, shiftKey: false,
    preventDefault: () => prevented++, stopPropagation() {}
  };
  table.handleKeyDown(event);
  assert.equal(clicks, 1);
  assert.equal(prevented, 1);
  table.handleKeyDown({ ...event, key: 'Dead', code: 'KeyN', metaKey: true });
  assert.equal(clicks, 2);
  assert.equal(prevented, 2);
  table.handleKeyDown({ ...event, altKey: false, ctrlKey: true, target: null });
  table.handleKeyDown({ ...event, key: 'n', code: 'KeyN', metaKey: true, shiftKey: true, target: null });
  assert.equal(clicks, 2);
});

test('new editable card enters edit mode and Enter restores focus to the selected cell', () => {
  const cell = new cellModule.default({
    propertyname: 'Title', iscard: true, isselected: true, editOnMount: true,
    serialisedProperty: { id: 'Title', range: 'PString' },
    propertyValues: { values: [], propertyVerbs: ['Consult', 'SetPropertyValue'] },
    perspective: { verbs: [], possibleFillers: [] }
  });
  synchronousState(cell);
  let focused = 0;
  cell.setFocus = () => focused++;
  cell.componentDidMount();
  assert.equal(cell.state.editable, true);
  cell.handleKeyDown({ key: 'Enter' });
  assert.equal(cell.state.editable, false);
  assert.equal(focused, 1);
});

test('new consult-only cards do not enter edit mode', () => {
  const cell = new cellModule.default({
    iscard: true, isselected: true, editOnMount: true,
    serialisedProperty: { id: 'Title', range: 'PString' },
    propertyValues: { values: [], propertyVerbs: ['Consult'] },
    perspective: { verbs: [], possibleFillers: [] }
  });
  synchronousState(cell);
  cell.setFocus = () => {};
  cell.componentDidMount();
  assert.equal(cell.state.editable, false);
});
