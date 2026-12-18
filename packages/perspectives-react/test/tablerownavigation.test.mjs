import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const mocks = {
  react: React,
  i18next: { t: key => key },
  './perspectivesComponent': { default: React.Component, __esModule: true },
  './tablecell.js': { default: 'TableCell', __esModule: true },
  '././styles/components.css': {}
};
const source = readFileSync(new URL('../src/tablerow.tsx', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
}).outputText;
const exports = {};
let longPress;
runInNewContext(code, {
  exports,
  window: {
    setTimeout(callback) { longPress = callback; return 1; },
    clearTimeout() {}
  },
  CustomEvent: class {
    constructor(type, options) {
      this.type = type;
      Object.assign(this, options);
    }
  },
  require(name) {
    assert.ok(Object.hasOwn(mocks, name), `Unexpected row dependency: ${name}`);
    return mocks[name];
  }
});
const TableRow = exports.default;

function rowWithEvents(openContextOnClick) {
  const events = [];
  const row = new TableRow({
    roleinstance: 'app',
    perspective: { roleType: 'Apps' },
    openContextOnClick
  });
  row.ref.current = { dispatchEvent: event => events.push(event) };
  return { row, events };
}

function click(overrides = {}) {
  return {
    detail: 1, shiftKey: false, altKey: false, ctrlKey: false, metaKey: false,
    stopPropagation() {},
    ...overrides
  };
}

test('opt-in app rows open their context on the first click or tap', () => {
  const { row, events } = rowWithEvents(true);
  row.handleClick(click());
  assert.deepEqual(events.map(event => event.type), ['SetRow', 'OpenContext']);
  assert.equal(events[1].detail, 'app');
  assert.equal(events[1].bubbles, true);
  row.handleClick(click({ detail: 2 }));
  assert.equal(events.filter(event => event.type === 'OpenContext').length, 1);
});

test('ordinary rows still select on single click and open on double click', () => {
  const { row, events } = rowWithEvents(undefined);
  row.handleClick(click());
  assert.deepEqual(events.map(event => event.type), ['SetRow']);
  row.handleDoubleClick(click({ detail: 2 }));
  assert.deepEqual(events.map(event => event.type), ['SetRow', 'OpenContext']);
});

test('modifier clicks retain selection without triggering single-click navigation', () => {
  for (const modifier of ['shiftKey', 'altKey', 'ctrlKey', 'metaKey']) {
    const { row, events } = rowWithEvents(true);
    row.handleClick(click({ [modifier]: true }));
    assert.equal(events.some(event => event.type === 'OpenContext'), false);
    assert.equal(events[0].type, 'SetRow');
    assert.equal(events.some(event => event.type === 'SelectCardColumn'), modifier === 'shiftKey');
  }
});

test('opt-in navigation leaves the row context menu available', () => {
  const { row, events } = rowWithEvents(true);
  row.handleContextMenu({
    clientX: 20, clientY: 30, preventDefault() {}, stopPropagation() {}
  });
  assert.deepEqual(events.map(event => event.type), ['RowContextMenu']);
  assert.equal(events[0].detail.roleInstance, 'app');
});

test('a long press opens the menu without navigating on the following click', () => {
  const { row, events } = rowWithEvents(true);
  row.handleTouchStart({ touches: [{ clientX: 20, clientY: 30 }] });
  longPress();
  row.handleTouchEnd({});
  row.handleClick(click());
  assert.deepEqual(events.map(event => event.type), ['RowContextMenu']);
  row.handleTouchStart({ touches: [{ clientX: 20, clientY: 30 }] });
  row.handleTouchEnd({});
  row.handleClick(click());
  assert.deepEqual(events.map(event => event.type), ['RowContextMenu', 'SetRow', 'OpenContext']);
});
