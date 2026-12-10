import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const source = readFileSync(new URL('../src/clipboard.tsx', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
}).outputText;
const mocks = {
  react: React,
  'perspectives-proxy': {},
  'perspectives-react': {
    ModelDependencies: { itemOnClipboardClipboardData: 'ClipboardData' },
    PerspectivesComponent: React.Component,
    PerspectiveTable: 'PerspectiveTable',
  },
};
const exports = {};
runInNewContext(code, {
  exports,
  require(name) {
    assert.ok(Object.hasOwn(mocks, name), `Unexpected clipboard dependency: ${name}`);
    return mocks[name];
  }
});

for (const hasMetadataColumn of [true, false]) {
  test(`clipboard drawer hides internal data without changing permissions or payloads (metadata column: ${hasMetadataColumn})`, () => {
    const properties = Object.freeze({
      Name: { id: 'Name' },
      Selected: { id: 'Selected' },
      TypeName: { id: 'TypeName' },
      ...(hasMetadataColumn ? { ClipboardData: { id: 'ClipboardData' } } : {})
    });
    const perspective = Object.freeze({
      userRoleType: 'WWWUser',
      verbs: ['Create', 'Fill', 'Remove', 'Delete'],
      identifyingProperty: 'Name',
      properties,
      roleInstances: {
        entry: { propertyValues: { ClipboardData: { values: ['{"myroletype":"SourceAuthor"}'] } } }
      },
    });
    const clipboard = new exports.Clipboard({ systemuser: 'user' });
    clipboard.state = { perspective };
    const table = clipboard.render();
    const displayed = table.props.perspective;

    assert.equal(table.type, 'PerspectiveTable');
    assert.equal(table.props.showcontrolsandcaption, false);
    assert.deepEqual(Object.keys(displayed.properties), ['Name', 'Selected', 'TypeName']);
    assert.equal(displayed.userRoleType, perspective.userRoleType);
    assert.equal(displayed.verbs, perspective.verbs);
    assert.equal(displayed.roleInstances, perspective.roleInstances);
    assert.equal(clipboard.state.perspective, perspective);
    assert.equal(Object.hasOwn(properties, 'ClipboardData'), hasMetadataColumn);
  });
}
