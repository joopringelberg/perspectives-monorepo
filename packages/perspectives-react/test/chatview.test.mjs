import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

function loadView() {
  const source = readFileSync(new URL('../src/chatview.tsx', import.meta.url), 'utf8');
  const code = ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const mocks = {
    react: React,
    '@fortawesome/react-fontawesome': { FontAwesomeIcon: 'icon' },
    '@fortawesome/free-solid-svg-icons/faPaperPlane': { faPaperPlane: {} }
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected dependency: ${name}`);
      return mocks[name];
    }
  });
  return exports;
}

const { ChatComposer, ChatMessageList } = loadView();

test('composer sends the editor HTML and clears it, without sending empty content', () => {
  const sent = [];
  const composer = new ChatComposer({ onSend: value => sent.push(value), placeholder: 'Message', sendLabel: 'Send' });
  composer.setState = state => { composer.state = { ...composer.state, ...state }; };
  let focused = false;
  const editor = { textContent: 'a & b', innerHTML: 'a &amp; b<div>next</div>', focus: () => { focused = true; } };
  composer.editor.current = editor;
  composer.send();
  assert.deepEqual(sent, ['a &amp; b<div>next</div>']);
  assert.equal(editor.innerHTML, '');
  assert.equal(composer.state.hasText, false);
  assert.equal(focused, true);
  editor.textContent = '';
  composer.send();
  assert.equal(sent.length, 1);
});

test('Enter sends, while Shift+Enter and IME composition do not', () => {
  let sends = 0;
  let prevented = 0;
  const composer = new ChatComposer({ onSend: () => sends++, placeholder: '', sendLabel: '' });
  composer.setState = () => {};
  composer.editor.current = { textContent: 'hello', innerHTML: 'hello', focus() {} };
  const event = (shiftKey, isComposing) => ({
    key: 'Enter', shiftKey, nativeEvent: { isComposing }, preventDefault: () => prevented++
  });
  composer.onKeyDown(event(true, false));
  composer.onKeyDown(event(false, true));
  assert.equal(sends, 0);
  assert.equal(prevented, 0);
  composer.onKeyDown(event(false, false));
  assert.equal(sends, 1);
  assert.equal(prevented, 1);
});

test('message list follows new content only when the reader is at the bottom', () => {
  const list = new ChatMessageList({ children: null, label: 'Messages' });
  const element = { scrollHeight: 100, scrollTop: 0, clientHeight: 40 };
  list.list.current = element;
  list.componentDidMount();
  assert.equal(element.scrollTop, 100);
  element.scrollTop = 60;
  list.onScroll();
  const following = list.getSnapshotBeforeUpdate();
  element.scrollHeight = 160;
  list.componentDidUpdate({}, {}, following);
  assert.equal(element.scrollTop, 160);
  element.scrollTop = 20;
  list.onScroll();
  const readingHistory = list.getSnapshotBeforeUpdate();
  element.scrollHeight = 200;
  list.componentDidUpdate({}, {}, readingHistory);
  assert.equal(element.scrollTop, 20);
});
