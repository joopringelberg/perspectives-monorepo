import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const writes = [];
const proxy = { addProperty: (...args) => writes.push(args) };
const audioErrors = [];
const navigator = { mediaDevices: { getUserMedia: () => Promise.reject(new Error('permission denied')) } };

function loadChat() {
  const source = readFileSync(new URL('../src/chatcomponent.tsx', import.meta.url), 'utf8');
  const code = ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const mocks = {
    react: React,
    'perspectives-proxy': { PDRproxy: Promise.resolve(proxy) },
    '@fortawesome/react-fontawesome': { FontAwesomeIcon: 'icon' },
    '@fortawesome/free-solid-svg-icons/faPaperclip': { faPaperclip: {} },
    '@fortawesome/free-solid-svg-icons/faMicrophone': { faMicrophone: {} },
    './chatview': { ChatComposer: 'composer', ChatMessageList: 'list' },
    '@dicebear/core': {},
    '@dicebear/collection': {},
    megajs: {},
    './PSharedFile': {},
    './cuid': {},
    i18next: { __esModule: true, default: { t: key => key } },
    './ppsharedfilestorage': {},
    './markdownWidget.js': { UnboundMarkDownWidget: 'markdown' },
    './userMessaging': {},
    './modelDependencies.js': { __esModule: true, default: {} },
    './perspectivesComponent': { __esModule: true, default: React.Component },
    './styles/chat.css': {}
  };
  const exports = {};
  runInNewContext(code, {
    exports, __PPSTORAGELIMIT__: 10, __PPWARNINGLEVEL__: 5, navigator,
    MediaRecorder: class {},
    console: { error: (...args) => audioErrors.push(args), warn: (...args) => audioErrors.push(args) },
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected dependency: ${name}`);
      return mocks[name];
    }
  });
  return exports.ChatComponent;
}

const ChatComponent = loadChat();

function chat() {
  const instance = Object.create(ChatComponent.prototype);
  instance.props = { roleinstance: 'chat', messagesproperty: 'messages', myroletype: 'user' };
  instance.state = { me: 'me', participants: [], messages: [] };
  instance.getPsharedFile = async () => 'blob:media';
  return instance;
}

test('message augmentation preserves text and media and separates calendar dates', async () => {
  const instance = chat();
  const make = (sender, sentTime, payload) => JSON.stringify({ sender, sentTime, payload });
  instance.state.messages = await instance.augmentMessages([
    make('me', new Date(2026, 0, 31, 23).getTime(), 'a &amp; b'),
    make('me', new Date(2026, 1, 1, 1).getTime(), { src: { url: 'u', type: 'image/png' }, alt: 'image', width: '100%' }),
    make('other', new Date(2026, 1, 1, 2).getTime(), { src: { url: 'a', type: 'audio/webm' }, alt: 'audio', width: '100%' })
  ]);
  assert.equal(instance.state.messages[0].payload, 'a &amp; b');
  assert.equal(instance.state.messages[0].direction, 'outgoing');
  assert.equal(instance.state.messages[0].position, 'first');
  assert.equal(instance.state.messages[1].position, 'last');
  assert.equal(instance.state.messages[1].payload.src, 'blob:media');
  const rendered = instance.buildMessageList();
  assert.equal(rendered.length, 4);
  assert.equal(rendered[1].props.className, 'p-chat__separator');
  assert.equal(rendered[2].props.children[1].props.children.type, 'img');
  assert.equal(rendered[3].props.children[1].props.children.type, 'audio');
});

test('sending retains the existing PDR property and message shape', async () => {
  const instance = chat();
  writes.length = 0;
  instance.handleSend('a &amp; b');
  await Promise.resolve();
  assert.equal(writes.length, 1);
  const [role, property, encoded, authority] = writes[0];
  assert.deepEqual([role, property, authority], ['chat', 'messages', 'user']);
  const message = JSON.parse(encoded);
  assert.equal(message.payload, 'a &amp; b');
  assert.equal(message.sender, 'me');
  assert.equal(typeof message.sentTime, 'number');
});

test('attachment controls target the file input belonging to each chat', () => {
  const first = chat();
  const second = chat();
  let firstClicks = 0;
  let secondClicks = 0;
  first.fileInput = { current: { click: () => firstClicks++ } };
  second.fileInput = { current: { click: () => secondClicks++ } };
  first.render().props.children[3].props.children[0].props.onClick();
  second.render().props.children[3].props.children[0].props.onClick();
  assert.equal(firstClicks, 1);
  assert.equal(secondClicks, 1);
});

test('attachments depend on storage rather than microphone availability', () => {
  const instance = chat();
  instance.fileInput = { current: { click() {} } };
  instance.state.storage = {};
  const buttons = () => instance.render().props.children[3].props.children;
  assert.equal(buttons()[0].props.disabled, false);
  assert.equal(buttons()[1].props.disabled, true);
  let uploaded;
  instance.uploadMediaFile = file => { uploaded = file; };
  const file = { name: 'picture.png' };
  instance.handleFileUpload({ item: () => file });
  assert.equal(uploaded, file);

  instance.state.storage = undefined;
  instance.state.mediaRecorder = {};
  assert.equal(buttons()[0].props.disabled, true);
  assert.equal(buttons()[1].props.disabled, true);
  instance.state.storage = {};
  instance.state.limitReached = true;
  assert.equal(buttons()[0].props.disabled, true);
  assert.equal(buttons()[1].props.disabled, true);
});

test('a microphone permission failure leaves file sharing available', async () => {
  const instance = chat();
  instance.state.storage = {};
  audioErrors.length = 0;
  instance.initializeAudio();
  await new Promise(resolve => setImmediate(resolve));
  assert.equal(audioErrors.length, 1);
  assert.match(audioErrors[0][0], /audio recording/);
  assert.equal(instance.render().props.children[3].props.children[0].props.disabled, false);
});

test('holding Space or Enter records once and release or blur stops it', () => {
  const instance = chat();
  instance.state.storage = {};
  const events = [];
  instance.state.mediaRecorder = {
    state: 'inactive',
    start() { events.push('start'); this.state = 'recording'; },
    stop() { events.push('stop'); this.state = 'inactive'; }
  };
  const button = instance.render().props.children[3].props.children[1];
  const key = (name, repeat = false, isComposing = false) => ({
    key: name, repeat, nativeEvent: { isComposing },
    preventDefault() {}, stopPropagation() {}
  });
  button.props.onKeyDown(key(' ', false, true));
  assert.deepEqual(events, []);
  button.props.onKeyDown(key(' '));
  button.props.onKeyDown(key(' ', true));
  button.props.onKeyUp(key('Enter'));
  assert.deepEqual(events, ['start']);
  button.props.onKeyUp(key(' '));
  assert.deepEqual(events, ['start', 'stop']);
  button.props.onKeyDown(key('Enter'));
  button.props.onBlur(key(''));
  button.props.onKeyUp(key('Enter'));
  assert.deepEqual(events, ['start', 'stop', 'start', 'stop']);
});

test('mouse recording stops on release or when leaving the button', () => {
  const instance = chat();
  instance.state.storage = {};
  const events = [];
  instance.state.mediaRecorder = {
    state: 'inactive',
    start() { events.push('start'); this.state = 'recording'; },
    stop() { events.push('stop'); this.state = 'inactive'; }
  };
  const button = instance.render().props.children[3].props.children[1];
  const event = { preventDefault() {}, stopPropagation() {} };
  button.props.onMouseDown(event);
  button.props.onMouseLeave(event);
  button.props.onMouseUp(event);
  button.props.onMouseDown(event);
  button.props.onMouseUp(event);
  assert.deepEqual(events, ['start', 'stop', 'start', 'stop']);
});
