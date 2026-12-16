import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import i18next from 'i18next';
import React from 'react';
import ts from 'typescript';

function transpile(file) {
  const source = readFileSync(new URL(`../src/${file}`, import.meta.url), 'utf8');
  return ts.transpileModule(source, {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
}

const behaviourCode = transpile('cardbehaviour.tsx');
const adornCode = transpile('adornwithbehaviour.tsx');

async function setup(language = 'en') {
  const translations = JSON.parse(readFileSync(new URL(`../src/lang/${language}/preact.json`, import.meta.url), 'utf8'));
  const i18n = i18next.createInstance();
  await i18n.init({ lng: language, resources: { [language]: { preact: translations } } });

  const handlers = {};
  const dom = {
    style: {},
    addEventListener(type, handler) { (handlers[type] ??= []).push(handler); },
    appendChild() {}
  };
  let unbindings = 0;
  const proxy = {
    getBinding(_role, callback) { callback(['filler']); },
    removeBinding() { unbindings++; return Promise.resolve(); }
  };
  const Modal = Object.assign(function Modal() {}, {
    Header: 'Modal.Header', Title: 'Modal.Title', Footer: 'Modal.Footer'
  });
  const mocks = {
    'perspectives-proxy': { PDRproxy: Promise.resolve(proxy) },
    './urifunctions': {},
    './modelDependencies': {},
    './userMessaging.js': {},
    'i18next': i18n,
    './reactcontexts': { PSRol: React.createContext({}) },
    'react': React,
    'react-bootstrap': { Modal, Button: 'Button' }
  };
  function load(code) {
    const exports = {};
    runInNewContext(code, {
      exports,
      document: { createElement: () => ({ style: {}, querySelector: () => null }) },
      require(name) {
        assert.ok(Object.hasOwn(mocks, name), `Unexpected dependency: ${name}`);
        return mocks[name];
      }
    });
    return exports;
  }
  const behaviours = load(behaviourCode);
  const { AdornWithBehaviour } = load(adornCode);
  let rolesRemoved = 0;
  let contextsRemoved = 0;
  const component = new AdornWithBehaviour({
    addedBehaviour: [],
    Card: 'Card',
    myroletype: 'author',
    'aria-label': 'Role'
  });
  component.setState = (state, callback) => {
    Object.assign(component.state, state);
    if (callback) callback();
  };
  component.context = {
    contextinstance: 'context',
    rolinstance: 'role',
    removerol: () => { rolesRemoved++; return Promise.resolve(); },
    removecontext: () => { contextsRemoved++; return Promise.resolve(); }
  };
  component.ref.current = dom;
  return {
    component, translations,
    attach: (...names) => {
      component.props.addedBehaviour = names.map(name => behaviours[name]);
      component.componentDidMount();
    },
    dispatch: event => handlers.keydown.forEach(handler => handler(event)),
    modal: () => component.render().props.children[1],
    removed: () => [rolesRemoved, contextsRemoved],
    unbindings: () => unbindings
  };
}

function key(overrides = {}) {
  return {
    key: 'Backspace', repeat: false, shiftKey: false,
    preventDefault() { this.prevented = true; },
    stopPropagation() { this.stopped = true; },
    ...overrides
  };
}

function buttons(modal) {
  return modal.props.children[1].props.children;
}

for (const [behaviour, expected, messageKey] of [
  ['addRemoveRoleFromContext', [1, 0], 'swipe_remove_role_confirm'],
  ['addRemoveContext', [0, 1], 'swipe_remove_context_confirm']
]) {
  for (const language of ['en', 'nl']) {
    test(`${behaviour}: ${language} dialog requires an explicit confirmation`, async () => {
      const fixture = await setup(language);
      fixture.attach(behaviour);
      const event = key();
      fixture.dispatch(event);
      const modal = fixture.modal();
      const [cancel, remove] = buttons(modal);
      assert.equal(modal.props.show, true);
      assert.equal(modal.props.size, 'sm');
      assert.equal(modal.props['aria-label'], fixture.translations[messageKey]);
      assert.equal(cancel.props.children, fixture.translations.remove_confirmation_cancel);
      assert.equal(cancel.props.autoFocus, true);
      assert.equal(remove.props.children, fixture.translations.remove_confirmation_remove);
      assert.equal(remove.props.variant, 'danger');
      assert.deepEqual(fixture.removed(), [0, 0]);
      assert.equal(event.prevented, true);
      assert.equal(event.stopped, true);
      remove.props.onClick();
      remove.props.onClick();
      assert.deepEqual(fixture.removed(), expected);
      assert.equal(fixture.modal(), false);
    });
  }

  for (const cancelMethod of ['button', 'hide']) {
    test(`${behaviour}: ${cancelMethod} cancels without removal`, async () => {
      const fixture = await setup();
      fixture.attach(behaviour);
      fixture.dispatch(key());
      const modal = fixture.modal();
      if (cancelMethod === 'button') buttons(modal)[0].props.onClick();
      else modal.props.onHide();
      assert.equal(fixture.modal(), false);
      assert.deepEqual(fixture.removed(), [0, 0]);
    });
  }

  test(`${behaviour}: changing the target cancels a pending confirmation`, async () => {
    const fixture = await setup();
    fixture.attach(behaviour);
    fixture.dispatch(key());
    const remove = buttons(fixture.modal())[1];
    fixture.component.context = { ...fixture.component.context, rolinstance: 'another-role' };
    fixture.component.componentDidUpdate();
    remove.props.onClick();
    assert.equal(fixture.modal(), false);
    assert.deepEqual(fixture.removed(), [0, 0]);
  });

  test(`${behaviour}: other keys and repeated Backspace do not request removal`, async () => {
    const fixture = await setup();
    fixture.attach(behaviour);
    fixture.dispatch(key({ key: 'Enter' }));
    fixture.dispatch(key({ repeat: true }));
    assert.equal(fixture.modal(), false);
    assert.deepEqual(fixture.removed(), [0, 0]);
  });

  for (const unbindFirst of [true, false]) {
    test(`${behaviour}: Shift+Backspace unbinds without removing (${unbindFirst ? 'unbind first' : 'remove first'})`, async () => {
      const fixture = await setup();
      fixture.attach(...(unbindFirst ? ['addRemoveFiller', behaviour] : [behaviour, 'addRemoveFiller']));
      fixture.dispatch(key({ shiftKey: true }));
      await Promise.resolve();
      assert.equal(fixture.unbindings(), 1);
      assert.equal(fixture.modal(), false);
      assert.deepEqual(fixture.removed(), [0, 0]);
    });
  }
}
