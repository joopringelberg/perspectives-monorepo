import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { runInNewContext } from 'node:vm';
import React from 'react';
import ts from 'typescript';

const source = readFileSync(new URL('../src/me.tsx', import.meta.url), 'utf8');
const code = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
}).outputText;
const dependencies = {
  socialEnvironmentMe: 'SocialEnvironment.Me',
  firstName: 'FirstName',
  lastName: 'LastName',
};

function loadMe(proxy) {
  const notifications = [];
  const subscriptions = [];
  class PerspectivesComponent extends React.Component {
    __mounted__ = true;
    addUnsubscriber(subscription) {
      subscriptions.push(subscription);
      return subscription;
    }
  }
  const mocks = {
    react: React,
    'perspectives-proxy': { PDRproxy: Promise.resolve(proxy), FIREANDFORGET: true },
    'perspectives-react': {
      ModelDependencies: dependencies,
      PerspectivesComponent,
      PerspectiveBasedForm: 'PerspectiveBasedForm',
      i18next: { t: (key, options) => options.warning ?? key },
      UserMessagingPromise: Promise.resolve({
        addMessageForEndUser: notification => notifications.push(notification),
      }),
    },
  };
  const exports = {};
  runInNewContext(code, {
    exports,
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected identity dependency: ${name}`);
      return mocks[name];
    }
  });
  const component = new exports.Me({ systemuser: 'installation-user' });
  component.setState = state => Object.assign(component.state, state);
  return { component, notifications, subscriptions };
}

test('identity form uses the shared self-perspective and still shows only names', async () => {
  let request;
  const perspective = Object.freeze({
    userRoleType: 'SocialEnvironment.Me',
    roleType: 'SocialEnvironment.Me',
    contextInstance: 'social-environment',
    properties: Object.freeze({
      FirstName: { id: 'FirstName' },
      LastName: { id: 'LastName' },
      PublicKey: { id: 'PublicKey' },
      TransportPublicKey: { id: 'TransportPublicKey' },
      Cancelled: { id: 'Cancelled' },
    }),
    roleInstances: { self: { roleId: 'own-person', propertyValues: {} } },
  });
  const subscription = Promise.resolve({ corrId: 2 });
  const { component, notifications, subscriptions } = loadMe({
    getBinding: (role, callback, onlyOnce) => {
      assert.equal(role, 'installation-user');
      assert.equal(onlyOnce, true);
      callback(['own-person']);
      return Promise.resolve();
    },
    getPerspectiveForUser: (...args) => {
      request = args;
      args[3]([perspective]);
      return subscription;
    },
  });
  await component.componentDidMount();

  assert.deepEqual(request.slice(0, 3), ['own-person', 'SocialEnvironment.Me', 'SocialEnvironment.Me']);
  const form = component.render();
  assert.equal(form.type, 'PerspectiveBasedForm');
  assert.equal(form.props.showControls, false);
  assert.deepEqual(Object.keys(form.props.perspective.properties), ['FirstName', 'LastName']);
  assert.equal(form.props.perspective.userRoleType, perspective.userRoleType);
  assert.equal(form.props.perspective.contextInstance, perspective.contextInstance);
  assert.equal(form.props.perspective.roleInstances, perspective.roleInstances);
  assert.equal(Object.keys(perspective.properties).length, 5);
  assert.deepEqual(subscriptions, [subscription]);
  assert.deepEqual(notifications, []);
});

test('missing identity bindings are reported instead of falling back to installation authority', async () => {
  const { component, notifications } = loadMe({
    getBinding: (_role, callback) => {
      callback([]);
      return Promise.resolve();
    },
    getPerspectiveForUser: () => assert.fail('Must not request a fallback perspective'),
  });
  await component.componentDidMount();

  assert.equal(component.render(), null);
  assert.equal(notifications.length, 1);
  assert.match(notifications[0].message, /no identity binding/);
});
