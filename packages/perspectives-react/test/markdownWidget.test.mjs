import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { test } from 'node:test';
import { setImmediate } from 'node:timers';
import { URL } from 'node:url';
import { runInNewContext } from 'node:vm';
import React from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import ts from 'typescript';

const require = createRequire(import.meta.url);
const followed = [];
const pdr = { contextAction: (...parameters) => { followed.push(['action', ...parameters]); return Promise.resolve(); } };

function load(name, mocks) {
  const code = ts.transpileModule(readFileSync(new URL(`../src/${name}`, import.meta.url), 'utf8'), {
    compilerOptions: { module: ts.ModuleKind.CommonJS, jsx: ts.JsxEmit.React, esModuleInterop: true }
  }).outputText;
  const exports = {};
  runInNewContext(code, {
    exports,
    require: name => Object.hasOwn(mocks, name) ? mocks[name] : require(name),
    __MyContextsContainer__: 'root',
    CustomEvent: class { constructor(type, { detail }) { Object.assign(this, { type, detail }); } },
    document: { getElementById: () => ({ dispatchEvent: ({ type, detail }) => followed.push([type, detail]) }) },
  });
  return exports;
}

const { MarkDownWidget, UnboundMarkDownWidget, followPerspectivesLink } = load('markdownWidget.tsx', {
  react: React,
  'perspectives-proxy': { PDRproxy: Promise.resolve(pdr) },
  './perspectives-markdown.js': load('perspectives-markdown.ts', {}),
  './userMessaging.js': {},
  i18next: {},
});
const show = markdown => renderToStaticMarkup(React.createElement(MarkDownWidget, { markdown, contextid: 'context', myroletype: 'role' }));

test('text of another user in a link cannot become HTML or script', () => {
  const hostile = [
    '[[link: abc|<img src=x onerror=alert(1)>]]',
    '[[link: abc"><img src=x onerror=alert(1)>|click]]',
    `[[link: a');alert(1);('|click]]`,
    '[[action: Act|<script>alert(1)</script>]]',
    '[[action: Act" onmouseover="alert(1)|click]]',
    '<img src=x onerror=alert(1)>',
    '[click](javascript:alert(1))',
  ];
  for (const text of hostile) {
    const tags = show(text).match(/<[^>]*>/g);
    for (const tag of tags) {
      assert.match(tag, /^<\/?(div|p|a)( href="#" data-perspectives-(context|action)="[^"<>]*")?>$/, `${text} gives ${tag}`);
    }
  }
});

test('links open a context and perform an action', async () => {
  const click = html => {
    const [, kind, value] = html.match(/data-perspectives-(context|action)="([^"]*)"/);
    const link = { dataset: { [kind === 'context' ? 'perspectivesContext' : 'perspectivesAction']: value }, textContent: 'label' };
    let prevented = false;
    followPerspectivesLink({ target: { closest: () => link }, preventDefault: () => { prevented = true; }, stopPropagation() {} }, 'context', 'role');
    assert.ok(prevented);
  };
  const address = 'pub:https://perspectives.domains/cw_bigbangsdatabase/#RepositoryRegistry$External';
  const html = show(`Visit the [[link:${address}|public repository overview]].`);
  assert.ok(html.includes('>public repository overview</a>'));
  click(html);
  click(show('Click [[action: AddTask|Add Task]]'));
  await new Promise(resolve => { setImmediate(resolve); });
  assert.deepEqual(followed, [['OpenContext', address], ['action', 'context', 'role', 'AddTask']]);
});

test('an ordinary link is left to the browser and opens in another window', () => {
  followPerspectivesLink({ target: { closest: () => null }, preventDefault: () => assert.fail(), stopPropagation: () => assert.fail() });
  const html = renderToStaticMarkup(React.createElement(UnboundMarkDownWidget, { markdown: '[site](https://example.com)' }));
  assert.ok(html.includes('<a href="https://example.com" target="_blank">site</a>'));
});
