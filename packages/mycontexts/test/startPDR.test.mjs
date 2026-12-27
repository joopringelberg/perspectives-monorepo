import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { test } from 'node:test';
import { setImmediate } from 'node:timers';
import { URL, URLSearchParams } from 'node:url';
import { runInNewContext } from 'node:vm';
import console from 'node:console';
import ts from 'typescript';

const source = readFileSync(new URL('../src/startPDR.tsx', import.meta.url), 'utf8')
  .replaceAll('import.meta.env.DEV', 'false');
const code = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.CommonJS, esModuleInterop: true }
}).outputText;

function loadStartup({ userAgent, standalone = false, sharedWorker = true }) {
  const calls = [];
  const timers = [];
  const clearedTimers = [];
  let resolveChannel;
  const channelPromise = new Promise(resolve => { resolveChannel = resolve; });
  const pageWorker = () => {};
  const mocks = {
    'perspectives-proxy': { configurePDRproxy: (...args) => calls.push(args), SharedWorkerChannelPromise: channelPromise },
    'perspectives-sharedworker?sharedworker&url': '/worker.js',
    'perspectives-pageworker': pageWorker,
    'pouchdb-browser': {},
    './installationData': {},
  };
  const exports = {};
  const context = {
    exports,
    window: { __MYCONTEXTS_HOST__: standalone ? 'standalone' : undefined, location: { href: 'https://test.invalid/', search: '' } },
    navigator: { userAgent },
    URL,
    URLSearchParams,
    console,
    setTimeout(callback) { timers.push(callback); return timers.length; },
    clearTimeout(id) { clearedTimers.push(id); },
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected startup dependency: ${name}`);
      return mocks[name];
    },
  };
  if (sharedWorker) context.SharedWorker = function SharedWorker() {};
  runInNewContext(code, context);
  return { start: exports.startPDR, wait: exports.waitForStandalonePDR, calls, pageWorker, resolveChannel, timers, clearedTimers };
}

for (const userAgent of ['iPhone Safari', 'Android Chrome', 'Safari']) {
  test(`standalone uses SharedWorker on ${userAgent}`, () => {
    const { start, calls } = loadStartup({ userAgent, standalone: true });
    start();
    assert.equal(calls.length, 1);
    assert.equal(calls[0][0], 'sharedWorkerChannel');
    assert.equal(calls[0][1].sharedWorkerUrl.href, 'https://test.invalid/worker.js');
  });
}

test('standalone reports missing SharedWorker instead of using the pageworker', () => {
  const { start, calls } = loadStartup({ userAgent: 'iPhone Safari', standalone: true, sharedWorker: false });
  assert.throws(start, /standalone runtime requires SharedWorker/);
  assert.equal(calls.length, 0);
});

test('standalone waits for the worker handshake and clears its timeout', async () => {
  const { wait, resolveChannel, clearedTimers } = loadStartup({ userAgent: 'Safari', standalone: true });
  let resolveHandshake;
  const channelId = new Promise(resolve => { resolveHandshake = resolve; });
  const ready = wait();
  let resolved = false;
  ready.then(() => { resolved = true; });
  resolveChannel({ channelId });
  await Promise.resolve();
  await Promise.resolve();
  assert.equal(resolved, false);
  resolveHandshake(1000000);
  await ready;
  assert.deepEqual(clearedTimers, [1]);
});

test('standalone reports a worker handshake timeout', async () => {
  const { wait, timers, clearedTimers } = loadStartup({ userAgent: 'Safari', standalone: true });
  const ready = wait();
  timers[0]();
  await assert.rejects(ready, /did not connect within 30 seconds/);
  assert.deepEqual(clearedTimers, [1]);
});

for (const userAgent of ['iPhone Safari', 'Android Chrome', 'Safari']) {
  test(`browser retains the pageworker on ${userAgent}`, async () => {
    const { start, calls, pageWorker } = loadStartup({ userAgent });
    start();
    await new Promise(resolve => setImmediate(resolve));
    assert.equal(calls.length, 1);
    assert.equal(calls[0][0], 'hostPageChannel');
    assert.equal(calls[0][1].pageHostingPDRPort, pageWorker);
  });
}

test('browser retains SharedWorker selection for Chrome', () => {
  const { start, calls } = loadStartup({ userAgent: 'Chrome Safari' });
  start();
  assert.equal(calls[0][0], 'sharedWorkerChannel');
});

test('browser retains SharedWorker selection for Firefox on Android', () => {
  const { start, calls } = loadStartup({ userAgent: 'Android Firefox' });
  start();
  assert.equal(calls[0][0], 'sharedWorkerChannel');
});
