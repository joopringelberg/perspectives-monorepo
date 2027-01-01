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

function loadStartup({ userAgent, host, moved }) {
  const calls = [];
  const pageWorker = () => {};
  const mocks = {
    'perspectives-proxy': { configurePDRproxy: (...args) => calls.push(args) },
    'perspectives-sharedworker?sharedworker&url': '/worker.js',
    'perspectives-pageworker': pageWorker,
    'pouchdb-browser': {},
    './installationData': {},
    './desktopHost': { desktopHost: () => host },
    './browserMove': { requireHere: async () => { if (moved) throw new Error('moved'); } },
  };
  const exports = {};
  const context = {
    exports,
    window: { location: { href: 'https://test.invalid/', search: '' } },
    navigator: { userAgent },
    URL,
    URLSearchParams,
    console,
    SharedWorker: function SharedWorker() {},
    require(name) {
      assert.ok(Object.hasOwn(mocks, name), `Unexpected startup dependency: ${name}`);
      return mocks[name];
    },
  };
  runInNewContext(code, context);
  return { start: exports.startPDR, calls, pageWorker };
}

test('the desktop uses the connection of its host, never a worker', async () => {
  const messagePort = {};
  const { start, calls } = loadStartup({ userAgent: 'Safari', host: { connect: async () => messagePort } });
  await start();
  assert.equal(calls.length, 1);
  assert.equal(calls[0][0], 'messagePortChannel');
  assert.equal(calls[0][1].messagePort, messagePort);
});

test('the desktop reports that its host cannot be reached', async () => {
  const { start, calls } = loadStartup({ userAgent: 'Safari', host: { connect: async () => { throw new Error('no host'); } } });
  await assert.rejects(start(), /no host/);
  assert.equal(calls.length, 0);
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

test('browser retains SharedWorker selection for Chrome', async () => {
  const { start, calls } = loadStartup({ userAgent: 'Chrome Safari' });
  await start();
  assert.equal(calls[0][0], 'sharedWorkerChannel');
});

test('browser retains SharedWorker selection for Firefox on Android', async () => {
  const { start, calls } = loadStartup({ userAgent: 'Android Firefox' });
  await start();
  assert.equal(calls[0][0], 'sharedWorkerChannel');
});

test('an installation that has moved to the desktop is not started in the browser', async () => {
  const { start, calls } = loadStartup({ userAgent: 'Chrome Safari', moved: true });
  await assert.rejects(start(), /moved/);
  assert.equal(calls.length, 0);
});
