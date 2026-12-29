/* global FormData, File, fetch */

const assert = require('node:assert/strict');
const { spawn } = require('node:child_process');
const { once } = require('node:events');
const { mkdtempSync, rmSync, writeFileSync } = require('node:fs');
const { tmpdir } = require('node:os');
const { join } = require('node:path');
const { after, before, test } = require('node:test');

const directory = mkdtempSync(join(tmpdir(), 'sharedfilestorage-'));
const url = 'http://127.0.0.1:15699/ppsfs/uploadfile';
let server;

before(async () => {
  writeFileSync(join(directory, 'keys.json'), JSON.stringify({ known: { nrOfUploadedFiles: 0, nrOfRequestedKeys: 0 } }));
  // Takes the place of the Mega cloud.
  writeFileSync(join(directory, 'mega.js'), `
    require.cache[require.resolve(${JSON.stringify(require.resolve('megajs'))})] = { exports: { Storage: class {
      ready = Promise.resolve({ upload: ({ name, size }) => ({ complete: Promise.resolve({ link: async () => name + ':' + size }) }) });
    } } };`);
  server = spawn(process.execPath, ['--require', join(directory, 'mega.js'), join(__dirname, '../sharedfilestorage.js'),
    '--port=15699', '--maxfilesize=1', '--maxfiles=2', '--userid=u', '--password=p', `--statefile=${join(directory, 'keys.json')}`],
  { stdio: ['ignore', 'pipe', 'inherit'] });
  await once(server.stdout, 'data');
});
after(async () => {
  // The state file has to stay until the server has written it.
  server.kill();
  await once(server, 'exit');
  rmSync(directory, { recursive: true, force: true });
});

// In the order in which MyContexts sends them.
async function upload(size, key) {
  const form = new FormData();
  form.append('file', new File([new Uint8Array(size)], 'photo.png'));
  if (key) form.append('sharedfileserverkey', key);
  const response = await fetch(url, { method: 'POST', body: form });
  return [response.status, await response.json()];
}

test('a file is relayed for a known key only', async () => {
  assert.deepEqual(await upload(1024 * 1024, 'known'), [201, { megaUrl: 'photo.png:1048576' }]);
  assert.equal((await upload(10, 'unknown'))[1].error, 3);
  assert.equal((await upload(10))[1].error, 1);
});

test('a file that is too large, or a request that makes no sense, is refused and the service goes on', async () => {
  assert.deepEqual(await upload(1024 * 1024 + 1, 'known'), [413, { error: 8, message: 'A file can be at most 1 MB.' }]);
  const headers = { 'content-type': 'multipart/form-data; boundary=x' };
  for (const body of ['nonsense', '--x\r\nContent-Disposition: form-data; name="a[b][c][d]"\r\n\r\n1', '--x\r\n\r\n']) {
    const response = await fetch(url, { method: 'POST', headers, body });
    assert.ok([202, 400].includes(response.status), `${response.status} for ${body}`);
  }
  assert.deepEqual(await upload(10, 'known'), [201, { megaUrl: 'photo.png:10' }]);
  assert.equal(server.exitCode, null);
});
