// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later
//
// Run from perspectives-core after compiling and bundling Test.OriginFilteredPerspectiveSync:
//   NODE_EXTRA_CA_CERTS="$(mkcert -CAROOT)/rootCA.pem" node test/originFilteredPerspectiveSyncRunner.mjs

import fs from 'node:fs';
import path from 'node:path';
import { syncBuiltinESMExports } from 'node:module';
import { pathToFileURL, fileURLToPath } from 'node:url';

const root = process.cwd();
const sharedTemp = path.resolve(root, '../../temp2');
for (const peer of ['alice', 'bob']) {
  const dir = path.join(root, 'test/pdr-snapshot/newdeltas', peer);
  const marker = path.join(dir, 'snapshot.complete');
  if (!fs.existsSync(marker)) throw new Error(`Required clean snapshot missing: ${marker}`);
  const markerContents = fs.readFileSync(marker, 'utf8');
  const suffixes = ['_entities', '_post', '_models', '_invertedqueries', '_deltastore', '_resourceversions'];
  if (markerContents.trim() !== 'done') {
    const manifest = JSON.parse(markerContents);
    if (manifest.version !== 2 || manifest.systemIdentifier !== `${peer}_macbook` || manifest.perspectivesUser !== peer) {
      throw new Error(`Invalid snapshot identity: ${marker}`);
    }
    suffixes.push('_pendingtransactions', '_peerdelivery', '_causal', '_quarantinedtransactions');
  }
  const names = [
    'snapshot.complete', 'keypair.json',
    ...suffixes.map(suffix => `${peer}_macbook${suffix}.json`),
  ];
  for (const name of names) {
    if (!fs.existsSync(path.join(dir, name))) {
      throw new Error(`Required clean snapshot missing: ${path.join(dir, name)}`);
    }
  }
}

// Several runtime dependencies use relative filesystem paths. Keep them away
// from the workspace and block accidental access to its shared temp directory.
const sandbox = path.join(root, `.origin-filtered-sync-${process.pid}`);
fs.mkdirSync(sandbox);
fs.mkdirSync(path.join(sandbox, 'a', 'b'), { recursive: true });
const cwd = path.join(sandbox, 'a', 'b');
fs.symlinkSync(path.join(root, 'test'), path.join(cwd, 'test'), 'dir');
process.chdir(cwd);
process.env.PERSPECTIVES_KEYVAL_STORE = '';

function guard(value) {
  if (typeof value !== 'string' && !Buffer.isBuffer(value) && !(value instanceof URL)) return;
  const candidate = value instanceof URL ? fileURLToPath(value) : value.toString();
  const resolved = path.resolve(candidate);
  if (resolved === sharedTemp || resolved.startsWith(`${sharedTemp}${path.sep}`)) {
    throw new Error(`Refusing access to shared directory: ${resolved}`);
  }
}

const names = [
  'access', 'accessSync', 'appendFile', 'appendFileSync', 'copyFile', 'copyFileSync',
  'cp', 'cpSync', 'exists', 'existsSync', 'lstat', 'lstatSync', 'mkdir', 'mkdirSync',
  'open', 'openSync', 'readdir', 'readdirSync', 'readFile', 'readFileSync',
  'readlink', 'readlinkSync', 'realpath', 'realpathSync', 'rename', 'renameSync',
  'rm', 'rmSync', 'rmdir', 'rmdirSync', 'stat', 'statSync', 'unlink', 'unlinkSync',
  'writeFile', 'writeFileSync',
];
for (const target of [fs, fs.promises]) {
  for (const name of names) {
    const original = target[name];
    if (typeof original !== 'function') continue;
    target[name] = function (...args) {
      guard(args[0]);
      if (/^(copyFile|cp|rename)/.test(name)) guard(args[1]);
      return original.apply(this, args);
    };
  }
}
syncBuiltinESMExports();
process.on('exit', () => {
  process.chdir(root);
  fs.rmSync(sandbox, { recursive: true, force: true });
});

await import(pathToFileURL(path.join(root, 'dist/test.originFilteredPerspectiveSync.node.js')).href);
