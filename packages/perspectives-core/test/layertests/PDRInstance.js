// Returns an Effect (Promise Unit) suitable for PureScript's Control.Promise.toAffE.
// SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { get as idbGet, set as idbSet } from 'idb-keyval';
import { existsSync, mkdirSync, readFileSync, readdirSync } from 'fs';
import { writeFile, readFile, rename, rm } from 'fs/promises';
import PouchDB from 'pouchdb-core';
import PouchDBMemoryAdapter from 'pouchdb-adapter-memory';

// Ensure the memory adapter is registered (idempotent — safe to call multiple times).
PouchDB.plugin(PouchDBMemoryAdapter);

// Generates a fresh ECDSA P-384 signing keypair and RSA-OAEP transport keypair
// and stores them in the IDB stub.
//
// Generating fresh keys each test run guarantees that sign + verify use a
// matching pair, without any dependency on a stored keypair file.
export function loadKeypairImpl(guid) {
  return function () {
    return (async () => {
      const keyPair = await crypto.subtle.generateKey(
        { name: 'ECDSA', namedCurve: 'P-384' },
        true,
        ['sign', 'verify']
      );
      const transportKeyPair = await crypto.subtle.generateKey(
        {
          name: 'RSA-OAEP',
          modulusLength: 4096,
          publicExponent: new Uint8Array([1, 0, 1]),
          hash: 'SHA-256'
        },
        true,
        ['encrypt', 'decrypt']
      );
      await idbSet(guid + '_privateKey', keyPair.privateKey);
      await idbSet(guid + '_publicKey', keyPair.publicKey);
      await idbSet(guid + '_transportPrivateKey', transportKeyPair.privateKey);
      await idbSet(guid + '_transportPublicKey', transportKeyPair.publicKey);
    })();
  };
}

// ---------------------------------------------------------------------------
// PDR SNAPSHOT / RESTORE
// ---------------------------------------------------------------------------

// Strips revision metadata that would cause conflicts when inserting into a
// fresh PouchDB database. Mirrors the copyableDoc helper in persistenceAPI.node.js.
function stripRevision(doc) {
  const { _rev, _revisions, _conflicts, _deleted_conflicts, _local_seq, ...rest } = doc;
  return rest;
}

const legacySuffixes = ['_entities', '_post', '_models', '_invertedqueries', '_deltastore', '_resourceversions'];
const recoverySuffixes = [...legacySuffixes, '_pendingtransactions', '_peerdelivery', '_causal', '_quarantinedtransactions'];

function validSnapshotIdentity(systemIdentifier, perspectivesUser) {
  return typeof systemIdentifier === 'string' && systemIdentifier.length > 0 &&
    !/[\\/]/.test(systemIdentifier) &&
    typeof perspectivesUser === 'string' && perspectivesUser.length > 0;
}

// Test-only snapshots omit tombstones, conflict branches and revision history.
export function snapshotPDRImpl(systemIdentifier) {
  return function (perspectivesUser) {
    return function (snapshotDir) {
      return function () {
        return (async () => {
          if (!validSnapshotIdentity(systemIdentifier, perspectivesUser)) throw new Error('Invalid test snapshot identity');
          mkdirSync(snapshotDir, { recursive: true });
          await rm(`${snapshotDir}/snapshot.complete`, { force: true });

          for (const suffix of recoverySuffixes) {
            const dbName = systemIdentifier + suffix;
            const db = new PouchDB(dbName, { adapter: 'memory' });
            try {
              const result = await db.allDocs({ include_docs: true, attachments: true, binary: false });
              if (result.rows.some(row => !row.doc)) {
                throw new Error(`Missing document body in test snapshot: ${dbName}`);
              }
              const docs = result.rows.map(row => row.doc).filter(doc => !doc._deleted);
              await writeFile(
                `${snapshotDir}/${dbName}.json`,
                JSON.stringify(docs, null, 2),
                'utf8'
              );
            } finally {
              await db.close();
            }
          }

          // Export the installation keypairs as JWK so they survive process restarts.
          const privateKey = await idbGet(perspectivesUser + '_privateKey');
          const publicKey = await idbGet(perspectivesUser + '_publicKey');
          const transportPrivateKey = await idbGet(perspectivesUser + '_transportPrivateKey');
          const transportPublicKey = await idbGet(perspectivesUser + '_transportPublicKey');
          if (privateKey && publicKey && transportPrivateKey && transportPublicKey) {
            const privateJwk = await crypto.subtle.exportKey('jwk', privateKey);
            const publicJwk = await crypto.subtle.exportKey('jwk', publicKey);
            const transportPrivateJwk = await crypto.subtle.exportKey('jwk', transportPrivateKey);
            const transportPublicJwk = await crypto.subtle.exportKey('jwk', transportPublicKey);
            await writeFile(
              `${snapshotDir}/keypair.json`,
              JSON.stringify({ privateJwk, publicJwk, transportPrivateJwk, transportPublicJwk }, null, 2),
              'utf8'
            );
            const temporaryMarker = `${snapshotDir}/snapshot.complete.${crypto.randomUUID()}.tmp`;
            try {
              await writeFile(temporaryMarker, JSON.stringify({ version: 2, systemIdentifier, perspectivesUser }), { flag: 'wx' });
              await rename(temporaryMarker, `${snapshotDir}/snapshot.complete`);
            } finally {
              await rm(temporaryMarker, { force: true });
            }
          } else {
            throw new Error('Test snapshot keypair is missing');
          }
        })();
      };
    };
  };
}

// Restore test databases and synthetic keys from a snapshot previously created
// by snapshotPDRImpl. Legacy test snapshots have only six databases.
//
// The databases must NOT have been written to between process start and this
// call. `bulkDocs` with stripped `_rev` values inserts every document as a
// fresh revision-1 entry.  Design documents are restored and their view
// indexes are rebuilt automatically by PouchDB on first query.
//
// PureScript type: String -> String -> String -> Effect (Promise Unit)
//   args: systemIdentifier, perspectivesUser, snapshotDir
export function restoreSnapshotImpl(systemIdentifier) {
  return function (perspectivesUser) {
    return function (snapshotDir) {
      return function () {
        return (async () => {
          if (!validSnapshotIdentity(systemIdentifier, perspectivesUser)) throw new Error('Invalid test snapshot identity');
          if (!snapshotExistsImpl(snapshotDir)()) throw new Error('Incomplete test snapshot');
          const marker = readSnapshotMarker(snapshotDir);
          if (marker.version === 2 &&
              (marker.systemIdentifier !== systemIdentifier || marker.perspectivesUser !== perspectivesUser)) {
            throw new Error('Test snapshot identity mismatch');
          }
          const suffixes = marker.version === 2 ? recoverySuffixes : legacySuffixes;
          const documents = await Promise.all(suffixes.map(async suffix => {
            const docs = JSON.parse(await readFile(`${snapshotDir}/${systemIdentifier + suffix}.json`, 'utf8'));
            if (!Array.isArray(docs)) throw new Error(`Invalid test snapshot database: ${suffix}`);
            return docs.map(stripRevision);
          }));
          const keypairJson = JSON.parse(
            await readFile(`${snapshotDir}/keypair.json`, 'utf8')
          );
          const { privateJwk, publicJwk, transportPrivateJwk, transportPublicJwk } = keypairJson;
          const privateKey = await crypto.subtle.importKey(
            'jwk', privateJwk,
            { name: 'ECDSA', namedCurve: 'P-384' },
            true, ['sign']
          );
          const publicKey = await crypto.subtle.importKey(
            'jwk', publicJwk,
            { name: 'ECDSA', namedCurve: 'P-384' },
            true, ['verify']
          );
          const transportPrivateKey = await crypto.subtle.importKey(
            'jwk', transportPrivateJwk,
            { name: 'RSA-OAEP', hash: 'SHA-256' },
            true, ['decrypt']
          );
          const transportPublicKey = await crypto.subtle.importKey(
            'jwk', transportPublicJwk,
            { name: 'RSA-OAEP', hash: 'SHA-256' },
            true, ['encrypt']
          );
          for (let i = 0; i < suffixes.length; i++) {
            const db = new PouchDB(systemIdentifier + suffixes[i], { adapter: 'memory' });
            try {
              if (documents[i].length > 0) {
                const results = await db.bulkDocs(documents[i]);
                if (results.some(result => result.error)) throw new Error(`Test snapshot restore failed: ${suffixes[i]}`);
              }
            } finally {
              await db.close();
            }
          }
          await idbSet(perspectivesUser + '_privateKey', privateKey);
          await idbSet(perspectivesUser + '_publicKey', publicKey);
          await idbSet(perspectivesUser + '_transportPrivateKey', transportPrivateKey);
          await idbSet(perspectivesUser + '_transportPublicKey', transportPublicKey);
        })();
      };
    };
  };
}

// Destroy the test databases belonging to `systemIdentifier`.
//
// The memory adapter (memdown) keeps all databases in a process-wide store keyed
// by name, so databases outlive the PDR instance that created them. Without this,
// a later PDR instance for the same user would silently reopen the previous
// instance's databases (e.g. `setupUser` would find model:System already
// installed and skip creating the initial instances).
//
// PureScript type: String -> Effect (Promise Unit)
export function destroyUserDatabasesImpl(systemIdentifier) {
  return function () {
    return (async () => {
      for (const suffix of recoverySuffixes) {
        await new PouchDB(systemIdentifier + suffix, { adapter: 'memory' }).destroy();
      }
    })();
  };
}

// Returns true iff a completed snapshot exists at `snapshotDir`.
// Checks for the sentinel file written last by snapshotPDRImpl and the files
// required by the current snapshot layout.
//
// PureScript type: String -> Effect Boolean
function readSnapshotMarker(snapshotDir) {
  const contents = readFileSync(`${snapshotDir}/snapshot.complete`, 'utf8');
  if (contents.trim() === 'done') return { version: 1 };
  try {
    const marker = JSON.parse(contents);
    if (marker?.version === 2 && validSnapshotIdentity(marker.systemIdentifier, marker.perspectivesUser)) {
      return marker;
    }
  } catch (error) {
    if (!(error instanceof SyntaxError)) throw error;
  }
  return null;
}

export function snapshotExistsImpl(snapshotDir) {
  return function () {
    if (!existsSync(snapshotDir)) return false;
    const files = new Set(readdirSync(snapshotDir));
    if (!files.has('snapshot.complete') || !files.has('keypair.json')) return false;
    const marker = readSnapshotMarker(snapshotDir);
    if (!marker) return false;
    return marker.version === 2
      ? recoverySuffixes.every(suffix => files.has(`${marker.systemIdentifier}${suffix}.json`))
      : legacySuffixes.every(suffix => Array.from(files).some(file => file.endsWith(`${suffix}.json`)));
  };
}