const assert = require('node:assert/strict');
const { mkdtempSync, rmSync, writeFileSync, chmodSync } = require('node:fs');
const { tmpdir } = require('node:os');
const { join } = require('node:path');
const {
  constants,
  createCipheriv,
  generateKeyPairSync,
  publicEncrypt,
  randomBytes,
} = require('node:crypto');
const { test } = require('node:test');
const {
  decryptTransactionMessage,
  loadTransportPrivateKeys,
} = require('../dist/transport.js');

const recipientId = 'tcp-onlooker-user';
const universeEpoch = 'perspectives-universe-2';
const causalEpoch = 'perspectives-causal-1';

function makeKeyPair() {
  const pair = generateKeyPairSync('rsa', { modulusLength: 2048 });
  return {
    privateKey: pair.privateKey,
    privateJwk: pair.privateKey.export({ format: 'jwk' }),
    publicKey: pair.publicKey,
  };
}

function makeMessage(publicKey, payload, recipient = recipientId) {
  const contentKey = randomBytes(32);
  const iv = randomBytes(12);
  const cipher = createCipheriv('aes-256-gcm', contentKey, iv);
  const ciphertext = Buffer.concat([
    cipher.update(JSON.stringify(payload), 'utf8'),
    cipher.final(),
    cipher.getAuthTag(),
  ]);
  const wrappedKey = publicEncrypt(
    {
      key: publicKey,
      padding: constants.RSA_PKCS1_OAEP_PADDING,
      oaepHash: 'sha256',
    },
    contentKey,
  );
  return JSON.stringify({
    author: payload.author ?? 'history-service',
    perspectivesSystem: payload.perspectivesSystem ?? 'tcp-system',
    timeStamp: payload.timeStamp ?? '2026-12-08T00:00:00.000Z',
    encryptedDeltas: {
      ciphertext: ciphertext.toString('base64'),
      iv: iv.toString('base64'),
      wrappedKeys: [
        { recipient, wrappedKey: wrappedKey.toString('base64') },
      ],
    },
    publicKeys: {},
  });
}

function makeTransaction() {
  return {
    universeEpoch: 'perspectives-universe-2',
    causalEpoch,
    author: 'author',
    perspectivesSystem: 'tcp-system',
    timeStamp: '2026-12-08T00:00:00.000Z',
    deltas: [],
    publicKeys: {},
  };
}

test('decrypts and validates a current encrypted peer transaction', () => {
  const pair = makeKeyPair();
  const transaction = makeTransaction();
  const message = makeMessage(pair.publicKey, transaction);

  assert.deepEqual(
    decryptTransactionMessage(message, recipientId, universeEpoch, causalEpoch, [
      pair.privateKey,
    ]),
    transaction,
  );
});

test('retained transport keys allow messages sent before key rotation to decrypt', () => {
  const oldPair = makeKeyPair();
  const currentPair = makeKeyPair();
  const transaction = makeTransaction();
  const message = makeMessage(oldPair.publicKey, transaction);

  assert.deepEqual(
    decryptTransactionMessage(
      message,
      recipientId,
      universeEpoch,
      causalEpoch,
      [currentPair.privateKey, oldPair.privateKey],
    ),
    transaction,
  );
});

test('rejects a message without a wrapped key for this Onlooker identity', () => {
  const pair = makeKeyPair();
  const message = makeMessage(pair.publicKey, makeTransaction(), 'another-user');

  assert.throws(
    () =>
      decryptTransactionMessage(message, recipientId, universeEpoch, causalEpoch, [
        pair.privateKey,
      ]),
    /wrapped content key for recipient/,
  );
});

test('rejects corrupted authenticated ciphertext', () => {
  const pair = makeKeyPair();
  const message = JSON.parse(makeMessage(pair.publicKey, makeTransaction()));
  const bytes = Buffer.from(message.encryptedDeltas.ciphertext, 'base64');
  bytes[0] ^= 1;
  message.encryptedDeltas.ciphertext = bytes.toString('base64');

  assert.throws(
    () =>
      decryptTransactionMessage(
        JSON.stringify(message),
        recipientId,
        universeEpoch,
        causalEpoch,
        [pair.privateKey],
      ),
  );
});

test('ignores decrypted history requests rather than projecting them', () => {
  const pair = makeKeyPair();
  const message = makeMessage(pair.publicKey, {
    historyRequest: { author: 'peer', signature: 'unused-by-the-TCP' },
  });

  assert.equal(
    decryptTransactionMessage(message, recipientId, universeEpoch, causalEpoch, [
      pair.privateKey,
    ]),
    null,
  );
});

test('rejects transactions from another Perspectives epoch', () => {
  const pair = makeKeyPair();
  const transaction = makeTransaction();
  transaction.universeEpoch = 'old-universe';
  const message = makeMessage(pair.publicKey, transaction);

  assert.throws(
    () =>
      decryptTransactionMessage(
        message,
        recipientId,
        universeEpoch,
        causalEpoch,
        [pair.privateKey],
      ),
    /outside the configured universe epoch/,
  );
});

test('loads owner-only RSA JWK files', () => {
  const pair = makeKeyPair();
  const directory = mkdtempSync(join(tmpdir(), 'perspectives-tcp-'));
  const keyPath = join(directory, 'transport-private.jwk');
  try {
    writeFileSync(keyPath, JSON.stringify(pair.privateJwk), { mode: 0o600 });
    chmodSync(keyPath, 0o600);
    assert.equal(loadTransportPrivateKeys([keyPath]).length, 1);
  } finally {
    rmSync(directory, { recursive: true, force: true });
  }
});
