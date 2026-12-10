// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2024 Joop Ringelberg (joopringelberg@gmail.com)
// SPDX-License-Identifier: GPL-3.0-or-later
// END LICENSE

import {
  constants,
  createDecipheriv,
  createPrivateKey,
  KeyObject,
  privateDecrypt,
} from 'crypto';
import { readFileSync, statSync } from 'fs';
import { resolve } from 'path';
import { TransactionForPeer } from './types';

interface EncryptedTransactionForPeer {
  author: string;
  perspectivesSystem: string;
  timeStamp: string;
  encryptedDeltas: {
    ciphertext: string;
    iv: string;
    wrappedKeys: Array<{ recipient: string; wrappedKey: string }>;
  };
  publicKeys: Record<string, unknown>;
}

function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function decodeBase64(value: string, field: string): Buffer {
  if (
    value.length === 0 ||
    !/^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=)?$/.test(value)
  ) {
    throw new Error(`Encrypted transaction has invalid ${field}`);
  }
  const decoded = Buffer.from(value, 'base64');
  if (decoded.toString('base64') !== value) {
    throw new Error(`Encrypted transaction has invalid ${field}`);
  }
  return decoded;
}

/**
 * Load the TCP's RSA-OAEP private keys from JWK files. On POSIX systems these
 * files must not be readable by group or other users.
 */
export function loadTransportPrivateKeys(files: string[]): KeyObject[] {
  return files.map((file) => {
    const filePath = resolve(file);
    const stat = statSync(filePath);
    if (process.platform !== 'win32' && (stat.mode & 0o077) !== 0) {
      throw new Error(`Transport private key file must have owner-only permissions: ${filePath}`);
    }

    const jwk = JSON.parse(readFileSync(filePath, 'utf8')) as Record<string, unknown>;
    const key = createPrivateKey({ key: jwk, format: 'jwk' });
    if (key.asymmetricKeyType !== 'rsa') {
      throw new Error(`Transport private key must be an RSA JWK: ${filePath}`);
    }
    return key;
  });
}

/**
 * Decrypt the current PDR AES-GCM/RSA-OAEP envelope and validate its plaintext
 * transaction. History requests addressed to the TCP are intentionally ignored.
 */
export function decryptTransactionMessage(
  rawJson: string,
  recipientId: string,
  universeEpoch: string,
  causalEpoch: string,
  privateKeys: KeyObject[],
): TransactionForPeer | null {
  const envelopeValue: unknown = JSON.parse(rawJson);
  if (!isRecord(envelopeValue)) {
    throw new Error('Incoming message is not an encrypted transaction object');
  }

  const encrypted = envelopeValue as unknown as EncryptedTransactionForPeer;
  if (
    typeof encrypted.author !== 'string' ||
    typeof encrypted.perspectivesSystem !== 'string' ||
    typeof encrypted.timeStamp !== 'string' ||
    !isRecord(encrypted.encryptedDeltas) ||
    typeof encrypted.encryptedDeltas.ciphertext !== 'string' ||
    typeof encrypted.encryptedDeltas.iv !== 'string' ||
    !Array.isArray(encrypted.encryptedDeltas.wrappedKeys) ||
    !isRecord(encrypted.publicKeys)
  ) {
    throw new Error('Incoming message does not match EncryptedTransactionForPeer');
  }

  const recipientKeys = encrypted.encryptedDeltas.wrappedKeys.filter(
    (entry) =>
      isRecord(entry) &&
      entry.recipient === recipientId &&
      typeof entry.wrappedKey === 'string',
  );
  if (recipientKeys.length !== 1) {
    throw new Error(`Expected one wrapped content key for recipient "${recipientId}"`);
  }
  if (privateKeys.length === 0) {
    throw new Error('No transport private keys are configured');
  }

  const iv = decodeBase64(encrypted.encryptedDeltas.iv, 'IV');
  const ciphertext = decodeBase64(encrypted.encryptedDeltas.ciphertext, 'ciphertext');
  const wrappedKey = decodeBase64(recipientKeys[0].wrappedKey, 'wrapped key');
  if (iv.length !== 12 || ciphertext.length <= 16) {
    throw new Error('Encrypted transaction has an invalid AES-GCM payload');
  }

  let contentKey: Buffer | undefined;
  for (const privateKey of privateKeys) {
    try {
      contentKey = privateDecrypt(
        {
          key: privateKey,
          padding: constants.RSA_PKCS1_OAEP_PADDING,
          oaepHash: 'sha256',
        },
        wrappedKey,
      );
      break;
    } catch {
      // A retained key from a previous rotation may be needed for this message.
    }
  }
  if (!contentKey) {
    throw new Error('No configured transport private key can decrypt this message');
  }
  if (contentKey.length !== 32) {
    throw new Error('Encrypted transaction content key is not AES-256');
  }

  const decipher = createDecipheriv('aes-256-gcm', contentKey, iv);
  decipher.setAuthTag(ciphertext.subarray(ciphertext.length - 16));
  const plaintext = Buffer.concat([
    decipher.update(ciphertext.subarray(0, ciphertext.length - 16)),
    decipher.final(),
  ]).toString('utf8');

  const transactionValue: unknown = JSON.parse(plaintext);
  if (!isRecord(transactionValue)) {
    throw new Error('Decrypted payload is not a transaction object');
  }
  if ('historyRequest' in transactionValue) {
    return null;
  }

  if (
    typeof transactionValue.author !== 'string' ||
    typeof transactionValue.perspectivesSystem !== 'string' ||
    typeof transactionValue.timeStamp !== 'string' ||
    typeof transactionValue.universeEpoch !== 'string' ||
    typeof transactionValue.causalEpoch !== 'string' ||
    !Array.isArray(transactionValue.deltas) ||
    !isRecord(transactionValue.publicKeys)
  ) {
    throw new Error('Decrypted payload does not match the current TransactionForPeer format');
  }
  if (
    transactionValue.author !== encrypted.author ||
    transactionValue.perspectivesSystem !== encrypted.perspectivesSystem ||
    transactionValue.timeStamp !== encrypted.timeStamp
  ) {
    throw new Error('Encrypted and decrypted transaction metadata do not match');
  }
  if (transactionValue.universeEpoch !== universeEpoch) {
    throw new Error(`Transaction is outside the configured universe epoch "${universeEpoch}"`);
  }
  if (transactionValue.causalEpoch !== causalEpoch) {
    throw new Error(`Transaction is outside the configured causal epoch "${causalEpoch}"`);
  }

  return transactionValue as unknown as TransactionForPeer;
}
