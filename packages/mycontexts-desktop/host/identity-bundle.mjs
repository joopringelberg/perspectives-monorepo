// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { webcrypto } from "node:crypto";
import { TextDecoder, TextEncoder } from "node:util";

const { subtle } = webcrypto;
const encoder = new TextEncoder();
const decoder = new TextDecoder("utf-8", { fatal: true });
const MAX_BUNDLE_BYTES = 65536;

function accountFor(userId) {
  if (typeof userId !== "string" || !userId || encoder.encode(userId).length > 1024 ||
    [...userId].some(char => char.codePointAt(0) < 32 || (char.codePointAt(0) >= 127 && char.codePointAt(0) <= 159))) {
    throw new Error("Invalid identity account");
  }
  return userId;
}

function copyJwk(value, fields) {
  if (!value || typeof value !== "object" || Array.isArray(value)) {
    throw new Error("Invalid identity key material");
  }
  const result = {};
  for (const field of fields) {
    if (typeof value[field] !== "string" || !value[field]) {
      throw new Error("Invalid identity key material");
    }
    result[field] = value[field];
  }
  return result;
}

function normalize(userId, keys) {
  if (!keys || typeof keys !== "object") throw new Error("Invalid identity key material");
  return {
    version: 1,
    userId,
    signingPublicKey: copyJwk(keys.signingPublicKey, ["kty", "crv", "x", "y"]),
    signingPrivateKey: copyJwk(keys.signingPrivateKey, ["kty", "crv", "x", "y", "d"]),
    transportPublicKey: copyJwk(keys.transportPublicKey, ["kty", "n", "e"]),
    transportPrivateKey: copyJwk(keys.transportPrivateKey, ["kty", "n", "e", "d", "p", "q", "dp", "dq", "qi"]),
  };
}

async function importAndVerify(bundle) {
  let signingPublicKey, signingPrivateKey, transportPublicKey, transportPrivateKey;
  try {
    [signingPublicKey, signingPrivateKey, transportPublicKey, transportPrivateKey] = await Promise.all([
      subtle.importKey("jwk", bundle.signingPublicKey, { name: "ECDSA", namedCurve: "P-384" }, true, ["verify"]),
      subtle.importKey("jwk", bundle.signingPrivateKey, { name: "ECDSA", namedCurve: "P-384" }, false, ["sign"]),
      subtle.importKey("jwk", bundle.transportPublicKey, { name: "RSA-OAEP", hash: "SHA-256" }, true, ["encrypt"]),
      subtle.importKey("jwk", bundle.transportPrivateKey, { name: "RSA-OAEP", hash: "SHA-256" }, false, ["decrypt"]),
    ]);
    const challenge = webcrypto.getRandomValues(new Uint8Array(32));
    const signature = await subtle.sign({ name: "ECDSA", hash: "SHA-384" }, signingPrivateKey, challenge);
    if (!await subtle.verify({ name: "ECDSA", hash: "SHA-384" }, signingPublicKey, signature, challenge)) {
      throw new Error("Signing key mismatch");
    }
    const encrypted = await subtle.encrypt({ name: "RSA-OAEP" }, transportPublicKey, challenge);
    const decrypted = new Uint8Array(await subtle.decrypt({ name: "RSA-OAEP" }, transportPrivateKey, encrypted));
    if (decrypted.length !== challenge.length || !decrypted.every((byte, index) => byte === challenge[index])) {
      throw new Error("Transport key mismatch");
    }
  } catch {
    throw new Error("Invalid or mismatched identity key material");
  }
  return { signingPublicKey, signingPrivateKey, transportPublicKey, transportPrivateKey };
}

// Checks that both key pairs match and returns CryptoKeys whose private parts cannot be exported.
export async function importIdentity(userId, keys) {
  return importAndVerify(normalize(accountFor(userId), keys));
}

export async function provisionIdentity(store, userId, keys) {
  const account = accountFor(userId);
  const bundle = normalize(account, keys);
  await importAndVerify(bundle);
  const bytes = encoder.encode(JSON.stringify(bundle));
  if (bytes.length > MAX_BUNDLE_BYTES) throw new Error("Identity bundle exceeds size limit");
  await store.writeOnce(account, bytes);
}

export async function loadIdentity(store, userId) {
  const account = accountFor(userId);
  const bytes = await store.read(account);
  if (!(bytes instanceof Uint8Array) || bytes.length === 0 || bytes.length > MAX_BUNDLE_BYTES) {
    throw new Error("Invalid stored identity bundle");
  }
  let bundle;
  try {
    bundle = JSON.parse(decoder.decode(bytes));
  } catch {
    throw new Error("Invalid stored identity bundle");
  }
  if (!bundle || bundle.version !== 1 || bundle.userId !== account) {
    throw new Error("Stored identity does not match the requested account");
  }
  return importAndVerify(normalize(account, bundle));
}
