// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

const KEY_NAMES = new Map([
  ["_publicKey", "signingPublicKey"],
  ["_privateKey", "signingPrivateKey"],
  ["_transportPublicKey", "transportPublicKey"],
  ["_transportPrivateKey", "transportPrivateKey"],
]);

function identityKey(key) {
  if (typeof key !== "string" || !key) throw new TypeError("Expected a string key");
  for (const [suffix, name] of KEY_NAMES) {
    if (key.endsWith(suffix)) return { account: key.slice(0, -suffix.length), name };
  }
  return undefined;
}

function holdsKeyMaterial(value) {
  if (value instanceof globalThis.CryptoKey) return true;
  if (!value || typeof value !== "object") return false;
  return ("kty" in value && "d" in value) || Object.values(value).some(holdsKeyMaterial);
}

// Identity keys come from the caller and are kept in memory only; everything else goes into the file.
export function createKeyValues(file, identity) {
  return {
    async get(key) {
      const wanted = identityKey(key);
      if (!wanted) return file.getValue(key);
      if (wanted.account !== identity.account) throw new Error("These keys belong to another account");
      return identity.keys[wanted.name];
    },
    async set(key, value) {
      if (identityKey(key) || holdsKeyMaterial(value)) throw new Error("Identity keys are not stored in the installation file");
      if (value === undefined) return file.deleteValue(key);
      const text = JSON.stringify(value);
      if (text === undefined) throw new TypeError(`The value of ${key} cannot be stored`);
      file.setValue(key, text);
    },
    async del(key) {
      if (identityKey(key)) throw new Error("Identity keys cannot be deleted here");
      file.deleteValue(key);
    },
    async clear() {
      file.clearValues();
    },
  };
}
