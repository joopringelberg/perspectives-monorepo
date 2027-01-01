// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

const KEY_NAMES = new Map([
  ["_publicKey", "signingPublicKey"],
  ["_privateKey", "signingPrivateKey"],
  ["_transportPublicKey", "transportPublicKey"],
  ["_transportPrivateKey", "transportPrivateKey"],
]);

export function identityKey(key) {
  if (typeof key !== "string" || !key) throw new TypeError("Expected a string key");
  for (const [suffix, name] of KEY_NAMES) {
    if (key.endsWith(suffix)) return { account: key.slice(0, -suffix.length), name };
  }
  return undefined;
}

export function holdsKeyMaterial(value) {
  if (value instanceof globalThis.CryptoKey) return true;
  if (!value || typeof value !== "object") return false;
  return ("kty" in value && "d" in value) || Object.values(value).some(holdsKeyMaterial);
}

// Identity keys come from the caller and are kept in memory only; everything else goes into the file.
// identity is { account, keys }; both are undefined until the keys are known.
export function createKeyValues(file, identity) {
  return {
    async get(key) {
      const wanted = identityKey(key);
      if (!wanted) return file.getValue(key);
      if (!identity.keys) return undefined;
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

// What windows may do: no access to identity keys, and no clearing of an installation.
export function createWindowKeyValues(values) {
  const withoutKeys = operation => async (key, ...rest) => {
    if (identityKey(key)) throw new Error("Identity keys are not available to windows");
    return operation(key, ...rest);
  };
  return { get: withoutKeys(values.get), set: withoutKeys(values.set), del: withoutKeys(values.del) };
}
