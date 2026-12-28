import { loadIdentity } from "../../host/identity-bundle.mjs";

const KEY_SUFFIXES = new Map([
  ["_publicKey", "signingPublicKey"],
  ["_privateKey", "signingPrivateKey"],
  ["_transportPublicKey", "transportPublicKey"],
  ["_transportPrivateKey", "transportPrivateKey"],
]);

export function createIdentityKeyValueProvider(vault, account, metadata) {
  if (typeof globalThis.CryptoKey !== "function") throw new Error("Node CryptoKey support is required");
  if (!metadata || !["get", "set", "del"].every(method => typeof metadata[method] === "function")) {
    throw new TypeError("Expected an installation metadata store");
  }
  function keyName(key) {
    if (typeof key !== "string") throw new TypeError("Expected a string key");
    for (const [suffix, name] of KEY_SUFFIXES) {
      if (key.endsWith(suffix)) {
        if (key !== account + suffix) throw new Error("Identity account mismatch");
        return name;
      }
    }
    return null;
  }
  return {
    async get(key) {
      const name = keyName(key);
      return name ? (await loadIdentity(vault, account))[name] : metadata.get(key);
    },
    async set(key, value) {
      if (keyName(key) || value instanceof globalThis.CryptoKey) {
        throw new Error("Identity keys must be provisioned as a bundle");
      }
      return metadata.set(key, value);
    },
    async del(key) {
      if (keyName(key)) throw new Error("Identity key deletion requires an explicit recovery workflow");
      return metadata.del(key);
    },
    async clear() {
      throw new Error("Clearing an installation requires an explicit recovery workflow");
    },
  };
}
