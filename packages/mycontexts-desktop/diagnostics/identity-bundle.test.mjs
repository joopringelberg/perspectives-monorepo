import assert from "node:assert/strict";
import { generateKeyPairSync, webcrypto } from "node:crypto";
import test from "node:test";
import { TextEncoder } from "node:util";
import { loadIdentity, provisionIdentity } from "./sidecar/identity-bundle.mjs";

function keys() {
  const signing = generateKeyPairSync("ec", { namedCurve: "secp384r1" });
  const transport = generateKeyPairSync("rsa", { modulusLength: 2048 });
  return {
    signingPublicKey: signing.publicKey.export({ format: "jwk" }),
    signingPrivateKey: signing.privateKey.export({ format: "jwk" }),
    transportPublicKey: transport.publicKey.export({ format: "jwk" }),
    transportPrivateKey: transport.privateKey.export({ format: "jwk" }),
  };
}

function memoryStore() {
  const entries = new Map();
  return {
    async writeOnce(account, value) {
      if (entries.has(account)) throw new Error("Identity already exists");
      entries.set(account, Uint8Array.from(value));
    },
    async read(account) {
      if (!entries.has(account)) throw new Error("Identity missing");
      return entries.get(account);
    },
  };
}

test("provisioned identity reloads with non-extractable private keys and cannot be replaced", async () => {
  const store = memoryStore();
  const original = keys();
  await provisionIdentity(store, "alice", original);
  const loaded = await loadIdentity(store, "alice");
  assert.equal(loaded.signingPrivateKey.extractable, false);
  assert.equal(loaded.transportPrivateKey.extractable, false);
  await assert.rejects(provisionIdentity(store, "alice", keys()), /already exists/);
  assert.deepEqual(await webcrypto.subtle.exportKey("jwk", (await loadIdentity(store, "alice")).signingPublicKey), {
    ...original.signingPublicKey, key_ops: ["verify"], ext: true,
  });
  await assert.rejects(loadIdentity(store, "other"), /missing/);
});

test("mismatched and corrupt identities fail without provisioning", async () => {
  const store = memoryStore();
  const original = keys();
  const other = keys();
  await assert.rejects(provisionIdentity(store, "alice", { ...original, signingPublicKey: other.signingPublicKey }), /mismatched/);
  await assert.rejects(provisionIdentity(store, "alice", { ...original, transportPublicKey: other.transportPublicKey }), /mismatched/);
  await assert.rejects(loadIdentity(store, "alice"), /missing/);
  await assert.rejects(loadIdentity({ read: async () => new TextEncoder().encode("{secret") }, "alice"), /^Error: Invalid stored identity bundle$/);
  await assert.rejects(loadIdentity({ read: async () => new TextEncoder().encode(JSON.stringify({ version: 1, userId: "other" })) }, "alice"), /does not match/);
});
