import assert from "node:assert/strict";
import { generateKeyPairSync } from "node:crypto";
import process from "node:process";
import { loadIdentity, provisionIdentity } from "../../host/identity-bundle.mjs";
import { IdentityPipe } from "./identity-ipc.mjs";
import { createIdentityKeyValueProvider } from "./identity-keyval.mjs";
import { configureNodeKeyValueStore, get, set, del, clear } from "../../../perspectives-core/src/core/idb-keyval.node.js";

const vault = new IdentityPipe(process.stdin, process.stdout, "synthetic-account");
if (process.argv[2] !== "--reload") {
  const signing = generateKeyPairSync("ec", { namedCurve: "secp384r1" });
  const transport = generateKeyPairSync("rsa", { modulusLength: 2048 });
  const keys = {
    signingPublicKey: signing.publicKey.export({ format: "jwk" }),
    signingPrivateKey: signing.privateKey.export({ format: "jwk" }),
    transportPublicKey: transport.publicKey.export({ format: "jwk" }),
    transportPrivateKey: transport.privateKey.export({ format: "jwk" }),
  };
  await assert.rejects(loadIdentity(vault, "synthetic-account"), /vault operation failed/);
  await assert.rejects(loadIdentity(vault, "other-account"), /account mismatch/);
  await provisionIdentity(vault, "synthetic-account", keys);
  await assert.rejects(provisionIdentity(vault, "synthetic-account", keys), /vault operation failed/);
}
const loaded = await loadIdentity(vault, "synthetic-account");
assert.equal(loaded.signingPrivateKey.extractable, false);
assert.equal(loaded.transportPrivateKey.extractable, false);
const values = new Map();
const provider = createIdentityKeyValueProvider(vault, "synthetic-account", {
  async get(key) { return values.get(key); },
  async set(key, value) { values.set(key, value); },
  async del(key) { values.delete(key); },
});
configureNodeKeyValueStore(provider);
assert.equal((await get("synthetic-account_privateKey")).extractable, false);
assert.equal((await get("synthetic-account_transportPrivateKey")).extractable, false);
assert.equal((await get("synthetic-account_publicKey")).type, "public");
assert.equal((await get("synthetic-account_transportPublicKey")).type, "public");
await assert.rejects(get("other_privateKey"), /account mismatch/);
await assert.rejects(set("synthetic-account_privateKey", loaded.signingPrivateKey), /bundle/);
await assert.rejects(set("other-metadata", loaded.signingPrivateKey), /bundle/);
await assert.rejects(del("synthetic-account_privateKey"), /explicit recovery/);
await set("synthetic-metadata", "test");
await assert.rejects(clear(), /explicit recovery/);
assert.equal(await get("synthetic-metadata"), "test");
process.stdout.end();
process.stdin.destroy();
