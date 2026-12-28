// Creating and storing the two key pairs of a user: one to sign with, one to receive encrypted messages.

import type { KeyPair } from "./configurationComponents";
import { desktopHost, toDesktopKeys } from "./desktopHost";
import { set } from "./keyValueStore";

const SIGNING = { name: "ECDSA", namedCurve: "P-384" };
const TRANSPORT = { name: "RSA-OAEP", hash: "SHA-256" };

export async function generateKeyPair(): Promise<KeyPair> {
  const { subtle } = window.crypto;
  const signing = await subtle.generateKey(SIGNING, true, ["sign", "verify"]);
  const transport = await subtle.generateKey(
    { ...TRANSPORT, modulusLength: 4096, publicExponent: new Uint8Array([1, 0, 1]) }, true, ["encrypt", "decrypt"]);
  return {
    privateKey: await subtle.exportKey("jwk", signing.privateKey),
    publicKey: await subtle.exportKey("jwk", signing.publicKey),
    transportPrivateKey: await subtle.exportKey("jwk", transport.privateKey),
    transportPublicKey: await subtle.exportKey("jwk", transport.publicKey),
  };
}

// In the browser the private keys are stored such that they can be used but not exported.
export async function storeIdentityKeys(userId: string, keyPair: KeyPair): Promise<void> {
  const host = desktopHost();
  if (host) return host.storeIdentity(userId, toDesktopKeys(keyPair));
  const { subtle } = window.crypto;
  const [publicKey, privateKey, transportPublicKey, transportPrivateKey] = await Promise.all([
    subtle.importKey("jwk", keyPair.publicKey, SIGNING, true, ["verify"]),
    subtle.importKey("jwk", keyPair.privateKey, SIGNING, false, ["sign"]),
    subtle.importKey("jwk", keyPair.transportPublicKey, TRANSPORT, true, ["encrypt"]),
    subtle.importKey("jwk", keyPair.transportPrivateKey, TRANSPORT, false, ["decrypt"]),
  ]);
  await Promise.all([
    set(userId + "_publicKey", publicKey),
    set(userId + "_privateKey", privateKey),
    set(userId + "_transportPublicKey", transportPublicKey),
    set(userId + "_transportPrivateKey", transportPrivateKey),
  ]);
}
