// Moving the installation in this browser to the desktop application. The desktop application itself does
// not use this.

import PouchDB from "pouchdb-browser";
import { SharedWorkerChannelPromise } from "perspectives-proxy";
import type { KeyPair } from "./configurationComponents";
import { isDesktop, toDesktopKeys } from "./desktopHost";
import { entries, get, set } from "./keyValueStore";
import { isLongEnough, makeMoveFile, type SourceDatabase } from "./moveFile";

// Held by the page that moves the installation. Every page that starts looks whether it can have it, so the
// PDR is not started meanwhile. When that page is closed or crashes, the lock is gone and nothing has changed.
const LOCK = "mycontexts-move";
const MOVED = "movedToDesktop";
const STOP_LIMIT = 120_000;
// PouchDB gives its databases in the browser this prefix.
const POUCH = "_pouch_";

// How keys are and were called.
const isKey = (name: string) => name === "keyPair" || /(^|_)(publicKey|privateKey|transportPublicKey|transportPrivateKey)$/.test(name);

export interface MovedToDesktop { made: string; name: string }
export interface MoveFile extends MovedToDesktop { file: Blob }

export type MoveConditions =
  // ownDatabase: the data are not in this browser but in a CouchDB database of the user.
  { obstacle: "ownDatabase" | "unsupported" } |
  // Without the key pair, the user has to give the file that was saved under this name.
  { keyPair?: KeyPair; keyFile: string };

let channel: BroadcastChannel | undefined;

export function movedToDesktop(): Promise<MovedToDesktop | undefined> {
  return isDesktop() ? Promise.resolve(undefined) : get<MovedToDesktop>(MOVED);
}

export async function isMoving(): Promise<boolean> {
  if (isDesktop() || !navigator.locks) return false;
  // Listening comes first, so that this page either hears of a move or finds the lock taken.
  channel ??= new BroadcastChannel(LOCK);
  channel.onmessage = () => window.location.reload();
  return navigator.locks.request(LOCK, { mode: "shared", ifAvailable: true }, lock => lock === null);
}

export async function whenMoveHasEnded(): Promise<void> {
  await navigator.locks.request(LOCK, { mode: "shared" }, () => {});
}

// A page must not start the PDR if this throws.
export async function requireHere(): Promise<void> {
  if (await isMoving() || await movedToDesktop()) throw new Error("This installation is moving or has moved to the desktop application");
}

async function bytesOf(result: Promise<ArrayBuffer>): Promise<string> {
  return String(new Uint8Array(await result));
}

// Whether these are the keys of the account in this browser. It can use its own private keys, but not read them.
export async function areKeysOfAccount(pair: KeyPair): Promise<boolean> {
  const { subtle } = window.crypto;
  const user = await get<string>("perspectivesUserId");
  const [ownSigningKey, ownTransportKey] = await Promise.all([get<CryptoKey>(`${user}_privateKey`), get<CryptoKey>(`${user}_transportPrivateKey`)]);
  if (!ownSigningKey || !ownTransportKey) return false;
  const signing = { name: "ECDSA", namedCurve: "P-384" };
  const transport = { name: "RSA-OAEP", hash: "SHA-256" };
  const signature = { name: "ECDSA", hash: "SHA-384" };
  const text = window.crypto.getRandomValues(new Uint8Array(32));
  try {
    const [publicKey, privateKey, transportPublicKey, transportPrivateKey] = await Promise.all([
      subtle.importKey("jwk", pair.publicKey, signing, true, ["verify"]),
      subtle.importKey("jwk", pair.privateKey, signing, false, ["sign"]),
      subtle.importKey("jwk", pair.transportPublicKey, transport, true, ["encrypt"]),
      subtle.importKey("jwk", pair.transportPrivateKey, transport, false, ["decrypt"]),
    ]);
    const secret = await subtle.encrypt(transport, transportPublicKey, text);
    const results = await Promise.all([ownSigningKey, privateKey].map(async key =>
      subtle.verify(signature, publicKey, await subtle.sign(signature, key, text), text)));
    const texts = await Promise.all([ownTransportKey, transportPrivateKey].map(key => bytesOf(subtle.decrypt(transport, key, secret))));
    return results.every(Boolean) && texts.every(found => found === String(text));
  } catch {
    return false;
  }
}

// What the user has to know before anything changes.
export async function moveConditions(): Promise<MoveConditions> {
  if (!navigator.locks || typeof indexedDB.databases !== "function" || typeof CompressionStream === "undefined") return { obstacle: "unsupported" };
  if (await get("couchdbUrl")) return { obstacle: "ownDatabase" };
  const [user, kept] = await Promise.all([get<string>("perspectivesUserId"), get<KeyPair>("keyPair")]);
  return { keyPair: kept && await areKeysOfAccount(kept) ? kept : undefined, keyFile: `${user}_keypair.json` };
}

async function databasesOf(systemIdentifier: string): Promise<{ name: string; database: SourceDatabase & { close(): Promise<void> } }[]> {
  const names = (await indexedDB.databases()).flatMap(({ name }) => name?.startsWith(POUCH) ? [name.slice(POUCH.length)] : [])
    // Apart from those of the installation itself, the PDR can keep public contexts in a database of their
    // own (cw_). Views are made again when they are needed.
    .filter(name => (name.startsWith(`${systemIdentifier}_`) || name.startsWith("cw_")) && !name.includes("-mrview-"));
  for (const needed of ["entities", "models"]) {
    if (!names.includes(`${systemIdentifier}_${needed}`)) throw new Error(`The database ${needed} of this installation was not found`);
  }
  return names.sort().map(name => ({ name, database: new PouchDB(name) as unknown as SourceDatabase & { close(): Promise<void> } }));
}

async function makeFile(pair: KeyPair, passphrase: string): Promise<MoveFile> {
  const [account, deviceName] = await Promise.all([get<string>("perspectivesUserId"), get<string>("deviceName")]);
  const device = deviceName || "browser";
  const values = Object.fromEntries((await entries()).filter(([name, value]) => !isKey(name) && name !== MOVED && !(value instanceof CryptoKey)));
  const databases = await databasesOf(`${account}${deviceName ?? ""}`);
  const now = new Date();
  const two = (number: number) => String(number).padStart(2, "0");
  const moment = `${now.getFullYear()}-${two(now.getMonth() + 1)}-${two(now.getDate())} ${two(now.getHours())}.${two(now.getMinutes())}.${two(now.getSeconds())}`;
  const made = now.toISOString();
  try {
    const file = await makeMoveFile({ account: account!, keys: toDesktopKeys(pair), device, made, databases, values }, passphrase);
    return { file, made, name: `MyContexts ${device} ${moment} (move).mycontexts-backup` };
  } finally {
    await Promise.all(databases.map(({ database }) => database.close()));
  }
}

async function stopPDR(): Promise<void> {
  const pdr = await SharedWorkerChannelPromise;
  let timer: ReturnType<typeof setTimeout>;
  // The page that has the PDR in it can be gone.
  const noAnswer = new Promise<never>((_, reject) => { timer = setTimeout(() => reject(new Error("MyContexts does not stop")), STOP_LIMIT); });
  await Promise.race([pdr.stopPDR(), noAnswer]).finally(() => clearTimeout(timer));
}

// Throws before anything has happened if the move cannot start. onStart is called when the PDR ends; if this
// throws after that, the installation is as it was, but the page has to be loaded again.
// If the installation has moved already, this only makes the file again.
export async function moveToDesktop(pair: KeyPair, passphrase: string, onStart: () => void): Promise<MoveFile> {
  if (!isLongEnough(passphrase)) throw new Error("backup:shortPassphrase");
  if (!await areKeysOfAccount(pair)) throw new Error("backup:otherKeys");
  return navigator.locks.request(LOCK, { ifAvailable: true }, async lock => {
    if (!lock) throw new Error("backup:moving");
    // A browser can keep a page that the user has left, with its lock, to show it again later.
    const left = new Promise<never>((_, reject) => window.addEventListener("pagehide", () => reject(new Error("The page was left")), { once: true }));
    left.catch(() => {});
    if (!await movedToDesktop()) {
      onStart();
      await Promise.race([stopPDR(), left]);
      // Other pages load again and then wait. In Safari one of them can have the PDR in it, so this has to come
      // after stopping. This channel does not reach the page itself.
      channel?.postMessage("moving");
    }
    const result = await Promise.race([makeFile(pair, passphrase), left]);
    // From here on the PDR is never started here again, whatever happens to the file.
    const { made, name } = result;
    await set(MOVED, { made, name } satisfies MovedToDesktop);
    return result;
  });
}
