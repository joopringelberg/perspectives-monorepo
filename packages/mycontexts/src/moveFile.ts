// Makes the file with which an installation in the browser moves to the desktop application: a backup in
// the format of packages/mycontexts-desktop/host/backup-file.mjs. A browser cannot make the installation
// file that a backup normally has in it. Instead, this has the documents of all databases, from which the
// desktop application makes one; browser-documents.mjs there describes them.

import { scryptAsync } from "@noble/hashes/scrypt";
import { sha256 } from "@noble/hashes/sha2";

const MARK = "MyContextsBackup";
const FORMAT = 2;
const PIECE = 1024 * 1024;
const TAG = 16;
const SCRYPT = { N: 2 ** 17, r: 8, p: 1 };
const MIN_PASSPHRASE = 12;
const TOGETHER = 50;

type Bytes = Uint8Array<ArrayBuffer>;

interface Attachment { data?: Blob; [property: string]: unknown }
interface StoredDocument { _id: string; _attachments?: Record<string, Attachment>; [property: string]: unknown }

// What is used of a PouchDB database.
export interface SourceDatabase {
  changes(options: { style: "all_docs" }): PromiseLike<{ results: { id: string; changes: { rev: string }[] }[] }>;
  bulkGet(options: object): Promise<{ results: { id: string; docs: object[] }[] }>;
}

export interface Installation {
  account: string;
  // As the desktop application names them.
  keys: object;
  device: string;
  made: string;
  databases: { name: string; database: SourceDatabase }[];
  // The settings outside the databases, without keys.
  values: Record<string, unknown>;
}

const encode = (text: string) => new TextEncoder().encode(text) as Bytes;
const base64 = (bytes: Uint8Array) => btoa(String.fromCharCode(...bytes));
const random = (length: number) => crypto.getRandomValues(new Uint8Array(length));

export function isLongEnough(passphrase: string): boolean {
  return passphrase.normalize("NFKC").length >= MIN_PASSPHRASE;
}

function withLength(content: object): Bytes {
  const json = encode(JSON.stringify(content));
  const bytes = new Uint8Array(4 + json.length);
  new DataView(bytes.buffer).setUint32(0, json.length);
  bytes.set(json, 4);
  return bytes;
}

// All current revisions of a document are needed, also those in conflict and the mark that it was deleted.
async function* documentsIn(name: string, database: SourceDatabase): AsyncGenerator<Bytes, number> {
  const { results: known } = await database.changes({ style: "all_docs" });
  let count = 0;
  for (let at = 0; at < known.length; at += TOGETHER) {
    const wanted = known.slice(at, at + TOGETHER).flatMap(({ id, changes }) => changes.map(({ rev }) => ({ id, rev })));
    const { results } = await database.bulkGet({ docs: wanted, revs: true, attachments: true, binary: true });
    const found = results.flatMap(({ docs }) => docs) as { ok?: StoredDocument; error?: unknown }[];
    if (found.length !== wanted.length || found.some(({ ok }) => !ok)) throw new Error(`Could not read all documents of ${name}`);
    for (const { ok } of found) {
      const { _attachments, ...document } = ok!;
      const files = Object.entries(_attachments ?? {}).map(([name, { data, ...details }]) => ({ name, details, data: new Blob([data!]) }));
      yield withLength({ database: name, document, attachments: files.map(({ name, details, data }) => ({ name, details, length: data.size })) });
      for (const { data } of files) {
        for (let from = 0; from < data.size; from += PIECE) yield new Uint8Array(await data.slice(from, from + PIECE).arrayBuffer());
      }
      count += 1;
    }
  }
  return count;
}

async function* contentOf({ account, keys, databases, values }: Installation): AsyncGenerator<Bytes> {
  yield withLength({ account, keys });
  yield withLength({ values, databases: databases.map(({ name }) => name) });
  const counts: Record<string, number> = {};
  for (const { name, database } of databases) counts[name] = yield* documentsIn(name, database);
  yield withLength({ counts });
}

function streamOf(source: AsyncGenerator<Bytes>): ReadableStream<Bytes> {
  return new ReadableStream({
    async pull(controller) {
      const { done, value } = await source.next();
      if (done) controller.close();
      else controller.enqueue(value);
    },
    async cancel() { await source.return(undefined); },
  });
}

async function* chunksOf(stream: ReadableStream<Uint8Array>): AsyncGenerator<Bytes> {
  const reader = stream.getReader();
  for (let next = await reader.read(); !next.done; next = await reader.read()) yield next.value as Bytes;
}

// Pieces of exactly PIECE bytes and a last one that has the rest.
async function* cut(source: AsyncGenerator<Bytes>): AsyncGenerator<{ piece: Bytes; last: boolean }> {
  let piece = new Uint8Array(PIECE);
  let length = 0;
  for await (const chunk of source) {
    for (let at = 0; at < chunk.length;) {
      if (length === PIECE) {
        yield { piece, last: false };
        piece = new Uint8Array(PIECE);
        length = 0;
      }
      const part = chunk.subarray(at, at + PIECE - length);
      piece.set(part, length);
      length += part.length;
      at += part.length;
    }
  }
  yield { piece: piece.subarray(0, length), last: true };
}

function nonce(number: number, last: boolean): Bytes {
  const bytes = new Uint8Array(12);
  new DataView(bytes.buffer).setUint32(7, number);
  bytes[11] = last ? 1 : 0;
  return bytes;
}

async function lock(passphrase: string, { device, made }: Installation): Promise<{ start: Bytes; key: CryptoKey }> {
  const { subtle } = crypto;
  const salt = random(16);
  const master = await scryptAsync(encode(passphrase.normalize("NFKC")), salt, { ...SCRYPT, dkLen: 32 }) as Bytes;
  const checkKey = await subtle.importKey("raw", master, { name: "HMAC", hash: "SHA-256" }, false, ["sign"]);
  const check = new Uint8Array(await subtle.sign("HMAC", checkKey, encode(`MyContexts passphrase ${base64(salt)}`)));
  const header = encode(JSON.stringify({
    format: FORMAT, kind: "final", made, device,
    passphrase: { ...SCRYPT, salt: base64(salt), check: base64(check) }, file: base64(random(32)),
  }));
  const hash = new Uint8Array(await subtle.digest("SHA-256", header));
  // After the mark comes the stage of the file; 0 is that it can be used.
  const start = new Uint8Array(MARK.length + 5 + header.length + hash.length);
  start.set(encode(MARK));
  new DataView(start.buffer).setUint32(MARK.length + 1, header.length);
  start.set(header, MARK.length + 5);
  start.set(hash, MARK.length + 5 + header.length);
  const derived = await subtle.importKey("raw", master, "HKDF", false, ["deriveKey"]);
  const key = await subtle.deriveKey({ name: "HKDF", hash: "SHA-256", salt: hash, info: encode("MyContexts backup") }, derived,
    { name: "AES-GCM", length: 256 }, false, ["encrypt", "decrypt"]);
  return { start, key };
}

async function* decrypted(file: Blob, start: number, key: CryptoKey): AsyncGenerator<Bytes> {
  for (let at = start, number = 0; at < file.size; at += PIECE + TAG, number++) {
    const end = Math.min(at + PIECE + TAG, file.size);
    const piece = await file.slice(at, end).arrayBuffer();
    yield new Uint8Array(await crypto.subtle.decrypt({ name: "AES-GCM", iv: nonce(number, end === file.size) }, key, piece));
  }
}

// Returns the file after reading it back: what it was made from is given up when this succeeds.
export async function makeMoveFile(installation: Installation, passphrase: string): Promise<Blob> {
  if (!isLongEnough(passphrase)) throw new Error("backup:shortPassphrase");
  const { start, key } = await lock(passphrase, installation);
  const written = sha256.create();
  async function* content() {
    for await (const chunk of contentOf(installation)) {
      written.update(chunk);
      yield chunk;
    }
  }
  // The browser can keep blobs outside its memory.
  const pieces: Blob[] = [new Blob([start])];
  let number = 0;
  for await (const { piece, last } of cut(chunksOf(streamOf(content()).pipeThrough(new CompressionStream("gzip"))))) {
    pieces.push(new Blob([await crypto.subtle.encrypt({ name: "AES-GCM", iv: nonce(number++, last) }, key, piece)]));
  }
  const file = new Blob(pieces, { type: "application/octet-stream" });

  const read = sha256.create();
  for await (const chunk of chunksOf(streamOf(decrypted(file, start.length, key)).pipeThrough(new DecompressionStream("gzip")))) read.update(chunk);
  if (base64(read.digest()) !== base64(written.digest())) throw new Error("The file differs from what was written");
  return file;
}
