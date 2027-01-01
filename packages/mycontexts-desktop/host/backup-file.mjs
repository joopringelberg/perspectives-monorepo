// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// The encrypted file that holds one backup: an installation file with the keys of its account. An
// installation that moves from a browser has its documents instead of an installation file (format 2).
//
//   mark (16 bytes), stage (1 byte), header length (4 bytes), header (JSON), SHA-256 of the header, pieces
//
// Each piece is 1 MiB, the last one less, encrypted with AES-256-GCM and followed by its tag. The number of
// the piece and whether it is the last one are part of the nonce, so that pieces cannot be left out, added
// or moved. Joined and unzipped the pieces are: length (4 bytes) and content of the manifest (JSON), and
// the installation file. The stage tells whether the file can be used: not yet, or, for the last backup of
// an installation that moves, not again. It is not protected, because it is only there to prevent mistakes.

import { Buffer } from "node:buffer";
import { createCipheriv, createDecipheriv, createHash, createHmac, hkdfSync, randomBytes, scrypt, timingSafeEqual } from "node:crypto";
import { createReadStream } from "node:fs";
import { open } from "node:fs/promises";
import { pipeline } from "node:stream/promises";
import { promisify } from "node:util";
import { createGunzip, createGzip } from "node:zlib";
import { importDocuments } from "./browser-documents.mjs";
import { SCHEMA_VERSION } from "./installation-file.mjs";

const MARK = Buffer.from("MyContextsBackup");
const FORMAT = 1;
const DOCUMENTS_FORMAT = 2;
export const STAGE = { usable: 0, used: 1, unfinished: 2 };
const PIECE = 1024 * 1024;
const TAG = 16;
const HASH = 32;
const MAX_HEADER = 65_536;
const MAX_MANIFEST = 1024 * 1024;
const SCRYPT = { N: 2 ** 17, r: 8, p: 1 };
const MIN_PASSPHRASE = 12;

// The code tells the user interface what to say.
export class BackupError extends Error {
  constructor(code, options) {
    super(`backup:${code}`, options);
    this.code = code;
  }
}
const damaged = cause => new BackupError("damaged", { cause });

function deriveKey(passphrase, { salt, N, r, p }) {
  // The same text can be typed in different ways.
  const text = passphrase.normalize("NFKC");
  return promisify(scrypt)(text, Buffer.from(salt, "base64"), 32, { N, r, p, maxmem: 256 * N * r });
}

// What makes backups with this passphrase, without the passphrase itself: { key, salt, N, r, p }.
export async function createSecret(passphrase) {
  if (typeof passphrase !== "string" || passphrase.normalize("NFKC").length < MIN_PASSPHRASE) throw new BackupError("shortPassphrase");
  const parameters = { ...SCRYPT, salt: randomBytes(16).toString("base64") };
  return { ...parameters, key: (await deriveKey(passphrase, parameters)).toString("base64") };
}

const keyCheck = (key, { salt }) => createHmac("sha256", key).update(`MyContexts passphrase ${salt}`).digest();
const fileKey = (key, header) => Buffer.from(hkdfSync("sha256", key, createHash("sha256").update(header).digest(), "MyContexts backup", 32));

function nonce(number, last) {
  const bytes = Buffer.alloc(12);
  bytes.writeUInt32BE(number, 7);
  bytes[11] = last ? 1 : 0;
  return bytes;
}

// Joins and splits whatever arrives into pieces of exactly the given size, and one last smaller piece.
async function* cut(source, size) {
  let parts = [];
  let length = 0;
  for await (let chunk of source) {
    while (length + chunk.length > size) {
      parts.push(chunk.subarray(0, size - length));
      yield { piece: Buffer.concat(parts), last: false };
      chunk = chunk.subarray(size - length);
      parts = [];
      length = 0;
    }
    parts.push(chunk);
    length += chunk.length;
  }
  yield { piece: Buffer.concat(parts), last: true };
}

// The file cannot be opened by a user until its stage is set to usable.
// kind is "ordinary" or "final"; the latter is the last one of an installation that moves. Returns the
// SHA-256 of the installation file.
export async function writeBackup({ source, target, secret: { key, ...parameters }, kind, made, device, account, keys }) {
  const master = Buffer.from(key, "base64");
  const header = Buffer.from(JSON.stringify({
    format: FORMAT, schema: SCHEMA_VERSION, kind, made, device,
    passphrase: { ...parameters, check: keyCheck(master, parameters).toString("base64") },
    file: randomBytes(32).toString("base64"),
  }));
  const start = Buffer.alloc(MARK.length + 5);
  MARK.copy(start);
  start[MARK.length] = STAGE.unfinished;
  start.writeUInt32BE(header.length, MARK.length + 1);
  const manifest = Buffer.from(JSON.stringify({ account, keys }));
  const size = Buffer.alloc(4);
  size.writeUInt32BE(manifest.length);
  const hash = createHash("sha256");

  async function* content() {
    yield size;
    yield manifest;
    for await (const chunk of createReadStream(source, { highWaterMark: PIECE })) {
      hash.update(chunk);
      yield chunk;
    }
  }
  const contentKey = fileKey(master, header);
  async function* encrypted(zipped) {
    yield start;
    yield header;
    yield createHash("sha256").update(header).digest();
    let number = 0;
    for await (const { piece, last } of cut(zipped, PIECE)) {
      const cipher = createCipheriv("aes-256-gcm", contentKey, nonce(number++, last));
      yield Buffer.concat([cipher.update(piece), cipher.final(), cipher.getAuthTag()]);
    }
  }
  const file = await open(target, "wx", 0o600);
  try {
    await pipeline(content, createGzip({ level: 1 }), encrypted, source => file.writeFile(source));
    await file.sync();
  } finally {
    await file.close();
  }
  return hash.digest("hex");
}

async function readExactly(file, length, position) {
  const { bytesRead, buffer } = await file.read(Buffer.alloc(length), 0, length, position);
  if (bytesRead !== length) throw damaged();
  return buffer;
}

async function readHeader(file) {
  const start = await file.read(Buffer.alloc(MARK.length + 5), 0, MARK.length + 5, 0);
  if (!start.buffer.subarray(0, MARK.length).equals(MARK)) throw new BackupError("notABackup");
  const stage = start.buffer[MARK.length];
  const length = start.buffer.readUInt32BE(MARK.length + 1);
  if (length > MAX_HEADER) throw damaged();
  const bytes = await readExactly(file, length + HASH, MARK.length + 5);
  const header = bytes.subarray(0, length);
  if (!createHash("sha256").update(header).digest().equals(bytes.subarray(length))) throw damaged();
  const details = JSON.parse(header);
  if (details.format > DOCUMENTS_FORMAT || details.schema > SCHEMA_VERSION) throw new BackupError("newer");
  const { N, r, p } = details.passphrase;
  // Others can write a file that takes all memory.
  if (N > 2 ** 20 || r > 16 || p > 4) throw damaged();
  return { header, details, stage, start: MARK.length + 5 + length + HASH };
}

// Decrypts a backup with the passphrase, or with the secret that made it, and writes the installation
// file in it to target. Nothing says that this file is usable until this returns { kind, used, made,
// device, account, keys, hash }.
export async function readBackup({ source, target, passphrase, secret }) {
  const input = await open(source, "r");
  try {
    const { header, details, stage, start } = await readHeader(input);
    // Whoever makes it has to check it before that.
    if (stage === STAGE.unfinished && !secret) throw damaged();
    const { check, ...parameters } = details.passphrase;
    const master = secret ? Buffer.from(secret.key, "base64") : await deriveKey(passphrase, parameters);
    if (!timingSafeEqual(keyCheck(master, parameters), Buffer.from(check, "base64"))) throw new BackupError("wrongPassphrase");
    const { size } = await input.stat();
    const contentKey = fileKey(master, header);

    async function* decrypted() {
      for (let position = start, number = 0; position < size || number === 0; position += PIECE + TAG, number++) {
        const length = Math.min(PIECE + TAG, size - position);
        if (length < TAG) throw damaged();
        const bytes = await readExactly(input, length, position);
        const decipher = createDecipheriv("aes-256-gcm", contentKey, nonce(number, position + length === size));
        decipher.setAuthTag(bytes.subarray(length - TAG));
        try {
          yield Buffer.concat([decipher.update(bytes.subarray(0, length - TAG)), decipher.final()]);
        } catch (error) {
          throw damaged(error);
        }
      }
    }
    let manifest;
    const hash = createHash("sha256");
    async function* installation(unzipped) {
      let start = Buffer.alloc(0);
      for await (let chunk of unzipped) {
        if (!manifest) {
          start = Buffer.concat([start, chunk]);
          const length = start.length < 4 ? 0 : start.readUInt32BE(0);
          if (length > MAX_MANIFEST) throw damaged();
          if (start.length < 4 + length || length === 0) continue;
          manifest = JSON.parse(start.subarray(4, 4 + length));
          chunk = start.subarray(4 + length);
        }
        hash.update(chunk);
        yield chunk;
      }
    }
    if (details.format === DOCUMENTS_FORMAT) {
      const account = await pipeline(decrypted, createGunzip(), installation, source => importDocuments(source, target));
      if (account !== manifest.account) throw damaged();
    } else {
      const output = await open(target, "wx", 0o600);
      try {
        await pipeline(decrypted, createGunzip(), installation, source => output.writeFile(source));
        await output.sync();
      } finally {
        await output.close();
      }
    }
    if (!manifest) throw damaged();
    const { kind, made, device } = details;
    return { kind, used: stage === STAGE.used, made, device, ...manifest, hash: hash.digest("hex") };
  } finally {
    await input.close();
  }
}

export async function setStage(path, stage) {
  const file = await open(path, "r+");
  try {
    await file.write(Buffer.from([stage]), 0, 1, MARK.length);
    await file.sync();
  } finally {
    await file.close();
  }
}
