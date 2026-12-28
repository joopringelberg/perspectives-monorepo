// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Messages between windows, the desktop application and the PDR host. Used in Node and in windows.
// A frame is: header length, body length (both 32 bits, big endian), JSON header, binary body.
// Binary values are taken out of the message; the header lists where each of them belongs.

const { ArrayBuffer, DataView, File, TextDecoder, TextEncoder, Uint8Array } = globalThis;

const MAX_HEADER = 64 * 1024 * 1024;
const MAX_BODY = 1024 * 1024 * 1024;
const EMPTY = new Uint8Array(0);

function bytesOf(value) {
  if (value instanceof ArrayBuffer) return new Uint8Array(value);
  if (ArrayBuffer.isView(value)) return new Uint8Array(value.buffer, value.byteOffset, value.byteLength);
  return undefined;
}

function extract(value, path, parts) {
  if (!value || typeof value !== "object") return value;
  const bytes = bytesOf(value);
  if (bytes) {
    // The PDR hands over a file as bytes with a name and a type.
    const file = typeof value.name === "string" ? { name: value.name, type: value.type } : undefined;
    parts.push({ path, bytes, file });
    return null;
  }
  if (Array.isArray(value)) return value.map((item, index) => extract(item, [...path, index], parts));
  if (typeof value.toJSON === "function") return value;
  return Object.fromEntries(Object.entries(value).map(([key, item]) => [key, extract(item, [...path, key], parts)]));
}

function concatenate(chunks, length) {
  const result = new Uint8Array(length);
  let offset = 0;
  for (const chunk of chunks) {
    result.set(chunk, offset);
    offset += chunk.length;
  }
  return result;
}

export function encodeFrame(message) {
  const parts = [];
  const plain = extract(message, [], parts);
  const header = new TextEncoder().encode(JSON.stringify({
    message: plain, binary: parts.map(({ path, bytes, file }) => ({ path, length: bytes.length, file })),
  }));
  const bodyLength = parts.reduce((total, { bytes }) => total + bytes.length, 0);
  if (header.length > MAX_HEADER || bodyLength > MAX_BODY) throw new Error("The message is too large");
  const lengths = new Uint8Array(8);
  const view = new DataView(lengths.buffer);
  view.setUint32(0, header.length);
  view.setUint32(4, bodyLength);
  return concatenate([lengths, header, ...parts.map(({ bytes }) => bytes)], 8 + header.length + bodyLength);
}

function decode(header, body) {
  const { message, binary } = JSON.parse(new TextDecoder().decode(header));
  let offset = 0;
  for (const { path, length, file } of binary) {
    // A separate ArrayBuffer, because the PDR and PouchDB expect to own the whole buffer.
    const bytes = body.slice(offset, offset + length);
    if (bytes.length !== length) throw new Error("The binary part of a message is incomplete");
    offset += length;
    const target = path.slice(0, -1).reduce((value, key) => value[key], message);
    target[path.at(-1)] = file ? new File([bytes], file.name, { type: file.type }) : bytes.buffer;
  }
  if (offset !== body.length) throw new Error("The binary part of a message is incomplete");
  return message;
}

// Collects pieces of a stream and calls receive for every complete message, in order.
export class FrameReader {
  #receive;
  #chunks = [];
  #available = 0;
  #lengths;

  constructor(receive) {
    this.#receive = receive;
  }

  #take(count) {
    if (count === 0) return EMPTY;
    let all = this.#chunks[0];
    if (this.#chunks.length > 1) all = concatenate(this.#chunks, this.#available);
    this.#chunks = all.length > count ? [all.subarray(count)] : [];
    this.#available -= count;
    return all.subarray(0, count);
  }

  push(chunk) {
    if (chunk.length === 0) return;
    // A Node Buffer slices without copying; as a plain Uint8Array it behaves the same everywhere.
    this.#chunks.push(new Uint8Array(chunk.buffer, chunk.byteOffset, chunk.byteLength));
    this.#available += chunk.length;
    for (;;) {
      if (!this.#lengths) {
        if (this.#available < 8) return;
        const start = this.#take(8);
        const view = new DataView(start.buffer, start.byteOffset, 8);
        this.#lengths = { header: view.getUint32(0), body: view.getUint32(4) };
        if (this.#lengths.header > MAX_HEADER || this.#lengths.body > MAX_BODY) throw new Error("The message is too large");
      }
      const { header, body } = this.#lengths;
      if (this.#available < header + body) return;
      const headerBytes = this.#take(header);
      const bodyBytes = this.#take(body);
      this.#lengths = undefined;
      this.#receive(decode(headerBytes, bodyBytes));
    }
  }

  end() {
    if (this.#lengths || this.#available > 0) throw new Error("The connection ended in the middle of a message");
  }
}

export async function readFrames(stream, receive) {
  const reader = new FrameReader(receive);
  for await (const chunk of stream) reader.push(chunk);
  reader.end();
}
