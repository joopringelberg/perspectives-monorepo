// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Messages on the pipe between the desktop application and the PDR host.
// A frame is: header length, body length (both 32 bits, big endian), JSON header, binary body.
// Binary values are taken out of the message; the header lists where each of them belongs.

import { Buffer } from "node:buffer";

const MAX_HEADER = 64 * 1024 * 1024;
const MAX_BODY = 1024 * 1024 * 1024;

function bytesOf(value) {
  if (value instanceof ArrayBuffer) return Buffer.from(value);
  if (ArrayBuffer.isView(value)) return Buffer.from(value.buffer, value.byteOffset, value.byteLength);
  return undefined;
}

function extract(value, path, parts) {
  if (!value || typeof value !== "object") return value;
  const bytes = bytesOf(value);
  if (bytes) {
    parts.push({ path, bytes });
    return null;
  }
  if (Array.isArray(value)) return value.map((item, index) => extract(item, [...path, index], parts));
  if (typeof value.toJSON === "function") return value;
  return Object.fromEntries(Object.entries(value).map(([key, item]) => [key, extract(item, [...path, key], parts)]));
}

export function encodeFrame(message) {
  const parts = [];
  const plain = extract(message, [], parts);
  const header = Buffer.from(JSON.stringify({ message: plain, binary: parts.map(({ path, bytes }) => ({ path, length: bytes.length })) }));
  const bodyLength = parts.reduce((total, { bytes }) => total + bytes.length, 0);
  if (header.length > MAX_HEADER || bodyLength > MAX_BODY) throw new Error("The message is too large");
  const lengths = Buffer.alloc(8);
  lengths.writeUInt32BE(header.length, 0);
  lengths.writeUInt32BE(bodyLength, 4);
  return Buffer.concat([lengths, header, ...parts.map(({ bytes }) => bytes)]);
}

function decode(header, body) {
  const { message, binary } = JSON.parse(header.toString("utf8"));
  let offset = 0;
  for (const { path, length } of binary) {
    // A separate ArrayBuffer, because the PDR and PouchDB expect to own the whole buffer.
    const bytes = new Uint8Array(length);
    bytes.set(body.subarray(offset, offset + length));
    offset += length;
    const target = path.slice(0, -1).reduce((value, key) => value[key], message);
    target[path.at(-1)] = bytes.buffer;
  }
  if (offset !== body.length) throw new Error("The binary part of a message is incomplete");
  return message;
}

// Calls receive for every complete message in the stream, in order.
export async function readFrames(stream, receive) {
  let chunks = [];
  let available = 0;
  let lengths;
  const take = count => {
    const all = chunks.length === 1 ? chunks[0] : Buffer.concat(chunks);
    chunks = all.length > count ? [all.subarray(count)] : [];
    available -= count;
    return all.subarray(0, count);
  };
  for await (const chunk of stream) {
    chunks.push(chunk);
    available += chunk.length;
    for (;;) {
      if (!lengths) {
        if (available < 8) break;
        const start = take(8);
        lengths = { header: start.readUInt32BE(0), body: start.readUInt32BE(4) };
        if (lengths.header > MAX_HEADER || lengths.body > MAX_BODY) throw new Error("The message is too large");
      }
      if (available < lengths.header + lengths.body) break;
      const header = take(lengths.header);
      const body = lengths.body > 0 ? take(lengths.body) : Buffer.alloc(0);
      lengths = undefined;
      receive(decode(header, body));
    }
  }
  if (lengths || available > 0) throw new Error("The connection ended in the middle of a message");
}
