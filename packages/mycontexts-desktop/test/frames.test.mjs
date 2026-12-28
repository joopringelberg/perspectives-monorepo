// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { Buffer } from "node:buffer";
import { Readable } from "node:stream";
import test from "node:test";
import { encodeFrame, readFrames } from "../host/frames.mjs";

const messages = [
  { type: "text", value: "é \u0000 😀", list: [1, null, { deep: true }] },
  { type: "binary", nested: [{ content: new Uint8Array([0, 255, 10]).buffer }], empty: new ArrayBuffer(0) },
  { type: "file", buffer: Object.assign(Buffer.from("bytes"), { name: "naïve.txt", type: "text/plain" }) },
];

test("messages and binary values arrive unchanged, however the stream is cut", async () => {
  const stream = Buffer.concat(messages.map(message => encodeFrame(message)));
  for (const size of [1, 7, 64, stream.length]) {
    const received = [];
    const chunks = Array.from({ length: Math.ceil(stream.length / size) }, (_, index) => stream.subarray(index * size, (index + 1) * size));
    await readFrames(Readable.from(chunks), message => received.push(message));
    assert.deepEqual(received[0], messages[0]);
    assert.deepEqual([...new Uint8Array(received[1].nested[0].content)], [0, 255, 10]);
    assert.equal(received[1].empty.byteLength, 0);
    const file = received[2].buffer;
    assert.deepEqual([file.name, file.type, await file.text()], ["naïve.txt", "text/plain", "bytes"]);
  }
});

test("an interrupted or oversized message is an error", async () => {
  const frame = encodeFrame(messages[1]);
  await assert.rejects(readFrames(Readable.from([frame.subarray(0, -1)]), () => {}), /middle of a message/);
  await assert.rejects(readFrames(Readable.from([Buffer.alloc(8, 0xff)]), () => {}), /too large/);
});
