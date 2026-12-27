import { Buffer } from "node:buffer";
import { once } from "node:events";
import process from "node:process";

const limit = 64 * 1024;
const header = Buffer.alloc(4);
let headerLength = 0;
let payload = null;
let payloadLength = 0;

async function write(bytes) {
  if (!process.stdout.write(bytes)) await once(process.stdout, "drain");
}

for await (const chunk of process.stdin) {
  let offset = 0;
  while (offset < chunk.length) {
    if (payload === null) {
      const count = Math.min(4 - headerLength, chunk.length - offset);
      chunk.copy(header, headerLength, offset, offset + count);
      headerLength += count;
      offset += count;
      if (headerLength < 4) continue;
      const length = header.readUInt32BE();
      if (length > limit) throw new Error("Binary diagnostic chunk exceeds limit");
      payload = Buffer.alloc(length);
      payloadLength = 0;
      headerLength = 0;
    }

    const count = Math.min(payload.length - payloadLength, chunk.length - offset);
    chunk.copy(payload, payloadLength, offset, offset + count);
    payloadLength += count;
    offset += count;
    if (payloadLength === payload.length) {
      header.writeUInt32BE(payload.length);
      await write(Buffer.from(header));
      await write(payload);
      payload = null;
    }
  }
}

if (headerLength !== 0 || payload !== null) throw new Error("Truncated binary diagnostic frame");
