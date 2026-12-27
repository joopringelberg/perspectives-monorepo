import { Buffer } from "node:buffer";
import { once } from "node:events";
import process from "node:process";

const header = new Uint8Array(4);
let headerLength = 0;
let remaining = 0;
let ended = false;

async function write(bytes) {
  if (!process.stdout.write(bytes)) await once(process.stdout, "drain");
}

for await (const chunk of process.stdin) {
  let offset = 0;
  while (offset < chunk.length) {
    if (ended) throw new Error("Data after transfer terminator");
    if (remaining === 0) {
      while (offset < chunk.length && headerLength < header.length) {
        header[headerLength++] = chunk[offset++];
      }
      if (headerLength < header.length) continue;
      remaining = new DataView(header.buffer).getUint32(0);
      if (remaining > 64 * 1024) throw new Error("Transfer chunk exceeds limit");
      await write(Buffer.from(header));
      headerLength = 0;
      if (remaining === 0) {
        ended = true;
        continue;
      }
    }
    const end = Math.min(offset + remaining, chunk.length);
    await write(chunk.subarray(offset, end));
    remaining -= end - offset;
    offset = end;
  }
}
if (!ended || remaining !== 0 || headerLength !== 0) throw new Error("Truncated transfer");
