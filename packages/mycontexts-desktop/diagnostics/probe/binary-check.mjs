const CHUNK_BYTES = 64 * 1024;
const TOTAL_BYTES = 32 * 1024 * 1024 + 17;

async function expectRejected(invoke, command, input, description) {
  try {
    await invoke(command, input);
  } catch {
    return;
  }
  throw new Error(`${description} was not rejected`);
}

export async function runBinaryProbe(invoke, command = "binary_probe_echo") {
  async function check(bytes, offset) {
    const result = await invoke(command, bytes);
    if (!(result instanceof ArrayBuffer) || result.byteLength !== bytes.byteLength) {
      throw new Error(`Incorrect binary response at offset ${offset}`);
    }
    const received = new Uint8Array(result);
    for (let i = 0; i < bytes.length; i++) {
      if (received[i] !== (offset + i) % 251) throw new Error(`Corrupt binary response at offset ${offset + i}`);
    }
  }

  await check(new Uint8Array(0), 0);
  for (let offset = 0; offset < TOTAL_BYTES; offset += CHUNK_BYTES) {
    const bytes = new Uint8Array(Math.min(CHUNK_BYTES, TOTAL_BYTES - offset));
    for (let i = 0; i < bytes.length; i++) bytes[i] = (offset + i) % 251;
    await check(bytes, offset);
  }
  await expectRejected(invoke, command, new Uint8Array(CHUNK_BYTES + 1), "Oversized input");
  await expectRejected(invoke, command, { not: "bytes" }, "JSON input");
  return TOTAL_BYTES;
}
