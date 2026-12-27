import { readFile, rename, unlink, writeFile } from "node:fs/promises";
import { join } from "node:path";
import process from "node:process";

const file = join(process.env.MYCONTEXTS_SIDECAR_TEST_PROFILE, "synthetic-keyval.json");
const temporary = join(process.env.MYCONTEXTS_SIDECAR_TEST_PROFILE, "synthetic-keyval.pending");

function checkKey(key) {
  if (key !== "diagnostic-value") throw new Error("Only the synthetic key-value entry is supported");
}

export async function get(key) {
  if (key === "currentLanguage") return undefined;
  checkKey(key);
  let text;
  try {
    text = await readFile(file, "utf8");
  } catch (error) {
    if (error.code === "ENOENT") return undefined;
    throw error;
  }
  const value = JSON.parse(text);
  if (typeof value !== "string") throw new Error("Invalid synthetic key-value data");
  return value;
}

export async function set(key, value) {
  checkKey(key);
  if (typeof value !== "string") throw new Error("Only synthetic strings are supported; CryptoKeys are not supported");
  await writeFile(temporary, JSON.stringify(value), { flag: "wx", mode: 0o600 });
  await rename(temporary, file);
}

export async function del(key) {
  checkKey(key);
  try {
    await unlink(file);
  } catch (error) {
    if (error.code !== "ENOENT") throw error;
  }
}

export async function clear() {
  throw new Error("Synthetic key-value clearing is not supported");
}
