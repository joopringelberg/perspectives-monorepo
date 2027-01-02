// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// The private key with which new versions of the application are signed. It is in the keychain of the Mac of
// the person who makes them, and nowhere in this repository. That person runs this himself, in a terminal:
//
//   node release/signing-key.mjs create           makes the key, once
//   node release/signing-key.mjs backup <folder>  puts a locked copy of the key in a folder
//   node release/signing-key.mjs restore <file>   puts such a copy in the keychain of another Mac
//   node release/signing-key.mjs check            tries the key in the keychain
//
// See "The signing key" in README.md. Nothing here shows the key or its password.

import { Buffer } from "node:buffer";
import { execFileSync, spawnSync } from "node:child_process";
import console from "node:console";
import { existsSync, mkdtempSync, readFileSync, rmSync, statSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { createInterface } from "node:readline/promises";
import { fileURLToPath, URL } from "node:url";
import { checkSignature, runTauri, sign } from "./updates.mjs";

export const PUBLIC_KEY = fileURLToPath(new URL("updater.pub", import.meta.url));
const SERVICE = "MyContexts update signing key";
const PARTS = { privateKey: "private key", password: "password" };
const BACKUP = "MyContexts update signing key (locked).txt";
const MIN_PASSWORD = 16;
const SECURITY = "/usr/bin/security";

const inTemporaryDirectory = async action => {
  const directory = mkdtempSync(join(tmpdir(), "mycontexts-signing-"));
  try {
    return await action(directory);
  } finally {
    rmSync(directory, { recursive: true, force: true });
  }
};

// Only looks whether it is there; that needs no permission.
const isInKeychain = (part, keychain = []) =>
  spawnSync(SECURITY, ["find-generic-password", "-s", SERVICE, "-a", part, ...keychain], { stdio: "ignore" }).status === 0;

// No program is trusted with them, so macOS asks the user each time that they are read. Without -T "" every
// program of this user could read them unnoticed. The command goes through a pipe, because others can see
// the parameters of a program.
export function store(keys, keychain = []) {
  for (const [name, part] of Object.entries(PARTS)) {
    const value = Buffer.from(keys[name]).toString("hex");
    const target = keychain.map(path => ` "${path}"`).join("");
    execFileSync(SECURITY, ["-i"], {
      input: `add-generic-password -s "${SERVICE}" -a "${part}" -j "Signs new versions of MyContexts" -T "" -X ${value}${target}\n`,
      stdio: ["pipe", "ignore", "inherit"],
    });
    if (!isInKeychain(part, keychain)) throw new Error("The keychain did not store it");
  }
}

export function requireKeys() {
  if (!existsSync(PUBLIC_KEY)) throw new Error("There is no key to sign updates with yet. See \"The signing key\" in README.md.");
  for (const part of Object.values(PARTS)) {
    if (!isInKeychain(part)) throw new Error("The key to sign updates with is not in the keychain of this Mac. See \"The signing key\" in README.md.");
  }
}

function readFromKeychain(part) {
  return execFileSync(SECURITY, ["find-generic-password", "-s", SERVICE, "-a", part, "-w"], { encoding: "utf8", stdio: ["ignore", "pipe", "inherit"] }).trim();
}

export function readKeys() {
  requireKeys();
  console.log(`macOS asks twice whether "security" can use "${SERVICE}". Give your password and choose Allow, not Always Allow.`);
  return { privateKey: readFromKeychain(PARTS.privateKey), password: readFromKeychain(PARTS.password) };
}

// Signs something and looks whether that fits the public key.
export const tryKeys = (keys, publicKey) => inTemporaryDirectory(async directory => {
  const path = join(directory, "trial");
  writeFileSync(path, "trial");
  checkSignature(readFileSync(path), "0.0.0", await sign(path, "0.0.0", keys), publicKey);
});

export const generate = password => inTemporaryDirectory(async directory => {
  const path = join(directory, "key");
  // The file is locked with the password, only this user can read it, and it is gone in a moment.
  await runTauri("signer", "generate", "--ci", "-p", password, "-w", path);
  return { privateKey: readFileSync(path, "utf8").trim(), publicKey: readFileSync(`${path}.pub`, "utf8").trim() };
});

async function askPassword(question) {
  process.stdout.write(question);
  execFileSync("/bin/stty", ["-echo"], { stdio: ["inherit", "ignore", "inherit"] });
  const lines = createInterface({ input: process.stdin });
  try {
    return await lines.question("");
  } finally {
    lines.close();
    execFileSync("/bin/stty", ["echo"], { stdio: ["inherit", "ignore", "inherit"] });
    process.stdout.write("\n");
  }
}

const requireEmptyKeychain = () => {
  if (Object.values(PARTS).some(part => isInKeychain(part))) {
    throw new Error(`The keychain already has "${SERVICE}". It is not replaced, because installed applications only accept versions that are signed with the first key.`);
  }
};

const actions = {
  async create() {
    if (existsSync(PUBLIC_KEY)) throw new Error("There already is a key: release/updater.pub. Installed applications only accept versions that are signed with it.");
    requireEmptyKeychain();
    console.log("Think of a password that locks the key. Keep it in your password manager before you go on.");
    const password = await askPassword(`Password, at least ${MIN_PASSWORD} characters: `);
    if (password.length < MIN_PASSWORD || !/^[ -~]*$/.test(password)) throw new Error(`Use at least ${MIN_PASSWORD} ordinary letters, digits and signs`);
    if (await askPassword("The same password again: ") !== password) throw new Error("These are not the same");
    const { privateKey, publicKey } = await generate(password);
    store({ privateKey, password });
    writeFileSync(PUBLIC_KEY, `${publicKey}\n`, { flag: "wx" });
    await this.check();
    console.log("Now make a backup of the key: node release/signing-key.mjs backup <folder>");
  },

  async check() {
    await tryKeys(readKeys(), readFileSync(PUBLIC_KEY, "utf8").trim());
    console.log("The key in the keychain fits release/updater.pub.");
  },

  async backup(folder) {
    if (!folder || !statSync(folder).isDirectory()) throw new Error("Name a folder, for example on a USB stick");
    requireKeys();
    const path = join(folder, BACKUP);
    if (existsSync(path)) throw new Error(`There already is a backup: ${path}`);
    console.log(`macOS asks whether "security" can use "${SERVICE}". Give your password and choose Allow, not Always Allow.`);
    const privateKey = readFromKeychain(PARTS.privateKey);
    writeFileSync(path, `${privateKey}\n`, { mode: 0o600, flag: "wx", flush: true });
    // This shows that the copy can be used, and that the user knows the password.
    try {
      await tryKeys({ privateKey: readFileSync(path, "utf8").trim(), password: await askPassword("The password of the key, from your password manager: ") }, readFileSync(PUBLIC_KEY, "utf8").trim());
    } catch (error) {
      rmSync(path);
      throw error;
    }
    console.log(`Made ${path}\nIt can only be used with the password, which is not in it. Keep that somewhere else.`);
  },

  async restore(path) {
    if (!path) throw new Error("Name the file with the backup of the key");
    requireEmptyKeychain();
    const keys = { privateKey: readFileSync(path, "utf8").trim(), password: await askPassword("The password of the key: ") };
    await tryKeys(keys, readFileSync(PUBLIC_KEY, "utf8").trim());
    store(keys);
    console.log("The key is in the keychain of this Mac and fits release/updater.pub.");
  },
};

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [, , action, parameter] = process.argv;
  try {
    if (!Object.hasOwn(actions, action)) throw new Error("Use create, backup <folder>, restore <file> or check");
    // A person has to do this, not a program.
    if (!process.stdin.isTTY || !process.stdout.isTTY) throw new Error("Run this yourself, in a terminal");
    await actions[action](parameter);
  } catch (error) {
    console.error(error.message);
    process.exitCode = 1;
  }
}
