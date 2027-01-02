// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Makes what the application looks for when it updates itself: a file with the new version, and
// latest.json, which describes it and has its signature. See src-tauri/src/updates.rs.

import { Buffer } from "node:buffer";
import { execFileSync } from "node:child_process";
import { createHash, createPublicKey, verify } from "node:crypto";
import { mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { createRequire } from "node:module";
import { basename, dirname, join } from "node:path";
import process from "node:process";
import { URL } from "node:url";

const ADDRESS = "https://mycontexts.com/versions/";

// Other programs could read the parameters and environment of a separate process, so this runs in this one.
// The build, with its many libraries, never gets a key.
export const runTauri = (...parameters) => createRequire(import.meta.url)("@tauri-apps/cli").run(parameters, "tauri");

export async function sign(path, version, { privateKey, password }) {
  await runTauri("signer", "sign", "--app-version", version, "-k", privateKey, "-p", password, path);
  const signature = readFileSync(`${path}.sig`, "utf8");
  rmSync(`${path}.sig`);
  return signature;
}

// Throws unless the signature is of this content and version, and was made with the key that belongs to
// publicKey. Both are texts as Tauri makes them: a minisign file in base64.
export function checkSignature(content, version, signature, publicKey) {
  const lines = text => Buffer.from(text, "base64").toString("utf8").split("\n");
  const key = Buffer.from(lines(publicKey)[1], "base64");
  const [, first, comment, second] = lines(signature);
  const made = Buffer.from(first, "base64");
  const trusted = comment.replace(/^trusted comment: /, "");
  // Two letters for the kind, eight bytes that name the key, and the key itself.
  const ed25519 = createPublicKey({ format: "jwk", key: { kty: "OKP", crv: "Ed25519", x: key.subarray(10).toString("base64url") } });
  const valid = made.subarray(0, 2).toString() === "ED" && made.subarray(2, 10).equals(key.subarray(2, 10))
    && verify(null, createHash("blake2b512").update(content).digest(), ed25519, made.subarray(10))
    && verify(null, Buffer.concat([made.subarray(10), Buffer.from(trusted)]), ed25519, Buffer.from(second, "base64"))
    && trusted.split("\t").includes(`version:${version}`);
  if (!valid) throw new Error("The signature does not belong to this version and release/updater.pub");
}

// news has texts for each version: { "0.1.4": { en, nl } }. Nothing is in the directory until it is complete.
export async function makeUpdate({ app, directory, version, news, macOS, publicKey, keys, address = ADDRESS }) {
  const name = `MyContexts-${version}-darwin-aarch64.app.tar.gz`;
  const unfinished = join(directory, "unfinished");
  const partial = join(unfinished, name);
  mkdirSync(unfinished, { recursive: true });
  // Without the properties that macOS gives to files on this computer.
  execFileSync("/usr/bin/tar", ["--no-xattrs", "--no-mac-metadata", "-czf", partial, "-C", dirname(app), basename(app)], {
    stdio: "inherit", env: { ...process.env, COPYFILE_DISABLE: "1" },
  });
  try {
    const signature = await sign(partial, version, keys);
    checkSignature(readFileSync(partial), version, signature, publicKey);
    renameSync(partial, join(directory, name));
    const description = {
      version, pub_date: new Date().toISOString(), macOS, news,
      platforms: { "darwin-aarch64": { signature, url: new URL(name, address).href } },
    };
    writeFileSync(join(directory, "latest.json"), JSON.stringify(description, undefined, 2));
    return description;
  } finally {
    rmSync(unfinished, { recursive: true, force: true });
  }
}
