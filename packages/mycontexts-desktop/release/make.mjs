// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Makes the application that can be given to others, for Macs with Apple silicon: a disk image with everything
// in it, and in dist/versions the signed update for those who have an earlier version. With --test it makes a
// debug build of the same application and runs the acceptance tests with that, or only those that are named,
// while the application cannot read this repository or the Node of this computer.

import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { chmodSync, cpSync, existsSync, mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import console from "node:console";
import { fileURLToPath, URL } from "node:url";
import { generate, PUBLIC_KEY, readKeys, requireKeys } from "./signing-key.mjs";
import { makeUpdate } from "./updates.mjs";

// An official build of a version with long-term support. Apple has approved it, so it runs inside an
// application that has been downloaded. The hash is from https://nodejs.org/dist/<version>/SHASUMS256.txt.
const NODE_VERSION = "v26.15.1";
const NODE_SHA256 = "6c0bb15defe2f5ce840456c1fbb47a9e53a5783ae6a6da0014b73bb81f0d2d20";

const testing = process.argv[2] === "--test";
const milestones = process.argv.length > 3 ? process.argv.slice(3) : ["m2", "m3", "m4", "m5", "m7", "m8", "m9"];
const root = fileURLToPath(new URL("..", import.meta.url));
const target = process.env.CARGO_TARGET_DIR ?? join(root, "src-tauri/target");
const run = (command, ...parameters) => execFileSync(command, parameters, { cwd: root, stdio: "inherit" });

async function fetchNode() {
  const directory = join(root, "dist/node", NODE_VERSION);
  if (!existsSync(directory)) {
    const name = `node-${NODE_VERSION}-darwin-arm64`;
    const response = await globalThis.fetch(`https://nodejs.org/dist/${NODE_VERSION}/${name}.tar.xz`);
    if (!response.ok) throw new Error(`Could not get Node: ${response.status}`);
    const archive = new Uint8Array(await response.arrayBuffer());
    if (createHash("sha256").update(archive).digest("hex") !== NODE_SHA256) throw new Error("This is not the expected version of Node");
    const partial = `${directory}.partial`;
    rmSync(partial, { recursive: true, force: true });
    mkdirSync(partial, { recursive: true });
    writeFileSync(join(partial, "node.tar.xz"), archive);
    execFileSync("/usr/bin/tar", ["xf", "node.tar.xz", "--strip-components", "1", `${name}/bin/node`, `${name}/LICENSE`], { cwd: partial });
    rmSync(join(partial, "node.tar.xz"));
    renameSync(partial, directory);
  }
  // Fails unless Apple has approved it.
  run("/usr/bin/codesign", "--verify", "--strict", "-R=notarized", "--check-notarization", join(directory, "bin/node"));
  return directory;
}

const readJson = path => JSON.parse(readFileSync(join(root, path), "utf8"));
if (process.platform !== "darwin" || process.arch !== "arm64") throw new Error("This only works on a Mac with Apple silicon");
const { version } = readJson("src-tauri/tauri.conf.json");
const news = readJson("release/news.json");
if (!testing) {
  requireKeys();
  if (!news[version]) throw new Error(`Tell in release/news.json what is new in version ${version}`);
}
// The tests have a key of their own, that exists as long as they do.
const password = "synthetic test password";
const testKeys = testing ? { ...await generate(password), password } : undefined;
const publicKey = testKeys?.publicKey ?? readFileSync(PUBLIC_KEY, "utf8").trim();
const node = await fetchNode();
const config = {
  build: { beforeBuildCommand: "" },
  plugins: { updater: { pubkey: publicKey } },
  bundle: { resources: { [join(node, "bin/node")]: "node", [join(node, "LICENSE")]: "licenses/node.txt" } },
  // The tests look for the keys under the name of the development version.
  ...testing && { identifier: "domains.perspectives.mycontexts.desktop-development" },
};
const app = join(target, testing ? "debug" : "release", "bundle/macos/MyContexts.app");
function build(changes) {
  run("pnpm", "exec", "tauri", "build", ...testing ? ["--debug"] : [], "--bundles", "app",
    "--config", "src-tauri/tauri.release.conf.json", "--config", JSON.stringify({ ...config, ...changes }));
  run("/usr/bin/codesign", "--verify", "--deep", "--strict", app);
}
// cp keeps the signature valid; -c does not take extra room.
const copyApp = to => run("/bin/cp", "-cR", app, to);

const staging = mkdtempSync(join(tmpdir(), "mycontexts-release-"));
// This becomes the disk of the user.
chmodSync(staging, 0o755);
try {
  run("pnpm", "run", "build:parts");
  if (milestones.includes("m9") && testing) {
    const buildHost = environment => execFileSync("pnpm", ["run", "build:host"], { cwd: root, stdio: "inherit", env: { ...process.env, ...environment } });
    // The application before the update. Its PDR is also older: the next one upgrades the data.
    buildHost({ MYCONTEXTS_TEST_PDR_VERSION: "3.3.16" });
    build({ version: "0.1.0" });
    copyApp(join(staging, "older.app"));
    buildHost();
  }
  build();
  copyApp(join(staging, "MyContexts.app"));
  if (testing) {
    run(process.execPath, "--no-warnings", "test/record-models.mjs");
    for (const milestone of milestones) {
      execFileSync(process.execPath, ["--no-warnings", "--test", "--test-force-exit", "--test-reporter=spec", `test/${milestone}.test.mjs`], {
        cwd: root, stdio: "inherit",
        env: {
          ...process.env, MYCONTEXTS_TEST_APP: join(staging, "MyContexts.app"),
          ...milestone === "m9" && { MYCONTEXTS_TEST_OLDER_APP: join(staging, "older.app"), MYCONTEXTS_TEST_SIGNING: JSON.stringify(testKeys) },
        },
      });
    }
  } else {
    const directory = join(root, "dist/versions");
    rmSync(directory, { recursive: true, force: true });
    const { bundle: { macOS } } = readJson("src-tauri/tauri.release.conf.json");
    await makeUpdate({ app: join(staging, "MyContexts.app"), directory, version, news, macOS: macOS.minimumSystemVersion, publicKey, keys: readKeys() });
    symlinkSync("/Applications", join(staging, "Applications"));
    cpSync(join(root, "release/read-me-first.txt"), join(staging, "Lees dit eerst - Read this first.txt"));
    const image = join(root, "dist", `MyContexts-${version}.dmg`);
    run("/usr/bin/hdiutil", "create", "-quiet", "-ov", "-volname", `MyContexts ${version}`, "-srcfolder", staging, "-format", "UDZO", image);
    console.log(`Made ${image}\nMade ${directory}. Put it on the server with: pnpm run publish:release`);
  }
} finally {
  rmSync(staging, { recursive: true, force: true });
}
