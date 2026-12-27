import { spawn } from "node:child_process";
import { once } from "node:events";
import { readFile } from "node:fs/promises";
import process from "node:process";
import { URL } from "node:url";
import { startPublicModelServer } from "./public-model-server.mjs";

if (process.argv.length < 4 || process.argv.length > 5 ||
    (process.argv.length === 5 && process.argv[4] !== "--sandbox")) {
  throw new Error("Usage: node public-model-server.integration.mjs /absolute/path/to/fixture.json /absolute/path/to/runtime-test.js [--sandbox]");
}

const [, , fixturePath, runtimeTest] = process.argv;
const sandboxed = process.argv[4] === "--sandbox";
if (sandboxed && process.platform !== "darwin") throw new Error("The Node sandbox diagnostic requires macOS");
const fixture = JSON.parse(await readFile(fixturePath, "utf8"));
const { server, origin } = await startPublicModelServer(fixture);
try {
  const policy = `(version 1)(allow default)(deny network-outbound)(allow network-outbound (remote ip "localhost:${new URL(origin).port}"))`;
  const command = sandboxed ? "/usr/bin/sandbox-exec" : process.execPath;
  const args = sandboxed ? ["-p", policy, process.execPath, runtimeTest] : [runtimeTest];
  const child = spawn(command, args, {
    stdio: "inherit",
    env: {
      ...process.env,
      PERSPECTIVES_KEYVAL_STORE: "",
      MYCONTEXTS_PUBLIC_MODEL_FIXTURES: fixturePath,
      MYCONTEXTS_PUBLIC_MODEL_DATABASE: `${origin}/models_perspectives_domains`,
      MYCONTEXTS_PUBLIC_MANIFEST_DATABASE: `${origin}/cw_perspectives_domains`,
    },
  });
  const [code, signal] = await once(child, "exit");
  if (code !== 0) throw new Error(`Runtime fixture validation failed: ${signal ?? code}`);
} finally {
  server.close();
  await once(server, "close");
}
