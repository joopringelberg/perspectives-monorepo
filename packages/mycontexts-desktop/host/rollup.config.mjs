import { fileURLToPath, URL } from "node:url";
import nodeConfig from "../../perspectives-core/rollup.node.config.js";

const path = name => fileURLToPath(new URL(name, import.meta.url));

export default async function () {
  const config = await nodeConfig();
  return [["./main.mjs", "pdr-host.mjs"], ["./backup-worker.mjs", "backup-worker.mjs"]].map(([input, output]) => ({
    ...config,
    input: path(input),
    output: { file: path(`../dist/host/${output}`), format: "es", sourcemap: true, inlineDynamicImports: true },
    external: [...config.external, "node:sqlite"],
  }));
}
