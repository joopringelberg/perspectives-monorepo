import process from "node:process";
import { fileURLToPath, URL } from "node:url";
import nodeConfig from "../../perspectives-core/rollup.node.config.js";

const path = name => fileURLToPath(new URL(name, import.meta.url));

export default async function () {
  const config = await nodeConfig();
  // Lets the test of updates make an older version, whose data the present one upgrades.
  const version = process.env.MYCONTEXTS_TEST_PDR_VERSION;
  const asOlder = { name: "older-pdr", transform: code => version && code.includes("__PDRVersion__") ? { code: code.replaceAll("__PDRVersion__", JSON.stringify(version)), map: null } : null };
  return [["./main.mjs", "pdr-host.mjs"], ["./backup-worker.mjs", "backup-worker.mjs"]].map(([input, output]) => ({
    ...config,
    input: path(input),
    output: { file: path(`../dist/host/${output}`), format: "es", sourcemap: true, inlineDynamicImports: true },
    plugins: [asOlder, ...config.plugins],
    external: [...config.external, "node:sqlite"],
  }));
}
