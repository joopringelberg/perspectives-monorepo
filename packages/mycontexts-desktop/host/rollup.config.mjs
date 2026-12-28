import { fileURLToPath, URL } from "node:url";
import nodeConfig from "../../perspectives-core/rollup.node.config.js";

export default async function () {
  const config = await nodeConfig();
  return {
    ...config,
    input: fileURLToPath(new URL("./main.mjs", import.meta.url)),
    output: {
      file: fileURLToPath(new URL("../dist/host/pdr-host.mjs", import.meta.url)),
      format: "es",
      sourcemap: true,
      inlineDynamicImports: true,
    },
    external: [...config.external, "node:sqlite"],
  };
}
