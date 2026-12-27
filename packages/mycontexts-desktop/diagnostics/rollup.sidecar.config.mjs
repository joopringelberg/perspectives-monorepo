import nodeConfig from "../../perspectives-core/rollup.node.config.js";
import { fileURLToPath, URL } from "node:url";

export default async function () {
  const config = await nodeConfig();
  return {
    ...config,
    input: fileURLToPath(new URL("./sidecar/runtime-entry.mjs", import.meta.url)),
    output: {
      ...config.output,
      file: fileURLToPath(new URL("../dist/sidecar/runtime.mjs", import.meta.url)),
      outro: "",
    },
  };
}
