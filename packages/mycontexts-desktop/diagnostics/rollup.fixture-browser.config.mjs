import browserConfig from "../../perspectives-core/rollup.config.js";
import { URL, fileURLToPath } from "node:url";

export default async function () {
  const config = await browserConfig();
  const normal = {
    ...config,
    input: fileURLToPath(new URL("../../perspectives-core/output/Test.OfflineFixtureBrowser/index.js", import.meta.url)),
    output: {
      file: fileURLToPath(new URL("../dist/fixture-browser/runtime.js", import.meta.url)),
      format: "es",
    },
    plugins: config.plugins.filter(plugin => plugin.name !== "delete"),
  };
  return [
    normal,
    {
      ...normal,
      output: {
        ...normal.output,
        file: fileURLToPath(new URL("../dist/fixture-browser/runtime-no-keyval.js", import.meta.url)),
      },
      plugins: [{
        name: "fixture-only-keyval-stub",
        resolveId(source) {
          if (source === "idb-keyval") return fileURLToPath(new URL("./fixture-keyval-stub.mjs", import.meta.url));
          return null;
        },
      }, ...normal.plugins],
    },
  ];
}
