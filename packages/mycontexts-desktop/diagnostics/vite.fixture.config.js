import base from "./vite.config.js";
import { URL, fileURLToPath } from "node:url";

export default {
  ...base,
  worker: { format: "es" },
  build: {
    ...base.build,
    outDir: fileURLToPath(new URL("../dist/fixture-diagnostic", import.meta.url)),
    rollupOptions: {
      input: fileURLToPath(new URL("./probe/fixture.html", import.meta.url)),
    },
  },
};
