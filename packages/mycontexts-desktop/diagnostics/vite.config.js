import { fileURLToPath, URL } from "node:url";
import { resolve } from "node:path";
import { defineConfig } from "vite";

const root = fileURLToPath(new URL(".", import.meta.url));
const packages = resolve(root, "../..");

export default defineConfig({
  root,
  base: "/",
  resolve: {
    alias: {
      "perspectives-core": resolve(packages, "perspectives-core/dist/perspectives-core.js"),
      "perspectives-pageworker": resolve(packages, "perspectives-pageworker/dist/perspectives-pageworker.js"),
      "perspectives-proxy": resolve(packages, "perspectives-proxy/dist/perspectives-proxy.js"),
      "perspectives-sharedworker": resolve(packages, "perspectives-sharedworker/dist/perspectives-sharedworker.js"),
      "pouchdb-browser": resolve(packages, "mycontexts/node_modules/pouchdb-browser"),
    },
  },
  build: {
    outDir: resolve(root, "../dist/diagnostics"),
    emptyOutDir: true,
    rollupOptions: {
      input: [
        resolve(root, "probe/diagnostics.html"),
        resolve(root, "probe/profile-a.html"),
        resolve(root, "probe/profile-b.html"),
        resolve(root, "probe/network.html"),
        resolve(root, "probe/sidecar.html"),
        resolve(root, "probe/binary.html"),
      ],
    },
  },
});
