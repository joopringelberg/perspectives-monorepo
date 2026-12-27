/* global AbortSignal, fetch */

import { Buffer } from "node:buffer";
import console from "node:console";
import { writeFile } from "node:fs/promises";
import process from "node:process";
import { collectPublicModels } from "./public-model-fixtures.mjs";
import {
  repositoryRegistryModelName,
  systemModelName,
  versionToInstall,
} from "../../perspectives-core/output/Perspectives.ModelDependencies/index.js";

const [output, ...extra] = process.argv.slice(2);
if (!output || extra.length) {
  console.error("Usage: node diagnostics/collect-public-model-fixtures.mjs <new-output-file>");
  process.exitCode = 1;
} else {
  try {
    const fixture = await collectPublicModels({
      roots: [systemModelName, repositoryRegistryModelName],
      versionProperty: versionToInstall,
      fetchDocument: async (url) => {
        const response = await fetch(url, {
          headers: { Accept: "application/json" },
          credentials: "omit",
          redirect: "error",
          signal: AbortSignal.timeout(30000),
        });
        if (!response.ok) throw new Error(`HTTP ${response.status}: ${url}`);
        const contentLength = Number(response.headers.get("content-length"));
        if (contentLength > 32 * 1024 * 1024) throw new Error(`Document too large: ${url}`);
        const chunks = [];
        let size = 0;
        for await (const chunk of response.body) {
          size += chunk.length;
          if (size > 32 * 1024 * 1024) throw new Error(`Document too large: ${url}`);
          chunks.push(chunk);
        }
        try {
          return JSON.parse(Buffer.concat(chunks).toString("utf8"));
        } catch {
          throw new Error(`Invalid JSON response: ${url}`);
        }
      },
    });
    await writeFile(output, JSON.stringify(fixture), { flag: "wx" });
    console.log(`Captured ${fixture.models.length} public model bundles in ${output}`);
  } catch (error) {
    console.error(`Model fixture capture failed: ${error.message}`);
    process.exitCode = 1;
  }
}
