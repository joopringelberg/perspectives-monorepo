import resolve from "@rollup/plugin-node-resolve";
import { fileURLToPath, URL } from "node:url";

export default {
  input: fileURLToPath(new URL("./bridge.mjs", import.meta.url)),
  output: { file: fileURLToPath(new URL("../dist/window/bridge.js", import.meta.url)), format: "iife" },
  plugins: [resolve({ browser: true })],
};
