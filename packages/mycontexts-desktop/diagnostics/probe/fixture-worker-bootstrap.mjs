import { installFixtureFetch } from "./fixture-worker-check.mjs";

export const { localFetch, trace } = installFixtureFetch(globalThis);
