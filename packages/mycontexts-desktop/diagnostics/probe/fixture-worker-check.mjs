import { createOfflineFixtureFetch } from "../offline-fixture-fetch.mjs";

const fixtureOrigin = "http://127.0.0.1:38753";

export async function inspectBlob(scope) {
  try {
    const text = await new scope.Blob(["fixture-diagnostic"], { type: "text/plain" }).text();
    return text === "fixture-diagnostic" ? "read" : "failed: unexpected Blob contents";
  } catch (error) {
    const detail = error?.message ?? error?.name ?? Object.prototype.toString.call(error);
    return `failed: ${detail}`;
  }
}

export async function inspectIndexedDb(scope, databaseName) {
  const result = { origin: scope.location.origin, secure: scope.isSecureContext };
  try {
    const outcome = await new Promise((resolve, reject) => {
      const request = scope.indexedDB.open(databaseName, 1);
      request.onupgradeneeded = () => request.result.createObjectStore("probe");
      request.onsuccess = () => {
        const db = request.result;
        try {
          const transaction = db.transaction("probe", "readwrite");
          const store = transaction.objectStore("probe");
          const read = store.get("marker");
          let state;
          let failure;
          read.onsuccess = () => {
            if (read.result === undefined) {
              state = "marker written";
              store.put("fixture-diagnostic", "marker");
            } else if (read.result === "fixture-diagnostic") {
              state = "marker found";
            } else {
              failure = new Error("Unexpected IndexedDB marker; not modified");
              transaction.abort();
            }
          };
          transaction.oncomplete = () => { db.close(); resolve(state); };
          transaction.onerror = () => { db.close(); reject(failure ?? transaction.error); };
          transaction.onabort = () => { db.close(); reject(failure ?? transaction.error ?? new Error("IndexedDB transaction aborted")); };
        } catch (error) {
          db.close();
          reject(error);
        }
      };
      request.onerror = () => reject(request.error);
      request.onblocked = () => reject(new Error("IndexedDB open blocked"));
    });
    return { ...result, indexedDB: outcome };
  } catch (error) {
    return { ...result, indexedDB: `failed: ${error.message}` };
  }
}

export function installFixtureFetch(scope) {
  const localFetch = scope.fetch.bind(scope);
  const guardedFetch = createOfflineFixtureFetch(fixtureOrigin, localFetch);
  const trace = { requests: 0, last: null };
  scope.fetch = async (...args) => {
    trace.requests++;
    try {
      const response = await guardedFetch(...args);
      trace.last = { status: response.status };
      return response;
    } catch (error) {
      trace.last = { error: error.message };
      throw error;
    }
  };
  return { localFetch, trace };
}

export async function runFixtureValidation(localFetch, validate) {
  const response = await localFetch(`${fixtureOrigin}/_fixture_index`, {
    mode: "cors", credentials: "omit", redirect: "error", cache: "no-store",
  });
  if (!response.ok) throw new Error(`Fixture index failed: HTTP ${response.status}`);
  const { models, manifests } = await response.json();
  if (!Array.isArray(models) || !models.length || !Array.isArray(manifests) || !manifests.length ||
      [...models, ...manifests].some(item => typeof item.id !== "string" || typeof item.revision !== "string")) {
    throw new Error("Invalid or empty fixture index");
  }
  return validate(models)(manifests)();
}
