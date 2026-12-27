export async function get(key) {
  if (key !== "currentLanguage") throw new Error(`Unexpected diagnostic key-value read: ${key}`);
  return undefined;
}

export function set() {
  throw new Error("Diagnostic key-value writes are disabled");
}

export function del() {
  throw new Error("Diagnostic key-value deletes are disabled");
}

export function clear() {
  throw new Error("Diagnostic key-value clearing is disabled");
}
