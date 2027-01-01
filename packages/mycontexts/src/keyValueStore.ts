// Settings and installation data that MyContexts keeps outside the PDR: in the browser in IndexedDB,
// in the desktop application in the installation file.

import * as browserStore from "idb-keyval";
import { desktopHost } from "./desktopHost";

// eslint-disable-next-line @typescript-eslint/no-explicit-any -- the same default as idb-keyval
export function get<T = any>(key: string): Promise<T | undefined> {
  return (desktopHost()?.keyValues.get(key) as Promise<T | undefined> | undefined) ?? browserStore.get<T>(key);
}

export function set(key: string, value: unknown): Promise<void> {
  return desktopHost()?.keyValues.set(key, value) ?? browserStore.set(key, value);
}

export function del(key: string): Promise<void> {
  return desktopHost()?.keyValues.del(key) ?? browserStore.del(key);
}

// Only in the browser.
export function entries(): Promise<[string, unknown][]> {
  return browserStore.entries<string, unknown>();
}

export function clear(): Promise<void> {
  if (desktopHost()) return Promise.reject(new Error("The desktop application cannot remove an installation yet."));
  return browserStore.clear();
}
