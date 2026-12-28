// The services that the desktop application (packages/mycontexts-desktop) offers to MyContexts.
// It puts them on the window before MyContexts loads. In the browser there is no such object.

import type { KeyPair } from "./configurationComponents";

export interface DesktopHost {
  // Resolves when the installation is open; rejects with the reason why it cannot be opened.
  ready(): Promise<void>;
  // Connects this window to the PDR. Can be used once.
  connect(): Promise<MessagePort>;
  keyValues: {
    get(key: string): Promise<unknown>;
    set(key: string, value: unknown): Promise<void>;
    del(key: string): Promise<void>;
  };
  // Keeps the keys in the protected storage of the operating system.
  storeIdentity(userId: string, keys: DesktopIdentityKeys): Promise<void>;
}

export interface DesktopIdentityKeys {
  signingPublicKey: JsonWebKey;
  signingPrivateKey: JsonWebKey;
  transportPublicKey: JsonWebKey;
  transportPrivateKey: JsonWebKey;
}

// "standalone" marks a desktop shell that cannot hold an installation (yet).
export type DesktopMark = DesktopHost | "standalone";

export function isDesktop(): boolean {
  return window.__MYCONTEXTS_HOST__ !== undefined;
}

export function isDesktopWithoutInstallation(): boolean {
  return window.__MYCONTEXTS_HOST__ === "standalone";
}

export function desktopHost(): DesktopHost | undefined {
  const mark = window.__MYCONTEXTS_HOST__;
  return typeof mark === "object" ? mark : undefined;
}

export function toDesktopKeys({ publicKey, privateKey, transportPublicKey, transportPrivateKey }: KeyPair): DesktopIdentityKeys {
  return { signingPublicKey: publicKey, signingPrivateKey: privateKey, transportPublicKey, transportPrivateKey };
}
