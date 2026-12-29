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
  // After move, cancelMove, restore and discard this page starts again. Which folder and which backup are
  // used is what the user chose in a dialog last. A passphrase goes with configure and restore.
  backup(operation: BackupOperation, passphrase?: string): Promise<unknown>;
  // Keeps the keys in the protected storage of the operating system.
  storeIdentity(userId: string, keys: DesktopIdentityKeys): Promise<void>;
}

export type BackupOperation =
  "status" | "chooseFolder" | "configure" | "now" | "move" | "cancelMove" | "chooseBackup" | "restore" | "discard";

export interface BackupStatus {
  // readonly: this is a backup, opened to consult it. retiring and retired: this installation is being
  // moved or has moved to another computer, so that MyContexts cannot start.
  access: "writable" | "readonly" | "retiring" | "retired";
  // Since when, or for readonly: of when the backup is.
  since?: string;
  folder?: string;
  hasPassphrase: boolean;
  // The last backup that has been verified.
  last?: { name: string; made: string; final?: boolean };
  problem?: { code: string; when: string };
  warning?: "notSetUp" | "failed" | "old";
  busy: boolean;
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
