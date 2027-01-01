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
  // After move, cancelMove, restore, discard and recover this page starts again. Which folder and which backup are
  // used is what the user chose in a dialog last. A passphrase goes with configure and restore.
  backup(operation: BackupOperation, passphrase?: string): Promise<unknown>;
  // Keeps the keys in the protected storage of the operating system.
  storeIdentity(userId: string, keys: DesktopIdentityKeys): Promise<void>;
}

export type BackupOperation =
  "status" | "chooseFolder" | "configure" | "now" | "move" | "cancelMove" | "chooseBackup" | "restore" | "discard" |
  // Going on with a backup because the computer is lost.
  "recover" | "recoveryStatus" | "continueWithout";

export interface BackupStatus {
  // readonly: this is a backup, opened to consult it. retiring and retired: this installation is being
  // moved or has moved to another computer, so that MyContexts cannot start.
  // recovering: the user goes on with this backup, but first MyContexts learns from others what it lacks.
  // superseded: the user went on with a backup of this installation on another computer.
  access: "writable" | "readonly" | "retiring" | "retired" | "recovering" | "superseded";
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

export interface RecoveredChange {
  what: string;
  value: string;
}

// See recovery.md of perspectives-core. Moments of decisions are in milliseconds.
export interface RecoveryStatus {
  finished: boolean;
  superseded: boolean;
  decidedAt?: number;
  backupMade?: string;
  peers: { name: string; answered: boolean }[];
  // When the user decided to go on with other copies as well.
  competing: number[];
  // What others knew but could not be put back, and what the replaced computer still sent.
  lost: RecoveredChange[];
  refused: RecoveredChange[];
  // What this version cannot put back. It is locked.
  stuck: RecoveredChange[];
  // The contexts that came back; role is what they are opened with.
  contexts: { role: string; name: string }[];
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
