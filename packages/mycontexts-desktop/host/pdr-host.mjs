// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Runs the PDR for one installation and lets clients (windows) talk to it.

import console from "node:console";
import { existsSync, linkSync, renameSync, rmSync } from "node:fs";
import { dirname, join } from "node:path";
import process from "node:process";
import { setTimeout as delay } from "node:timers/promises";
import { BackupError, setStage, STAGE } from "./backup-file.mjs";
import { Backups, saveDirectory, startTask } from "./backups.mjs";
import { ChannelOwnership } from "./channel-ownership.mjs";
import { importIdentity } from "./identity-bundle.mjs";
import { InstallationFile } from "./installation-file.mjs";
import { createKeyValues, createWindowKeyValues } from "./key-values.mjs";
import { createDatabaseFactory } from "./pouch-storage.mjs";

const CHANNEL_WIDTH = 1_000_000;
// A previous copy of this process can still be saving.
const IN_USE_LIMIT = 15_000;
const OWN_CLIENT = "(host)";
const ACCOUNT_KEY = "perspectivesUserId";
// Replacing, resetting or removing an installation needs a backup first and is not offered here.
const ACCEPTED_PROXY_REQUESTS = new Set([
  "pdrStarted", "isUserLoggedIn", "createAccount", "runPDR", "unsubscribe", "resolveUserIntegrityChoice",
]);
const LOG_REQUESTS = new Set(["setLogLevelForTopic", "disableLogTopic", "disableLogging", "enableTimingTracing"]);

export class PdrHost {
  #pdr;
  #send;
  #file;
  #databases;
  #values;
  #backups;
  // bundle has the same keys as text, for the backup.
  #identity = { account: undefined, keys: undefined, bundle: undefined };
  #running = false;
  #starting;
  #creating = false;
  #ownership = new ChannelOwnership();
  #channels = Object.create(null);
  #subscriptions = new Map();
  #ownIndex;
  #ownRequests = 0;
  // This process is ending because the installation goes on in another way.
  #ending;
  #stopping = false;

  // send delivers { type: "message", client, message }, { type: "installed" } and
  // { type: "saveFailed", error } to the application.
  constructor(pdr, send) {
    this.#pdr = pdr;
    this.#send = send;
  }

  // Mode create refuses an existing file and mode open a missing or unfinished one. Mode start is
  // for an application without a finished installation: it creates one or continues an unfinished one.
  // backupPause is only for tests; see Backups.
  async open({ path, mode, identity, backupPause }) {
    if (this.#file) throw new Error("An installation is already open");
    if (!["create", "open", "start"].includes(mode)) throw new Error("Expected mode create, open or start");
    if (identity) await this.#setIdentity(identity);
    const file = mode === "create" || (mode === "start" && !existsSync(path)) ? InstallationFile.create(path) : await this.#openFile(path);
    if (file.state !== "complete") {
      if (mode === "open") {
        file.close();
        throw new Error("The installation was never completed");
      }
      file.forgetDatabases();
    }
    this.#file = file;
    rmSync(this.#restoredPath, { force: true });
    this.#backups = new Backups({ file, directory: dirname(path), identity: this.#identity, pause: backupPause });
    file.onFailure = error => this.#send({ type: "saveFailed", error: error.message });
    const values = createKeyValues(file, this.#identity);
    this.#values = createWindowKeyValues(values);
    this.#databases = createDatabaseFactory(file);
    this.#pdr.configureNodeKeyValueStore(values);
    this.#pdr.configureNodeLocalDatabaseFactory(this.#databases);
    this.#pdr.configureGroupedStorage(() => file.commit());
    if (this.#isUnchanging) this.#pdr.configureReadOnly();
    if (file.access === "recovering") this.#pdr.configureRecovering();
    this.#pdr.onRecovery(event => this.#onRecovery(event));
    this.#pdr.receivePDRStatusMessageChannel((action, message, target = "overlay") => {
      for (const [index, channel] of Object.entries(this.#channels)) {
        if (Number(index) !== this.#ownIndex) channel.postMessage({ responseType: "PDRMessage", action, message, target });
      }
    });
    this.#ownIndex = this.#ownership.connect(OWN_CLIENT) / CHANNEL_WIDTH;
    return { state: file.state, access: file.access, account: file.getValue(ACCOUNT_KEY), stoppedCleanly: file.stoppedCleanly };
  }

  async #openFile(path) {
    for (const start = Date.now(); ; await delay(200)) {
      try {
        return InstallationFile.open(path);
      } catch (error) {
        if (!error.inUse || Date.now() - start > IN_USE_LIMIT) throw error;
      }
    }
  }

  async #setIdentity({ userId, keys }) {
    const imported = await importIdentity(userId, keys);
    this.#identity.account = userId;
    this.#identity.keys = imported;
    this.#identity.bundle = keys;
  }

  // Gives the host the keys of the account, after checking that they belong together.
  async setIdentity(identity) {
    this.#requireOpen();
    if (this.#running || this.#creating) throw new Error("The keys are already in use");
    if (this.#file.state === "complete" && this.#file.getValue(ACCOUNT_KEY) !== identity.userId) throw new Error("The keys belong to another account");
    await this.#setIdentity(identity);
  }

  connect(client) {
    this.#requireOpen();
    const channelId = this.#ownership.connect(client);
    this.#subscriptions.set(client, new Map());
    this.#channels[channelId / CHANNEL_WIDTH] = { postMessage: message => this.#deliver(client, message) };
    this.#send({ type: "message", client, message: { responseType: "WorkerResponse", serviceWorkerMessage: "channelId", channelId } });
  }

  disconnect(client) {
    const index = this.#ownership.disconnect(client) / CHANNEL_WIDTH;
    // The PDR may still answer earlier requests; those answers have nowhere to go.
    this.#channels[index] = { postMessage: message => this.#observe(message) };
    // The PDR handles requests in order, so this also ends subscriptions that it has not started yet.
    for (const [corrId, { subject, predicate }] of this.#subscriptions.get(client)) {
      this.#pdr.handleClientRequest(this.#pdr, this.#channels, { data: { proxyRequest: "unsubscribe", request: { subject, predicate, corrId } } });
    }
    this.#subscriptions.delete(client);
  }

  status() {
    return {
      pid: process.pid,
      clients: Object.fromEntries([...this.#subscriptions].map(([client, subscriptions]) => [client, subscriptions.size])),
    };
  }

  keyValue(client, { operation, key, value }) {
    this.#requireOpen();
    this.#ownership.requireClient(client);
    if (!Object.hasOwn(this.#values, operation)) throw new Error(`Key-value operation ${operation} is not supported`);
    return this.#values[operation](key, value);
  }

  #deliver(client, message) {
    this.#send({ type: "message", client, message: this.#observe(message) });
  }

  // Follows how far the installation and the PDR are. Returns the message for the client.
  #observe(message) {
    if (message.serviceWorkerMessage === "createAccount") {
      this.#creating = false;
      if (message.createSuccesful.success) {
        try {
          // MyContexts reads these values to see whether there is an installation, and whose.
          this.#file.markComplete({ [ACCOUNT_KEY]: this.#identity.account, installationComplete: true });
          this.#send({ type: "installed" });
        } catch (error) {
          message = { ...message, createSuccesful: { success: false, reason: error.message } };
        }
      }
    }
    if (message.serviceWorkerMessage === "runPDR") {
      this.#running ||= message.startSuccesful === true;
      // This version works with the data, so the copy from before the update is no longer needed.
      if (this.#running) for (const part of ["", "-wal"]) rmSync(`${this.#file.path}.before-update${part}`, { force: true });
      this.#starting?.resolve();
    }
    return message;
  }

  async receive(client, message) {
    this.#requireOpen();
    if (LOG_REQUESTS.has(message?.proxyRequest)) {
      this.#ownership.requireClient(client);
    } else {
      this.#ownership.validate(client, message);
    }
    const request = message.proxyRequest;
    if (request === undefined) {
      this.#follow(client, message);
    } else {
      if (!ACCEPTED_PROXY_REQUESTS.has(request) && !LOG_REQUESTS.has(request)) throw new Error(`Request ${request} is not supported`);
      if (request === "unsubscribe") this.#subscriptions.get(client).delete(message.request.corrId);
      if (request === "createAccount") {
        if (this.#creating || this.#file.state !== "installing") throw new Error("This installation already has an account");
        this.#requireAccount(message.perspectivesUser, message.pouchdbuser);
        this.#creating = true;
        await this.#removeFailedAttempt();
        this.#file.groupWrites();
      }
      if (request === "runPDR") {
        if (this.#file.state !== "complete") throw new Error("The installation is not complete");
        if (this.#hasMoved) throw new Error("This installation has moved to another computer");
        this.#requireAccount(message.username, message.pouchdbuser);
        if (!this.#running) this.#starting ??= Promise.withResolvers();
        this.#file.groupWrites();
      }
    }
    this.#pdr.handleClientRequest(this.#pdr, this.#channels, { data: message });
  }

  // Remembers which subscriptions must end when the client goes away.
  #follow(client, { request, corrId, subject, predicate, onlyOnce }) {
    const subscriptions = this.#subscriptions.get(client);
    if (request === "Unsubscribe") subscriptions.delete(corrId);
    else if (onlyOnce !== true) subscriptions.set(corrId, { subject, predicate });
  }

  async #removeFailedAttempt() {
    for (const name of this.#file.databaseNames()) {
      if (!name.includes("-mrview-")) await this.#databases(name).destroy();
    }
  }

  #requireOpen() {
    if (!this.#file) throw new Error("No installation is open");
    if (this.#ending) throw new Error("The PDR is stopping");
  }

  #requireAccount(name, user) {
    if (!this.#identity.keys) throw new Error("The keys of this account are not available");
    if (name !== this.#identity.account || user?.perspectivesUser !== this.#identity.account) throw new Error("The keys belong to another account");
  }

  // Finishes and saves all accepted work, records that and closes the file. The caller must not hand
  // over new work meanwhile. After a failure nothing has been closed and stopping can be tried again.
  async stop() {
    if (this.#ending) return this.#ending;
    if (!this.#file) return;
    this.#stopping = true;
    await this.#stop().finally(() => { this.#stopping = false; });
  }

  async #stop() {
    if (this.#file.failure) {
      // What the PDR has in memory no longer fits what is in the file; the file is right.
      await this.#backups.stop();
      this.#file.retry();
      return this.#close();
    }
    await this.#backups.stop();
    await this.#stopPdr();
    this.#close();
  }

  async #stopPdr() {
    this.#stopping = true;
    try {
      await this.#endPdr();
    } catch (error) {
      this.#stopping = false;
      throw error;
    }
  }

  async #endPdr() {
    await this.#starting?.promise;
    if (this.#running) {
      // This request is handled after all earlier ones; whether it succeeds is for stopPDR to say.
      await this.#save().catch(() => {});
      await new Promise((resolve, reject) => {
        this.#pdr.stopPDR(({ success, reason }) => () => success ? resolve() : reject(new Error(reason)))();
      });
      this.#running = false;
    }
    if (this.#file.failure) throw this.#file.failure;
  }

  #close() {
    this.#file.markStopped();
    this.#file.close();
    this.#file = undefined;
  }

  get isOpen() {
    return this.#file !== undefined;
  }

  get #hasMoved() {
    return this.#file.access === "retiring" || this.#file.access === "retired";
  }

  get #isUnchanging() {
    return this.#file.access === "readonly" || this.#file.access === "superseded";
  }

  get #restoredPath() {
    return `${this.#file.path}.restored`;
  }

  backupStatus() {
    this.#requireOpen();
    return { state: this.#file.state, access: this.#file.access, since: this.#file.accessSince ?? undefined, ...this.#backups.status() };
  }

  configureBackup(settings) {
    this.#requireOpen();
    this.#backups.configure(settings);
  }

  backupNow() {
    this.#requireOpen();
    if (this.#file.access !== "writable" || this.#file.state !== "complete") throw new Error("There is nothing to back up");
    return this.#backups.make();
  }

  // Makes the last backup of this installation, which then can only go on where that is restored. After
  // the PDR has stopped a failure is not an exception: the status tells, and this can be done again.
  // The process has to end after this and the next three.
  async move() {
    this.#requireOpen();
    if ((this.#file.access !== "writable" && !this.#hasMoved) || this.#file.state !== "complete") throw new Error("There is nothing to move");
    if (!this.#backups.isSetUp) throw new BackupError("notSetUp");
    if (this.#file.access === "writable") {
      await this.#stopPdr();
      this.#file.markStopped();
      this.#file.setAccess("retiring", new Date().toISOString());
    }
    await this.#backups.makeLast("final").catch(() => {});
    this.#close();
  }

  // Makes way for another version of the application. The process has to end after this. When this is an
  // exception nothing has ended and the user can go on. backup is "made", "failed", or "none" if there are
  // no backups of this installation; then the application keeps a copy of the file.
  async prepareUpdate() {
    this.#requireOpen();
    if (this.#creating) throw new Error("The installation is not complete yet");
    const hasBackups = this.#file.access === "writable" && this.#file.state === "complete" && this.#backups.isSetUp;
    await this.#stopPdr();
    this.#file.markStopped();
    const backup = hasBackups ? await this.#backups.makeLast("ordinary").then(() => "made", () => "failed") : "none";
    await this.#backups.stop();
    const account = this.#file.getValue(ACCOUNT_KEY);
    this.#close();
    return { backup, account };
  }

  async cancelMove() {
    this.#requireOpen();
    if (this.#file.access !== "retiring") throw new Error("There is no move to cancel");
    // What there is of the last backup has to go before this installation changes again.
    this.#backups.cancelMove();
    this.#file.setAccess("writable", null);
    this.#close();
  }

  // Opens a backup and checks it. replace then puts it in the place of this installation. Between those
  // the caller stores the keys that are in the result.
  async restore({ source, passphrase }) {
    this.#requireReplaceable();
    const result = await startTask("restore", { source, target: this.#restoredPath, passphrase }).result;
    try {
      await importIdentity(result.account, result.keys);
    } catch (error) {
      throw new BackupError("damaged", { cause: error });
    }
    return result;
  }

  async replace({ source, access }) {
    this.#requireReplaceable();
    const { path } = this.#file;
    const restored = this.#restoredPath;
    if (!existsSync(restored)) throw new Error("No backup has been opened");
    const hadChanges = this.#file.access === "superseded";
    await this.#leave();
    // What was changed here and never shared exists nowhere else.
    if (hadChanges) linkSync(path, join(dirname(path), `superseded ${new Date().toISOString().replaceAll(":", ".")}.mycontexts`));
    renameSync(restored, path);
    // Otherwise a power failure could undo this, but not the next.
    saveDirectory(dirname(path));
    if (access === "writable") await setStage(source, STAGE.used).catch(error => console.error("Could not mark the backup as used:", error.message));
  }

  // Removes an earlier state that was only opened to consult it. Returns whose it was.
  async discard() {
    this.#requireOpen();
    if (this.#file.access !== "readonly") throw new Error("Only an opened backup can be closed");
    const { path } = this.#file;
    const account = this.#file.getValue(ACCOUNT_KEY);
    await this.#leave();
    rmSync(path);
    return { account };
  }

  // The user goes on with this copy, because the computer that it was made on is lost. The process has to
  // end after this. The next one does the work; see recovery.md of perspectives-core.
  async recover() {
    this.#requireOpen();
    if (!["readonly", "recovering", "superseded"].includes(this.#file.access)) throw new Error("There is nothing to recover");
    const backupMade = this.#file.access === "readonly" ? this.#file.accessSince : null;
    await this.#stopPdr();
    this.#file.startRecovery(new Date().toISOString(), { beginRecovery: { backupMade } });
    this.#close();
  }

  async recoveryStatus() {
    this.#requireOpen();
    if (!this.#running) return undefined;
    return new Promise((resolve, reject) => {
      this.#pdr.recoveryProgress(({ success, status }) => () =>
        success ? resolve(status === null ? undefined : JSON.parse(status)) : reject(new Error("The PDR cannot tell how far recovery is")))();
    });
  }

  // Go on, although not everybody has told what he knows.
  continueWithout() {
    this.#requireOpen();
    if (this.#file.access !== "recovering" || !this.#running) throw new Error("There is nothing to recover");
    this.#pdr.continueWithoutContacts();
  }

  // The PDR has recovered, or has heard that the user went on elsewhere.
  #onRecovery(event) {
    const access = { finished: "writable", superseded: "superseded" }[event];
    // What is missed here is reported again at the next start.
    if (this.#ending || this.#stopping || !access || access === this.#file?.access || this.#isUnchanging || this.#hasMoved) return;
    this.#ending = this.#restart(access);
  }

  // Another process continues with the new access. The PDR may still be starting, and is busy with what it
  // has just reported; stopping waits for that.
  async #restart(access) {
    try {
      await this.#starting?.promise;
      this.#send({ type: "restarting" });
      await this.#backups.stop();
      await this.#stopPdr();
      this.#file.markStopped();
      this.#file.setAccess(access, access === "writable" ? null : new Date().toISOString());
      this.#close();
    } catch (error) {
      // The next process hears the same from the PDR.
      console.error("Could not end after a change in recovery:", error);
    }
    this.#send({ type: "ended" });
  }

  #requireReplaceable() {
    this.#requireOpen();
    // Until there is a file to go on with, this is the only complete copy.
    if (this.#hasMoved && !this.#backups.hasFinal) throw new Error("The last backup of this installation has to be made first");
    if (this.#creating || (this.#file.access === "writable" && this.#file.state !== "installing")) throw new Error("The installation on this computer is still in use");
  }

  async #leave() {
    const { path } = this.#file;
    await this.#stopPdr();
    await this.#backups.stop();
    this.#backups.forget();
    this.#close();
    // Its log would be taken for that of the next file with this name.
    if (existsSync(`${path}-wal`)) throw new Error("The installation is still in use");
  }

  #save() {
    return new Promise((resolve, reject) => {
      this.#channels[this.#ownIndex] = {
        postMessage: message => message.responseType === "APIerror" ? reject(new Error(message.error)) : resolve(),
      };
      this.#pdr.handleClientRequest(this.#pdr, this.#channels, {
        data: {
          request: "Save", subject: "", predicate: "", object: "", contextDescription: {}, onlyOnce: true,
          corrId: this.#ownIndex * CHANNEL_WIDTH + this.#ownRequests++,
        },
      });
    });
  }
}
