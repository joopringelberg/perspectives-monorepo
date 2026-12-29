// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Runs the PDR for one installation and lets clients (windows) talk to it.

import { existsSync } from "node:fs";
import process from "node:process";
import { setTimeout as delay } from "node:timers/promises";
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
  #identity = { account: undefined, keys: undefined };
  #running = false;
  #starting;
  #creating = false;
  #ownership = new ChannelOwnership();
  #channels = Object.create(null);
  #subscriptions = new Map();
  #ownIndex;
  #ownRequests = 0;

  // send delivers { type: "message", client, message }, { type: "installed" } and
  // { type: "saveFailed", error } to the application.
  constructor(pdr, send) {
    this.#pdr = pdr;
    this.#send = send;
  }

  // Mode create refuses an existing file and mode open a missing or unfinished one. Mode start is
  // for an application without a finished installation: it creates one or continues an unfinished one.
  async open({ path, mode, identity }) {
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
    file.onFailure = error => this.#send({ type: "saveFailed", error: error.message });
    const values = createKeyValues(file, this.#identity);
    this.#values = createWindowKeyValues(values);
    this.#databases = createDatabaseFactory(file);
    this.#pdr.configureNodeKeyValueStore(values);
    this.#pdr.configureNodeLocalDatabaseFactory(this.#databases);
    this.#pdr.configureGroupedStorage(() => file.commit());
    this.#pdr.receivePDRStatusMessageChannel((action, message, target = "overlay") => {
      for (const [index, channel] of Object.entries(this.#channels)) {
        if (Number(index) !== this.#ownIndex) channel.postMessage({ responseType: "PDRMessage", action, message, target });
      }
    });
    this.#ownIndex = this.#ownership.connect(OWN_CLIENT) / CHANNEL_WIDTH;
    return { state: file.state, account: file.getValue(ACCOUNT_KEY), stoppedCleanly: file.stoppedCleanly };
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
  }

  #requireAccount(name, user) {
    if (!this.#identity.keys) throw new Error("The keys of this account are not available");
    if (name !== this.#identity.account || user?.perspectivesUser !== this.#identity.account) throw new Error("The keys belong to another account");
  }

  // Finishes and saves all accepted work, records that and closes the file. The caller must not hand
  // over new work meanwhile. After a failure nothing has been closed and stopping can be tried again.
  async stop() {
    if (!this.#file) return;
    if (this.#file.failure) {
      // What the PDR has in memory no longer fits what is in the file; the file is right.
      this.#file.retry();
      return this.#close();
    }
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
    this.#close();
  }

  #close() {
    this.#file.markStopped();
    this.#file.close();
    this.#file = undefined;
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
