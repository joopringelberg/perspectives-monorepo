// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Runs the PDR for one installation and lets clients (windows) talk to it.

import { ChannelOwnership } from "./channel-ownership.mjs";
import { importIdentity } from "./identity-bundle.mjs";
import { InstallationFile } from "./installation-file.mjs";
import { createKeyValues } from "./key-values.mjs";
import { createDatabaseFactory } from "./pouch-storage.mjs";

const CHANNEL_WIDTH = 1_000_000;
const OWN_CLIENT = "(host)";
// Replacing, resetting or removing an installation needs a backup first and is not offered here.
const ACCEPTED_PROXY_REQUESTS = new Set([
  "pdrStarted", "isUserLoggedIn", "createAccount", "runPDR", "unsubscribe", "resolveUserIntegrityChoice",
]);
const LOG_REQUESTS = new Set(["setLogLevelForTopic", "disableLogTopic", "disableLogging", "enableTimingTracing"]);

export class PdrHost {
  #pdr;
  #send;
  #file;
  #account;
  #running = false;
  #creating = false;
  #ownership = new ChannelOwnership();
  #channels = Object.create(null);
  #ownRequests = 0;

  // send delivers { client, message } to the application.
  constructor(pdr, send) {
    this.#pdr = pdr;
    this.#send = send;
  }

  async open({ path, mode, identity }) {
    if (this.#file) throw new Error("An installation is already open");
    if (mode !== "create" && mode !== "open") throw new Error("Expected mode create or open");
    const keys = await importIdentity(identity.userId, identity.keys);
    const file = mode === "create" ? InstallationFile.create(path) : InstallationFile.open(path);
    if (mode === "open" && file.state !== "complete") {
      file.close();
      throw new Error("The installation was never completed");
    }
    this.#file = file;
    this.#account = identity.userId;
    this.#pdr.configureNodeKeyValueStore(createKeyValues(file, { account: identity.userId, keys }));
    this.#pdr.configureNodeLocalDatabaseFactory(createDatabaseFactory(file));
    this.#pdr.receivePDRStatusMessageChannel((action, message, target = "overlay") => {
      for (const [index, channel] of Object.entries(this.#channels)) {
        if (Number(index) !== this.#ownIndex) channel.postMessage({ responseType: "PDRMessage", action, message, target });
      }
    });
    this.#ownIndex = this.#ownership.connect(OWN_CLIENT) / CHANNEL_WIDTH;
    return { state: file.state };
  }

  #ownIndex;

  connect(client) {
    this.#requireOpen();
    const channelId = this.#ownership.connect(client);
    this.#channels[channelId / CHANNEL_WIDTH] = { postMessage: message => this.#deliver(client, message) };
    this.#send({ client, message: { responseType: "WorkerResponse", serviceWorkerMessage: "channelId", channelId } });
  }

  disconnect(client) {
    const index = this.#ownership.disconnect(client) / CHANNEL_WIDTH;
    // The PDR may still answer earlier requests; those answers have nowhere to go.
    this.#channels[index] = { postMessage() {} };
  }

  #deliver(client, message) {
    if (message.serviceWorkerMessage === "createAccount") {
      this.#creating = false;
      if (message.createSuccesful.success) {
        try {
          this.#file.markComplete();
        } catch (error) {
          message = { ...message, createSuccesful: { success: false, reason: error.message } };
        }
      }
    }
    if (message.serviceWorkerMessage === "runPDR") this.#running = message.startSuccesful === true;
    this.#send({ client, message });
  }

  receive(client, message) {
    this.#requireOpen();
    if (LOG_REQUESTS.has(message?.proxyRequest)) {
      this.#ownership.requireClient(client);
    } else {
      this.#ownership.validate(client, message);
    }
    const request = message.proxyRequest;
    if (request !== undefined) {
      if (!ACCEPTED_PROXY_REQUESTS.has(request) && !LOG_REQUESTS.has(request)) throw new Error(`Request ${request} is not supported`);
      if (request === "createAccount") {
        if (this.#creating || this.#file.state !== "installing") throw new Error("This installation already has an account");
        this.#requireAccount(message.perspectivesUser, message.pouchdbuser);
        this.#creating = true;
      }
      if (request === "runPDR") {
        if (this.#file.state !== "complete") throw new Error("The installation is not complete");
        this.#requireAccount(message.username, message.pouchdbuser);
      }
    }
    this.#pdr.handleClientRequest(this.#pdr, this.#channels, { data: message });
  }

  #requireOpen() {
    if (!this.#file) throw new Error("No installation is open");
  }

  #requireAccount(...names) {
    const [name, user] = names;
    if (name !== this.#account || user?.perspectivesUser !== this.#account) throw new Error("The keys belong to another account");
  }

  // Saves what the PDR still holds in memory and closes the file.
  async stop() {
    if (!this.#file) return;
    try {
      if (this.#running) await this.#save();
      if (this.#file.failure) throw this.#file.failure;
    } finally {
      this.#file.close();
      this.#file = undefined;
    }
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
