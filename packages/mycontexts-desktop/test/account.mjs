// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// A synthetic account in the desktop host, used through the same proxy calls as the user interface.

import { File } from "node:buffer";
import { clearTimeout, setTimeout } from "node:timers";
import { startHost } from "./host-client.mjs";

const SYSTEM = "model://perspectives.domains#System";

function within(milliseconds, what, promise) {
  let timer;
  const expired = new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error(`${what} took longer than ${milliseconds} ms`)), milliseconds);
  });
  return Promise.race([promise, expired]).finally(() => clearTimeout(timer));
}

// Model names change to stable identifiers when a model is published; clients send the latter.
export function stableNames(mapping, model = SYSTEM) {
  return name => {
    let readable = model;
    let stable = mapping.modelIdentifier;
    for (const part of name.split("$")) {
      readable += `$${part}`;
      const id = mapping.contextCuids[readable] ?? mapping.roleCuids[readable] ?? mapping.propertyCuids[readable];
      if (!id && part !== "External") throw new Error(`Unknown name ${readable}`);
      stable += `$${id ?? part}`;
    }
    return stable;
  };
}

export class Session {
  static async start({ repository, path, mode, userId, keys }) {
    const host = await startHost({ fixturePort: repository.port });
    try {
      await within(30_000, "Opening the installation", host.command("open", { path, mode, identity: { userId, keys } }));
      const session = new Session(host, await host.connect(), userId, stableNames(repository.mapping()));
      if (mode === "create") await session.#wait(120_000, "Installing", session.handler.createAccount(userId, session.user, session.#options(true), undefined));
      const started = await session.#wait(60_000, "Starting the PDR", session.handler.runPDR(userId, session.user, session.#options(false)));
      if (!started) throw new Error(`The PDR did not start\n${host.log().slice(-3000)}`);
      session.system = `def:#${await session.#wait(30_000, "The first request", session.proxy.getSystemIdentifier())}`;
      return session;
    } catch (error) {
      await host.kill();
      throw error;
    }
  }

  constructor(host, { proxy, handler, refused, close }, userId, id) {
    Object.assign(this, { host, proxy, handler, refused, close, id });
    this.user = { systemIdentifier: `${userId}desktop`, perspectivesUser: userId };
    this.message = id("Invitation$External$Message");
    this.file = id("Invitation$External$SerialisedInvitation");
    this.inviter = id("Invitation$Inviter");
    this.invitations = id("PerspectivesSystem$OutgoingInvitations");
  }

  #options(isFirstInstallation) {
    return { isFirstInstallation, useSystemVersion: null, myContextsVersion: "3.0.0" };
  }

  #wait(milliseconds, what, promise) {
    const ended = this.host.exited.then(({ code, signal }) => { throw new Error(`${what}: the PDR host ended (${signal ?? code})`); });
    ended.catch(() => {});
    return within(milliseconds, what, Promise.race([promise, this.refused, ended])).catch(error => {
      throw error instanceof Error ? error : new Error(`${what} failed: ${error?.reason ?? error}`);
    });
  }

  // Creates a context and the role that holds it. Returns the external role and the context role.
  async createInvitation() {
    const [invitation, role] = await this.#wait(30_000, "Creating a context", this.proxy.createContext(
      { ctype: this.id("Invitation"), rollen: {}, externeProperties: {} }, this.invitations, this.system, this.id("PerspectivesSystem$User")));
    return { invitation, role };
  }

  setMessage(invitation, text) {
    return this.#wait(30_000, "Setting a property", this.proxy.setProperty(invitation, this.message, text, this.inviter));
  }

  #once(what, request) {
    return this.#wait(30_000, what, new Promise((resolve, reject) => request(resolve, true, reject)));
  }

  async getMessage(invitation) {
    const values = await this.#once("Reading a property", (...rest) =>
      this.proxy.getProperty(invitation, this.message, `${this.id("Invitation")}$External`, ...rest));
    return values[0];
  }

  invitationRoles() {
    return this.#once("Reading roles", (...rest) => this.proxy.getRol(this.system, this.invitations, ...rest));
  }

  async filledBy(role) {
    return (await this.#once("Reading a filler", (...rest) => this.proxy.getBinding(role, ...rest)))[0];
  }

  saveFile(invitation, bytes, name, type) {
    return this.#wait(60_000, "Saving a file", this.proxy.saveFile(
      { roleFileName: invitation, fileName: name, mimeType: type, propertyType: this.file }, new File([bytes], name, { type }), this.inviter));
  }

  getFile(invitation) {
    return this.#wait(60_000, "Reading a file", this.proxy.getFile(invitation, this.file));
  }

  save() {
    return this.#wait(30_000, "Saving", this.proxy.save());
  }

  async stop() {
    await within(60_000, "Stopping", this.host.stop());
    this.close();
  }

  async kill() {
    await this.host.kill();
    this.close();
  }
}
