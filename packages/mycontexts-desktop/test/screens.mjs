// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

/* global document, File, FocusEvent, history, location -- in functions that run in a window */

// What tests of several milestones do in the windows of the desktop application.

import { setTimeout as delay } from "node:timers/promises";

export async function openInstaller(window, deviceName) {
  await window.waitForText("Welcome to MyContexts!");
  await window.click("Install");
  await window.fill("#formDeviceName", deviceName);
  return window;
}

export async function finishInstallation(window) {
  await window.click("Start using MyContexts", "button", 90_000);
  await window.waitForText("History", 60_000);
}

// Types in a field, which keeps the focus. MyContexts builds a form once more in the first moments after a
// page has opened; that can replace the field.
export const typeText = (page, field, text) => page.waitFor("the text in the field", async () => {
  await page.fill(field, text);
  await page.run(selector => { document.querySelector(selector).focus(); }, field);
  await delay(500);
  return page.run((selector, text) => document.querySelector(selector)?.value === text, field, text);
});

export const leaveField = (page, field) =>
  page.run(selector => { document.querySelector(selector).dispatchEvent(new FocusEvent("focusout", { bubbles: true })); }, field);

// Follows a property in a window, as a screen does.
export const follow = (window, name, role, property, roleType) => window.run(async (name, role, property, roleType) => {
  window[name] = [];
  await (await window.pdr).getProperty(role, property, roleType, values => window[name].push(values[0]));
}, name, role, property, roleType);
export const followed = (window, name) => window.run(name => window[name], name);

// Opens a context as MyContexts itself does: in a new window.
export async function openContext(app, window, externalRole) {
  // In a browser, by its address.
  if (app.open) return app.open(`https://mycontexts.com/?opencontext=${encodeURIComponent(externalRole)}`);
  const known = await app.windows();
  await window.run(role => { window.open(`${location.href.split("?")[0]}?opencontext=${encodeURIComponent(role)}`); }, externalRole);
  const label = await window.waitFor("a new window", async () => (await app.windows()).find(name => !known.includes(name)));
  return app.window(label);
}

// Performs an action that MyContexts shows in the menu of a screen: one on a role that the user has a
// perspective on. The role is the external role of the context if there is no other.
export const runAction = (window, context, userRole, action, role) => window.run(async (context, userRole, action, role) => {
  const pdr = await window.pdr;
  const perspectives = await new Promise((resolve, reject) => pdr.getPerspectives(context, userRole, resolve, true, reject));
  for (const perspective of perspectives) {
    const instance = role ?? `${context}$External`;
    const found = [perspective.actions, perspective.roleInstances?.[instance]?.actions]
      .flatMap(actions => Object.entries(actions ?? {})).find(([, name]) => name === action);
    if (found) return void await pdr.action(instance, context, perspective.id, found[0], userRole);
  }
  throw new Error(`There is no action ${action}`);
}, context, userRole, action, role);

const SOCIAL_ENVIRONMENT = "def:#TheSocialEnvironment";

// The file that the action "Export for another installation" of the Address Book makes.
export async function exportIdentity(window, id) {
  await runAction(window, SOCIAL_ENVIRONMENT, id("SocialEnvironment$Me"), "Export for another installation");
  return window.waitFor("the identity file", () => window.run(async (external, property) => {
    const file = await (await window.pdr).getFile(external, property);
    return file && { name: file.name, isFile: file instanceof File, text: await file.text() };
  }, `${SOCIAL_ENVIRONMENT}$External`, id("SocialEnvironment$External$MyIdentity")));
}

// In the installation screen.
export async function chooseFurtherInstallation(window, identity) {
  await window.click("Not my first installation", "label, .form-check, .row");
  await window.run(() => { document.querySelector(".modal-body input[type=checkbox]").click(); });
  await window.choose("#formIdentityFileUpload", identity.name, "application/json", identity.text);
}

const BROKER_SERVICE = "pub:https://perspectives.domains/cw_bigbangsdatabase/#BigBangsBrokerService";

// Signs up to the broker service, as the pages of MyContexts explain. bs gives the stable names of
// model BrokerServices.
export async function signUp(app, window, bs) {
  const page = await openContext(app, window, `${BROKER_SERVICE}$External`);
  await page.click("Add the service", "a");
  await page.waitForText("Service available, sign up!");
  await page.click("Broker Services Management", "a");
  await page.waitForText("Sign up to a service");
  const manager = bs("BrokerServices$Manager");
  const { context, broker } = await page.waitFor("the service", () => page.run(async (manager, roleType) => {
    const pdr = await window.pdr;
    const context = history.state.selectedContext.replace("$External", "");
    const [broker] = await new Promise((resolve, reject) => pdr.getRol(context, roleType, resolve, true, reject));
    return broker && { context, broker };
  }, manager, bs("BrokerServices$PublicBrokers")));
  await runAction(page, context, manager, "Sign me up", broker);
  await page.waitForText("You can connect to peers");
  return page;
}

export const getProperty = (window, role, property, roleType) => window.run(async (role, property, roleType) => {
  const pdr = await window.pdr;
  return new Promise((resolve, reject) => pdr.getProperty(role, property, roleType, values => resolve(values[0]), true, reject));
}, role, property, roleType);

// Makes an invitation with the pages of MyContexts. id gives the stable names of model System.
export async function invite(app, window, id, message) {
  const system = `def:#${await window.pdr("getSystemIdentifier")}`;
  const invitations = page => page.run(async (system, type) => {
    const pdr = await window.pdr;
    const roles = await new Promise((resolve, reject) => pdr.getRol(system, type, resolve, true, reject));
    return Promise.all(roles.map(role => new Promise((resolve, reject) => pdr.getBinding(role, values => resolve(values[0]), true, reject))));
  }, system, id("PerspectivesSystem$OutgoingInvitations"));
  const page = await openContext(app, window, `${system}$External`);
  await page.waitForText("Create a new invitation");
  const before = await invitations(page);
  await page.click("clicking here", "a");
  const invitation = await page.waitFor("an invitation", async () => (await invitations(page)).find(role => role && !before.includes(role)));
  const inviter = id("Invitation$Inviter");
  await window.pdr("setProperty", invitation, id("Invitation$External$Message"), message, inviter);
  await runAction(window, invitation.replace("$External", ""), inviter, "Create invitation");
  const file = await window.waitFor("the invitation file", () => window.run(async (role, property) => {
    const file = await (await window.pdr).getFile(role, property);
    return file && file.text();
  }, invitation, id("Invitation$External$SerialisedInvitation")));
  const code = await getProperty(window, invitation, id("Invitation$External$ConfirmationCode"), `${id("Invitation")}$External`);
  return { invitation, file, code: String(code) };
}

// Opens the invitation file, enters the code that the inviter told and accepts.
export async function acceptInvitation(app, window, id, { invitation, file, code }) {
  await window.click("Context actions", "button, a, [role=button], .visually-hidden");
  await window.click("Import contexts and roles", "a, button");
  await window.choose("#selectedFile", "invitation.json", "application/json", file);
  await window.waitForText("Enter the confirmation code");
  await window.fill(".modal-body input[type=text]", code);
  await window.click("Import", ".modal-footer .btn-primary");
  await window.waitFor("the invitation", async () => await getProperty(window, invitation, id("Invitation$External$Message"), `${id("Invitation")}$External`));

  const page = await openContext(app, window, invitation);
  const field = `[id="${id("Invitation$External$EnteredCode")}_${invitation}"]`;
  await typeText(page, field, code);
  await leaveField(page, field);
  await page.click("Accept by clicking here", "a");
  await page.waitForText("You have accepted this invitation");
  return page;
}
