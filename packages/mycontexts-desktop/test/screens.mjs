// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

/* global location -- in functions that run in a window */

// What tests of several milestones do in the windows of the desktop application.

// Opens a context as MyContexts itself does: in a new window.
export async function openContext(app, window, externalRole) {
  const known = await app.windows();
  await window.run(role => { window.open(`${location.href.split("?")[0]}?opencontext=${encodeURIComponent(role)}`); }, externalRole);
  const label = await window.waitFor("a new window", async () => (await app.windows()).find(name => !known.includes(name)));
  return app.window(label);
}
