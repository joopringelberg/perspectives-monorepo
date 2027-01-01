// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

let listener = () => {};

// The host hears "finished" when the user can change things again, and "superseded" when this installation has
// been replaced by another one.
export function onRecovery(callback)
{
  listener = callback;
}

export function reportRecovery(event)
{
  return () => listener(event);
}
