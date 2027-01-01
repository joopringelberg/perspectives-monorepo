// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Kept in memory, because this is needed for every change.
let locks = { peers: [], items: [] };

export function setLocks(next)
{
  return () => { locks = next; };
}

export function getLocks()
{
  return locks;
}
