// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

let commitStorage = null;
let readOnly = false;

// For a host whose local databases group everything that is written until commit is called.
// commit must be synchronous and throw if it fails.
export function configureGroupedStorage(commit)
{
  if (typeof commit !== "function") throw new TypeError("Expected a function that commits");
  commitStorage = commit;
}

export function groupsWrites()
{
  return commitStorage !== null;
}

export function commit()
{
  if (commitStorage) commitStorage();
}

// For a host that opens an old copy of an installation, only to consult it.
export function configureReadOnly()
{
  readOnly = true;
}

export function isReadOnly()
{
  return readOnly;
}
