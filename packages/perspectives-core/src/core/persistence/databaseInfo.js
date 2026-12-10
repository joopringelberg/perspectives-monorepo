// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

const databaseInfoChecks = new WeakMap();

export function withDatabaseInfoCache(createDatabase, fetch)
{
  const database = createDatabase(async (url, options) => {
    const response = await fetch(url, options);
    // A document 404 may also mean that the database was deleted.
    if (response.status === 404)
    {
      databaseInfoChecks.delete(database);
    }
    return response;
  });
  return database;
}

export async function readDatabaseInfo(database)
{
  if (database.adapter !== "http" && database.adapter !== "https")
  {
    return database.info();
  }

  // PouchDB's remote info() does not check the HTTP status before returning JSON.
  const response = await database.fetch("");
  const body = await response.json();
  if (!response.ok)
  {
    throw {
      status: response.status,
      name: body.error || "database_info",
      message: body.reason || response.statusText,
      error: body.error || true
    };
  }
  return body;
}

function databaseInfoEffect(readInfo, database)
{
  return function(onError, onSuccess)
  {
    readInfo(database).then(onSuccess, err => onError(new Error(JSON.stringify({
      status: err.status,
      name: err.name || err.constructor.name,
      message: err.message || err.reason || "Database info request failed",
      error: err.error || err.message || true
    }))));
    return function(_cancelError, _cancelerError, cancelerSuccess)
    {
      cancelerSuccess();
    };
  };
}

export function databaseInfoImpl(database)
{
  return databaseInfoEffect(readDatabaseInfo, database);
}

export function ensureDatabaseInfoImpl(database)
{
  return databaseInfoEffect(db => {
    let check = databaseInfoChecks.get(db);
    if (!check)
    {
      check = readDatabaseInfo(db);
      databaseInfoChecks.set(db, check);
      check.catch(() => {
        if (databaseInfoChecks.get(db) === check)
        {
          databaseInfoChecks.delete(db);
        }
      });
    }
    return check;
  }, database);
}
