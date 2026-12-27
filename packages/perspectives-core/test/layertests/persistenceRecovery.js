// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { createServer } from "node:http";
import { URL } from "node:url";

export function remoteDatabase(onError, onSuccess)
{
  let exists = true;
  const documents = new Map();
  const counts = { checks: 0, creates: 0, reads: 0, writes: 0 };
  const server = createServer(async (request, response) => {
    const send = (status, body) => {
      response.writeHead(status, { "content-type": "application/json" });
      response.end(JSON.stringify(body));
    };
    const path = new URL(request.url, "http://localhost").pathname;
    if (path === "/regression/" || path === "/regression")
    {
      if (request.method === "PUT")
      {
        counts.creates++;
        if (exists)
        {
          send(412, { error: "file_exists", reason: "Database already exists." });
        }
        else
        {
          exists = true;
          send(201, { ok: true });
        }
      }
      else
      {
        counts.checks++;
        send(exists ? 200 : 404, exists
          ? { db_name: "regression", doc_count: documents.size }
          : { error: "not_found", reason: "Database does not exist." });
      }
      return;
    }
    if (request.method === "GET") counts.reads++;
    if (request.method === "PUT") counts.writes++;
    if (!exists)
    {
      send(404, { error: "not_found", reason: "Database does not exist." });
      return;
    }
    const id = decodeURIComponent(path.slice("/regression/".length));
    if (request.method === "GET")
    {
      const document = documents.get(id);
      send(document ? 200 : 404, document || { error: "not_found", reason: "missing" });
    }
    else if (request.method === "PUT")
    {
      let body = "";
      for await (const chunk of request) body += chunk;
      const document = JSON.parse(body);
      const previous = documents.get(id);
      if (document._rev !== previous?._rev)
      {
        send(409, { error: "conflict", reason: "Document update conflict." });
        return;
      }
      const revision = `${previous ? Number.parseInt(previous._rev, 10) + 1 : 1}-saved`;
      documents.set(id, { ...document, _rev: revision });
      send(201, { ok: true, id, rev: revision });
    }
    else
    {
      send(405, { error: "method_not_allowed" });
    }
  });
  server.once("error", onError);
  server.listen(0, "127.0.0.1", () => {
    onSuccess({
      url: `http://127.0.0.1:${server.address().port}/`,
      counts: () => ({ ...counts }),
      removeDatabase: () => { exists = false; documents.clear(); },
      close: (closeError, closeSuccess) => {
        server.close(error => error ? closeError(error) : closeSuccess());
        return (_error, _onError, onSuccess) => onSuccess();
      }
    });
  });
  return (_error, _onError, onSuccess) => server.close(() => onSuccess());
}

export function rejectingBackupServer(onError, onSuccess)
{
  const paths = [];
  const server = createServer((request, response) => {
    paths.push(new URL(request.url, "http://localhost").pathname);
    response.writeHead(403, { "content-type": "application/json" });
    response.end(JSON.stringify({ error: "forbidden", reason: "injected backup failure" }));
  });
  server.once("error", onError);
  server.listen(0, "127.0.0.1", () => onSuccess({
    url: `http://127.0.0.1:${server.address().port}/`,
    paths: () => [...paths],
    close: (closeError, closeSuccess) => {
      server.close(error => error ? closeError(error) : closeSuccess());
      return (_error, _onError, onSuccess) => onSuccess();
    },
  }));
  return (_error, _onError, onSuccess) => server.close(() => onSuccess());
}

export function recoveringDatabase()
{
  let writable = false;
  return {
    database: {
      adapter: "memory",
      info: async () => ({ db_name: "stub", doc_count: 0 }),
      get(_id, options, callback)
      {
        const done = typeof options === "function" ? options : callback;
        done({ status: 404, name: "not_found", message: "missing", error: true });
      },
      put(doc, _options, callback)
      {
        if (writable)
        {
          callback(null, { ok: true, id: doc._id, rev: "1-saved" });
        }
        else
        {
          callback({ status: 503, name: "unavailable", message: "Simulated write failure", error: true });
        }
      }
    },
    allowWrites: () => { writable = true; }
  };
}
