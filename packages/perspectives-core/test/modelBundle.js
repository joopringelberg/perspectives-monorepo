// SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import { strFromU8, unzipSync } from "fflate";

export const inspectArchive = archive => () => {
  const entries = unzipSync(archive);
  const index = JSON.parse(strFromU8(entries["attachments.json"]));
  const translation = index.find(item => item.name === "translationtable.json");
  const binary = index.find(item => item.name === "binary.dat");
  return {
    document: strFromU8(entries["document.json"]),
    names: index.map(item => item.name),
    translation: translation ? strFromU8(entries[translation.path]) : "",
    binary: binary ? Array.from(entries[binary.path]) : [],
    binaryType: binary ? binary.contentType : ""
  };
};

export const binaryData = () => Uint8Array.of(0, 255, 13, 128);

export const countBundleOperations = database => document => () => {
  const counts = { modelGets: 0, modelAttachments: 0, modelPuts: 0, recoveryPuts: 0 };
  const get = database.get;
  const getAttachment = database.getAttachment;
  const put = database.put;
  database.get = function (id, ...args) {
    if (id === document) counts.modelGets++;
    return get.call(this, id, ...args);
  };
  database.getAttachment = function (id, ...args) {
    if (id === document) counts.modelAttachments++;
    return getAttachment.call(this, id, ...args);
  };
  database.put = function (doc, ...args) {
    if (doc._id === document) counts.modelPuts++;
    if (doc._id === `${document}.last-known-good`) counts.recoveryPuts++;
    return put.call(this, doc, ...args);
  };
  return () => ({ ...counts });
};

export const changeModelBeforeSecondRead = database => document => () => {
  const get = database.get;
  let latestReads = 0;
  database.get = function (id, ...args) {
    if (id !== document || typeof args[0] !== "function" || ++latestReads !== 2) {
      return get.call(this, id, ...args);
    }
    const callback = args[0];
    return get.call(this, id, (error, doc) => {
      if (error) return callback(error);
      return this.put({ ...doc, concurrentTestUpdate: true }, putError => {
        if (putError) return callback(putError);
        return get.call(this, id, ...args);
      });
    });
  };
};

export const failNextModelReadback = database => document => () => {
  const put = database.put;
  const getAttachment = database.getAttachment;
  let failRead = false;
  database.put = function (doc, ...args) {
    const callback = args[args.length - 1];
    if (doc._id === document) {
      args[args.length - 1] = (error, result) => {
        if (!error) failRead = true;
        callback(error, result);
      };
    }
    return put.call(this, doc, ...args);
  };
  database.getAttachment = function (id, ...args) {
    if (id === document && failRead) {
      failRead = false;
      return args[args.length - 1]({ status: 500, name: "test_readback", message: "Injected readback failure", error: true });
    }
    return getAttachment.call(this, id, ...args);
  };
};
