// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import test from "node:test";
import { handleClientRequest } from "../src/core/proxy.js";

test("windows that ask for the PDR while it starts share one PDR", () => {
  const starting = [];
  const pdr = { runPDR: () => () => () => callback => () => { starting.push(callback); } };
  const answers = [];
  const channels = Object.fromEntries([1, 2, 3].map(client => [client, { postMessage: ({ startSuccesful }) => answers.push([client, startSuccesful]) }]));
  const ask = client => handleClientRequest(pdr, channels, { data: { proxyRequest: "runPDR", channelId: client * 1000000 } });

  ask(1);
  ask(2);
  assert.equal(starting.length, 1);
  assert.deepEqual(answers, []);
  starting[0](true)();
  assert.deepEqual(answers, [[1, true], [2, true]]);
  ask(3);
  assert.equal(starting.length, 1);
  assert.deepEqual(answers.at(-1), [3, true]);
});
