// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import test from "node:test";
import { closeDatabaseImpl } from "../src/core/persistence/closeDatabase.js";

const close = database => new Promise((resolve, reject) => closeDatabaseImpl(database)(reject, resolve));

test("overlapping or repeated closes wait for the same completed close", async () => {
  let count = 0;
  let finish;
  const database = { close: () => { count++; return new Promise(resolve => { finish = resolve; }); } };
  const first = close(database);
  const second = close(database);
  await Promise.resolve();
  assert.equal(count, 1);
  finish();
  await Promise.all([first, second]);
  await close(database);
  assert.equal(count, 1);
});

test("a failed close is reported and can be retried", async () => {
  let count = 0;
  const database = { close: () => {
    count++;
    return count === 1 ? Promise.reject(new Error("close failed")) : Promise.resolve();
  } };
  await assert.rejects(close(database), /close failed/);
  await close(database);
  assert.equal(count, 2);
});
