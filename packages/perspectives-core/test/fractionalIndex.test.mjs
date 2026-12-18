// SPDX-License-Identifier: GPL-3.0-or-later

import assert from "node:assert/strict";
import { test } from "node:test";
import { nextRank, rankBetween } from "../src/core/computedValues/fractionalIndex.js";

test("ranks support append, prepend and insertion without floating point exhaustion", () => {
  let upper = nextRank(null);
  const lower = rankBetween(null, upper);
  for (let i = 0; i < 1000; i++) {
    const middle = rankBetween(lower, upper);
    assert.ok(lower < middle && middle < upper);
    upper = middle;
  }
  for (let i = 0; i < 1000; i++) {
    const previous = upper;
    upper = nextRank(previous);
    assert.ok(previous < upper);
  }
});

test("prefix and alphabet boundaries retain lexical ordering", () => {
  for (const [lower, upper] of [[null, "1"], ["A", "A01"], ["0z", "1"], ["z", null], [null, "0001"]]) {
    const middle = rankBetween(lower, upper);
    assert.ok(lower === null || lower < middle);
    assert.ok(upper === null || middle < upper);
  }
});

test("invalid and equal bounds fail explicitly", () => {
  for (const bounds of [["A", "A"], ["B", "A"], ["A0", null], ["", null], [null, "!"]]) {
    assert.throws(() => rankBetween(...bounds));
  }
});
