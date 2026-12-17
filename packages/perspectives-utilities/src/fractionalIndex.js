// SPDX-License-Identifier: GPL-3.0-or-later

const digits = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";

export function validateRank(rank) {
  if (typeof rank !== "string" || !/^[0-9A-Za-z]+$/.test(rank) || rank.endsWith("0")) {
    throw new Error("A rank must contain only ASCII letters and digits and cannot end in 0.");
  }
}

// Omitting trailing zeroes makes the set of valid ranks dense under lexical comparison.
export function rankBetween(lower, upper) {
  if (lower !== null) validateRank(lower);
  if (upper !== null) validateRank(upper);
  if (lower !== null && upper !== null && lower >= upper) {
    throw new Error("The lower rank must be strictly less than the upper rank.");
  }
  let prefix = "";
  let index = 0;
  while (true) {
    const lo = index < (lower?.length ?? 0) ? digits.indexOf(lower[index]) : 0;
    const hi = upper === null ? digits.length - 1 : digits.indexOf(upper[index]);
    if (hi - lo > 1) return prefix + digits[Math.floor((lo + hi) / 2)];
    prefix += digits[lo];
    if (lo !== hi) upper = null;
    index++;
  }
}

export function nextRank(previous) {
  return rankBetween(previous, null);
}
