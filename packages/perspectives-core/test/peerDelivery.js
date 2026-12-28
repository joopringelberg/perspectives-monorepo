// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

export const failDatabaseCloseOnce = database => () => {
  const close = database.close;
  database.close = function () {
    this.close = close;
    return Promise.reject(new Error("synthetic close failure"));
  };
};
