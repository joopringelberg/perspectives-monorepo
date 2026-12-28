// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

const closes = new WeakMap();

export function closeDatabaseImpl(database) {
  return (onError, onSuccess) => {
    let closing = closes.get(database);
    if (!closing) {
      closing = Promise.resolve().then(() => database.close());
      closes.set(database, closing);
      closing.catch(() => closes.delete(database));
    }
    closing.then(
      () => onSuccess(),
      error => onError(error instanceof Error ? error : new Error(String(error))),
    );
    return (_cancelError, _cancelerError, cancelerSuccess) => cancelerSuccess();
  };
}
