// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com)
// SPDX-License-Identifier: GPL-3.0-or-later
// END LICENSE

import { createHash } from 'crypto';

export function messageIdFor(rawMessage: string): string {
  return createHash('sha256').update(rawMessage, 'utf8').digest('hex');
}
