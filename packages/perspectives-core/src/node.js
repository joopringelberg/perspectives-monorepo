// SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

export * from '../output/Main/index.js';
export { configureNodeKeyValueStore } from './core/idb-keyval.node.js';
export { configureNodeLocalDatabaseFactory } from './core/persistence/persistenceAPI.node.js';
export { configureGroupedStorage, configureReadOnly } from '../output/Perspectives.Persistence.Durability/foreign.js';
