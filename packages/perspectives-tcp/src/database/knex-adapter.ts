// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2024 Joop Ringelberg (joopringelberg@gmail.com)
// SPDX-License-Identifier: GPL-3.0-or-later
// END LICENSE

import { createHash } from 'crypto';
import knex, { Knex } from 'knex';
import {
  DatabaseConfig,
  TableConfig,
  ColumnConfig,
  TCP_PROCESSED_MESSAGES_TABLE,
  TCP_RESOURCE_VERSIONS_TABLE,
} from '../config';
import { DatabaseAdapter, primaryKeyColumn } from './adapter';
import { logger } from '../logger';

/**
 * Knex-based implementation of `DatabaseAdapter`.
 *
 * Supports any database that Knex supports out of the box:
 *   - PostgreSQL  (`pg`)
 *   - MySQL / MariaDB  (`mysql2`)
 *   - SQLite  (`better-sqlite3`)
 *   - Microsoft SQL Server  (`mssql` / `tedious`)
 *
 * Install the appropriate driver as a dependency in your project; only the
 * driver for the `client` you choose needs to be present.
 */
export class KnexAdapter implements DatabaseAdapter {
  private db: Knex;
  private config: DatabaseConfig;

  constructor(config: DatabaseConfig, transaction?: Knex.Transaction) {
    this.config = config;
    this.db =
      transaction ??
      knex({
        client: config.client,
        connection: config.connection,
        searchPath: config.searchPath,
        useNullAsDefault: true, // required for SQLite
      } as Knex.Config);
  }

  async transaction<T>(
    work: (transaction: DatabaseAdapter) => Promise<T>,
  ): Promise<T> {
    return this.db.transaction(async (trx) =>
      work(new KnexAdapter(this.config, trx)),
    );
  }

  async getResourceVersion(resourceKey: string): Promise<number | null> {
    const hash = hashResourceKey(resourceKey);
    const row = await this.db(TCP_RESOURCE_VERSIONS_TABLE)
      .where({ resource_key_hash: hash })
      .first();
    if (!row) return null;
    if (row.resource_key !== resourceKey) {
      throw new Error('Resource-key hash collision in TCP projection state');
    }
    const version = Number(row.resource_version);
    if (!Number.isSafeInteger(version) || version < 0) {
      throw new Error('Invalid resource version in TCP projection state');
    }
    return version;
  }

  async setResourceVersion(resourceKey: string, version: number): Promise<void> {
    if (!Number.isSafeInteger(version) || version < 0) {
      throw new Error('Cannot persist an invalid TCP resource version');
    }
    const hash = hashResourceKey(resourceKey);
    const existing = await this.db(TCP_RESOURCE_VERSIONS_TABLE)
      .where({ resource_key_hash: hash })
      .first();
    if (existing) {
      if (existing.resource_key !== resourceKey) {
        throw new Error('Resource-key hash collision in TCP projection state');
      }
      if (Number(existing.resource_version) < version) {
        await this.db(TCP_RESOURCE_VERSIONS_TABLE)
          .where({ resource_key_hash: hash })
          .update({ resource_version: version });
      }
      return;
    }
    await this.db(TCP_RESOURCE_VERSIONS_TABLE).insert({
      resource_key_hash: hash,
      resource_key: resourceKey,
      resource_version: version,
    });
  }

  async getPropertyValues(resourceKey: string): Promise<string[] | null> {
    const hash = hashResourceKey(resourceKey);
    const row = await this.db(TCP_RESOURCE_VERSIONS_TABLE)
      .where({ resource_key_hash: hash })
      .first();
    if (!row) return null;
    if (row.resource_key !== resourceKey) {
      throw new Error('Resource-key hash collision in TCP projection state');
    }
    if (row.property_values === null || row.property_values === undefined) {
      return null;
    }
    let values: unknown;
    try {
      values = JSON.parse(row.property_values as string) as unknown;
    } catch {
      throw new Error('Invalid property values in TCP projection state');
    }
    if (!Array.isArray(values) || !values.every((value) => typeof value === 'string')) {
      throw new Error('Invalid property values in TCP projection state');
    }
    return values;
  }

  async setPropertyValues(resourceKey: string, values: string[]): Promise<void> {
    if (!values.every((value) => typeof value === 'string')) {
      throw new Error('Cannot persist invalid TCP property values');
    }
    const hash = hashResourceKey(resourceKey);
    const existing = await this.db(TCP_RESOURCE_VERSIONS_TABLE)
      .where({ resource_key_hash: hash })
      .first();
    if (!existing || existing.resource_key !== resourceKey) {
      throw new Error('Missing or conflicting resource version for TCP property state');
    }
    await this.db(TCP_RESOURCE_VERSIONS_TABLE)
      .where({ resource_key_hash: hash })
      .update({ property_values: JSON.stringify(values) });
  }

  async hasProcessedMessage(messageId: string): Promise<boolean> {
    validateMessageId(messageId);
    const row = await this.db(TCP_PROCESSED_MESSAGES_TABLE)
      .where({ message_id: messageId })
      .first();
    return !!row;
  }

  async markMessageProcessed(messageId: string): Promise<void> {
    validateMessageId(messageId);
    await this.db(TCP_PROCESSED_MESSAGES_TABLE).insert({
      message_id: messageId,
    });
  }

  // -------------------------------------------------------------------------
  // Schema
  // -------------------------------------------------------------------------

  async applySchema(tables: TableConfig[]): Promise<void> {
    // Pass 1: create new tables or add missing columns to existing ones
    for (const table of tables) {
      const exists = await this.db.schema.hasTable(table.name);
      if (!exists) {
        logger.info(`Creating table "${table.name}"`);
        await this.db.schema.createTable(table.name, (t) => {
          this.buildTable(t, table, false);
        });
      } else {
        // Table already exists: add any columns that are missing (additive migration).
        // This handles schema evolution where new standard columns (e.g.
        // context_type_name) are added after the table was first created.
        for (const col of table.columns) {
          const colExists = await this.db.schema.hasColumn(table.name, col.name);
          if (!colExists) {
            logger.info(`Adding missing column "${col.name}" to table "${table.name}"`);
            await this.db.schema.alterTable(table.name, (t) => {
              const colBuilder = this.addColumn(t, col);
              colBuilder.nullable(); // new columns added to existing tables must always be nullable
            });
          }
        }
      }
    }

    if (!(await this.db.schema.hasTable(TCP_RESOURCE_VERSIONS_TABLE))) {
      await this.db.schema.createTable(TCP_RESOURCE_VERSIONS_TABLE, (table) => {
        table.string('resource_key_hash', 64).primary();
        table.text('resource_key').notNullable();
        table.integer('resource_version').notNullable();
        table.text('property_values').nullable();
      });
    } else if (!(await this.db.schema.hasColumn(TCP_RESOURCE_VERSIONS_TABLE, 'property_values'))) {
      await this.db.schema.alterTable(TCP_RESOURCE_VERSIONS_TABLE, (table) => {
        table.text('property_values').nullable();
      });
    }
    if (!(await this.db.schema.hasTable(TCP_PROCESSED_MESSAGES_TABLE))) {
      await this.db.schema.createTable(TCP_PROCESSED_MESSAGES_TABLE, (table) => {
        table.string('message_id', 64).primary();
      });
    }

    // Pass 2: add foreign key constraints now that all tables exist
    for (const table of tables) {
      const fkCols = table.columns.filter((c) => c.references);
      for (const col of fkCols) {
        try {
          await this.db.schema.alterTable(table.name, (t) => {
            t.foreign(col.name)
              .references(col.references!.column)
              .inTable(col.references!.table)
              .onDelete('SET NULL');
          });
        } catch {
          // Constraint may already exist from a previous run
          logger.debug(`FK constraint on "${table.name}"."${col.name}" already exists – skipping`);
        }
      }
    }
  }

  async generateSchemaSQL(tables: TableConfig[]): Promise<string> {
    const statements: string[] = [];
    for (const table of tables) {
      const sql = this.db.schema
        .createTable(table.name, (t) => {
          this.buildTable(t, table);
        })
        .toString();
      statements.push(sql + ';');
    }
    return statements.join('\n\n');
  }

  private buildTable(builder: Knex.TableBuilder, table: TableConfig, includeForeignKeys = true): void {
    for (const col of table.columns) {
      const colBuilder = this.addColumn(builder, col);
      if (col.nullable === false) {
        colBuilder.notNullable();
      } else {
        colBuilder.nullable();
      }
      if (col.primaryKey) {
        colBuilder.primary();
      }
    }

    // Add foreign key constraints separately (after all columns are defined)
    if (includeForeignKeys) {
      for (const col of table.columns) {
        if (col.references) {
          builder
            .foreign(col.name)
            .references(col.references.column)
            .inTable(col.references.table)
            .onDelete('SET NULL');
        }
      }
    }
  }

  private addColumn(
    builder: Knex.TableBuilder,
    col: ColumnConfig,
  ): Knex.ColumnBuilder {
    switch (col.type) {
      case 'integer':
        return builder.integer(col.name);
      case 'boolean':
        return builder.boolean(col.name);
      case 'datetime':
        return builder.datetime(col.name);
      case 'real':
        return builder.float(col.name);
      case 'text':
      default:
        return builder.text(col.name);
    }
  }

  // -------------------------------------------------------------------------
  // DML operations
  // -------------------------------------------------------------------------

  async insertRow(table: string, data: Record<string, unknown>): Promise<void> {
    try {
      await this.db(table).insert(data);
    } catch (err: unknown) {
      // Silently ignore unique-constraint violations (duplicate inserts are idempotent)
      if (isUniqueConstraintError(err)) {
        logger.debug(`Duplicate insert ignored for table "${table}"`);
        return;
      }
      throw err;
    }
  }

  async updateRow(
    table: string,
    id: string,
    data: Record<string, unknown>,
  ): Promise<void> {
    await this.db(table).where({ id }).update(data);
  }

  async deleteRow(table: string, id: string): Promise<void> {
    await this.db(table).where({ id }).delete();
  }

  async deleteRowsByContextId(table: string, contextId: string): Promise<void> {
    await this.db(table).where({ context_id: contextId }).delete();
  }

  async updateRowByFillerId(
    table: string,
    fillerId: string,
    data: Record<string, unknown>,
  ): Promise<void> {
    await this.db(table).where({ filler_id: fillerId }).update(data);
  }

  async upsertRow(
    table: string,
    id: string,
    data: Record<string, unknown>,
  ): Promise<void> {
    const exists = await this.db(table).where({ id }).first();
    if (exists) {
      const updateData: Record<string, unknown> = { ...data };
      delete updateData['id'];
      await this.db(table).where({ id }).update(updateData);
    } else {
      await this.insertRow(table, data);
    }
  }

  async close(): Promise<void> {
    await this.db.destroy();
  }

  async applyViews(viewDefs: Array<{ name: string; sql: string }>): Promise<void> {
    for (const view of viewDefs) {
      logger.info(`Creating view "${view.name}"`);
      try {
        await this.db.raw(view.sql);
      } catch (err) {
        // Log a warning but continue: views are for reporting convenience;
        // failure does not affect the core delta-processing pipeline.
        logger.warn(`Could not create view "${view.name}": ${String(err)}`);
      }
    }
  }
}

// ---------------------------------------------------------------------------
// Helper – detect unique-constraint errors across database backends
// ---------------------------------------------------------------------------

function hashResourceKey(resourceKey: string): string {
  return createHash('sha256').update(resourceKey, 'utf8').digest('hex');
}

function validateMessageId(messageId: string): void {
  if (!/^[a-f0-9]{64}$/.test(messageId)) {
    throw new Error('Invalid TCP processed-message identifier');
  }
}

function isUniqueConstraintError(err: unknown): boolean {
  if (!(err instanceof Error)) return false;
  const message = err.message.toLowerCase();
  return (
    message.includes('unique') ||
    message.includes('duplicate') ||
    // SQLite
    message.includes('unique constraint failed') ||
    // PostgreSQL (error code 23505)
    (err as NodeJS.ErrnoException).code === '23505' ||
    // MySQL (error code 1062)
    (err as NodeJS.ErrnoException).code === 'ER_DUP_ENTRY'
  );
}

export { primaryKeyColumn };
