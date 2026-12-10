// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2024 Joop Ringelberg (joopringelberg@gmail.com)
// SPDX-License-Identifier: GPL-3.0-or-later
// END LICENSE

import * as fs from 'fs';
import * as path from 'path';

export const TCP_RESOURCE_VERSIONS_TABLE = 'perspectives_tcp_resource_versions';
export const TCP_PROCESSED_MESSAGES_TABLE = 'perspectives_tcp_processed_messages';

// ---------------------------------------------------------------------------
// Column configuration
// ---------------------------------------------------------------------------

export type ColumnType = 'text' | 'integer' | 'boolean' | 'datetime' | 'real';

export interface ForeignKeyReference {
  /** Name of the referenced table */
  table: string;
  /** Name of the referenced column (usually "id") */
  column: string;
}

export interface ColumnConfig {
  /** SQL column name */
  name: string;
  /** SQL data type */
  type: ColumnType;
  /** Allow NULL values (default: true) */
  nullable?: boolean;
  /** Mark this column as the primary key */
  primaryKey?: boolean;
  /**
   * Perspectives property type URI.
   * When set, values arriving in RolePropertyDeltas with a matching `property`
   * field are stored in this column.
   */
  propertyType?: string;
  /** Foreign key reference (generates a FK constraint in the schema) */
  references?: ForeignKeyReference;
  /**
   * Filler-chain JOIN path.
   *
   * When present, the property is NOT stored directly on this role's table row
   * but must be read by following the `filler_id` FK chain through N role tables.
   * Each element is the stable `EnumeratedRoleType` URI of the role table at
   * that hop; the property column resides in the LAST table in the list.
   *
   * The `SchemaGenerator` uses this to create SQL VIEWs that materialise these
   * joined columns alongside the base table's direct columns.
   *
   * Example: `FirstName` on `Aanwezigen` via 3 hops:
   *   `["...#Deelnemer", "...#Persons", "...#PerspectivesUsers"]`
   */
  fillerChain?: string[];
}

// ---------------------------------------------------------------------------
// Table configuration
// ---------------------------------------------------------------------------

export interface TableConfig {
  /** SQL table name */
  name: string;
  /**
   * Perspectives role type URI.
   * Role instance data (id, context link, filler link, properties) is stored here.
   */
  roleType?: string;
  /**
   * Perspectives context type URI.
   * Context instance data is stored here.
   * @deprecated Prefer `isUniversalContextTable` for the single context table.
   */
  contextType?: string;
  /**
   * When true, this table is the single universal context table.
   * The schema generator will add `id` (PRIMARY KEY) and `context_type` columns
   * automatically.  Role tables reference this table via their `context_id` column.
   * Set by the PDR-generated TCP configuration; the delta processor uses this flag
   * to route UniverseContextDelta events to this table regardless of context type.
   */
  isUniversalContextTable?: boolean;
  /** Column definitions */
  columns: ColumnConfig[];
}

// ---------------------------------------------------------------------------
// Database configuration (passed directly to Knex)
// ---------------------------------------------------------------------------

export interface DatabaseConfig {
  /**
   * Knex client name.
   * Install the matching driver as a (peer) dependency.
   * Examples: 'pg', 'mysql2', 'better-sqlite3', 'mssql'
   */
  client: string;
  /**
   * Knex connection object or connection string.
   * Shape depends on the chosen client; see the Knex documentation.
   */
  connection: Record<string, unknown> | string;
  /** PostgreSQL schema search path (optional) */
  searchPath?: string[];
}

// ---------------------------------------------------------------------------
// RabbitMQ configuration
// ---------------------------------------------------------------------------

export interface RabbitMQConfig {
  /**
   * AMQP connection URL.
   * Format: amqp[s]://[user:password@]host[:port][/vhost]
   * Example: amqp://guest:guest@localhost:5672/mycontexts
   */
  url: string;
  /**
   * Queue name.  Defaults to `cuid` when omitted.
   * This queue is asserted (created if absent) at startup.
   */
  queue?: string;
  /**
   * Topic exchange to bind the queue to.
   * Defaults to 'amq.topic' (the RabbitMQ default topic exchange used by the
   * Perspectives STOMP plugin).
   */
  exchange?: string;
  /**
   * Routing key used when binding the queue to the exchange.
   * Defaults to `cuid` when omitted.
   */
  routingKey?: string;
  /** Dead-letter exchange for messages rejected without requeue after processing failure. */
  deadLetterExchange?: string;
  /** Optional routing key used when publishing rejected messages to the dead-letter exchange. */
  deadLetterRoutingKey?: string;
  /** Total local processing attempts before terminal rejection. Default: 3. */
  maxProcessingAttempts?: number;
  /** Base delay between retry attempts; doubled for each attempt. Default: 1000 ms. */
  processingRetryDelayMs?: number;
  /**
   * How many unacknowledged messages the broker will send at once.
   * Defaults to 10.
   */
  prefetch?: number;
  /**
   * Reconnect delay in milliseconds after a lost connection.
   * Defaults to 5000.
   */
  reconnectDelayMs?: number;
}

// ---------------------------------------------------------------------------
// Transport configuration
// ---------------------------------------------------------------------------

export interface TransportConfig {
  /** Unschemed Onlooker/User identifier used in the wrapped content-key entry. */
  recipientId: string;
  /** Current PDR universe and causal epochs; update when the PDR cuts over. */
  universeEpoch: string;
  causalEpoch: string;
  /**
   * Paths to RSA-OAEP private JWK files. Keep older keys configured while
   * messages encrypted to the previous public key may still be in flight.
   */
  privateKeyFiles: string[];
}

// ---------------------------------------------------------------------------
// Top-level TCP configuration
// ---------------------------------------------------------------------------

export interface TCPConfig {
  /**
   * CUID used for this TCP's broker queue and routing key.
   */
  cuid: string;

  /** RabbitMQ broker settings */
  rabbitmq: RabbitMQConfig;

  /** Onlooker identity and private keys for decrypting peer transactions. */
  transport: TransportConfig;

  /** Relational database settings */
  database: DatabaseConfig;

  /**
   * Relational schema definition.
   * Describes the tables and columns that the TCP should maintain.
   * Each table is linked to a Perspectives role type or context type.
   */
  schema: {
    tables: TableConfig[];
    /**
     * Map from stable Perspectives type identifiers to human-readable names.
     * Generated by the PDR (`GenerateTCPConfiguration`) and used by TCP to
     * resolve table and column names when building SQL JOIN views for
     * filler-chain columns.
     *
     * Merge this from the PDR-generated configuration output alongside `tables`.
     */
    nameMap?: Record<string, string>;
  };

  /**
   * When true the TCP verifies ECDSA-P384 signatures on incoming deltas.
   * Verification requires the author's public key to be present in the
   * transaction's `publicKeys` map.  Defaults to false.
   */
  verifySignatures?: boolean;

  /**
   * Minimum log level.
   * Defaults to 'info'.
   */
  logLevel?: 'error' | 'warn' | 'info' | 'debug';
}

// ---------------------------------------------------------------------------
// Loader
// ---------------------------------------------------------------------------

/**
 * Load and parse a JSON configuration file.
 * Throws if the file cannot be read or the JSON is malformed.
 */
export function loadConfig(filePath: string): TCPConfig {
  const resolved = path.resolve(filePath);
  const raw = fs.readFileSync(resolved, 'utf-8');
  const config = JSON.parse(raw) as TCPConfig;
  if (Array.isArray(config.transport?.privateKeyFiles)) {
    config.transport.privateKeyFiles = config.transport.privateKeyFiles.map((file) =>
      path.resolve(path.dirname(resolved), file),
    );
  }
  return config;
}

/**
 * Validate the most critical fields of a config object.
 * Throws a descriptive Error when a required field is missing.
 */
export function validateConfig(config: TCPConfig): void {
  if (!config.cuid || config.cuid.trim() === '') {
    throw new Error('config.cuid must be a non-empty string');
  }
  if (!config.rabbitmq?.url) {
    throw new Error('config.rabbitmq.url is required');
  }
  if (
    config.rabbitmq.deadLetterRoutingKey &&
    !config.rabbitmq.deadLetterExchange
  ) {
    throw new Error(
      'config.rabbitmq.deadLetterRoutingKey requires deadLetterExchange',
    );
  }
  if (
    config.rabbitmq.maxProcessingAttempts !== undefined &&
    (!Number.isInteger(config.rabbitmq.maxProcessingAttempts) ||
      config.rabbitmq.maxProcessingAttempts < 1 ||
      config.rabbitmq.maxProcessingAttempts > 10)
  ) {
    throw new Error('config.rabbitmq.maxProcessingAttempts must be an integer from 1 to 10');
  }
  if (
    config.rabbitmq.processingRetryDelayMs !== undefined &&
    (!Number.isInteger(config.rabbitmq.processingRetryDelayMs) ||
      config.rabbitmq.processingRetryDelayMs < 0 ||
      config.rabbitmq.processingRetryDelayMs > 30000)
  ) {
    throw new Error('config.rabbitmq.processingRetryDelayMs must be an integer from 0 to 30000');
  }
  if (
    typeof config.transport?.recipientId !== 'string' ||
    config.transport.recipientId.trim() === ''
  ) {
    throw new Error('config.transport.recipientId must be a non-empty unschemed identifier');
  }
  if (config.transport.recipientId.includes('#')) {
    throw new Error('config.transport.recipientId must not include a storage scheme');
  }
  if (
    typeof config.transport.universeEpoch !== 'string' ||
    config.transport.universeEpoch.trim() === '' ||
    typeof config.transport.causalEpoch !== 'string' ||
    config.transport.causalEpoch.trim() === ''
  ) {
    throw new Error('config.transport.universeEpoch and causalEpoch are required');
  }
  if (
    !Array.isArray(config.transport.privateKeyFiles) ||
    config.transport.privateKeyFiles.length === 0 ||
    config.transport.privateKeyFiles.some((file) => typeof file !== 'string' || file.trim() === '')
  ) {
    throw new Error('config.transport.privateKeyFiles must contain at least one path');
  }
  if (!config.database?.client) {
    throw new Error('config.database.client is required');
  }
  if (!config.database?.connection) {
    throw new Error('config.database.connection is required');
  }
  if (!Array.isArray(config.schema?.tables)) {
    throw new Error('config.schema.tables must be an array');
  }
  if (
    config.schema.tables.some(
      (table) =>
        typeof table.name === 'string' &&
        [TCP_RESOURCE_VERSIONS_TABLE, TCP_PROCESSED_MESSAGES_TABLE].includes(
          table.name.toLowerCase(),
        ),
    )
  ) {
    throw new Error('schema.tables cannot use a reserved table name for TCP state');
  }
}
