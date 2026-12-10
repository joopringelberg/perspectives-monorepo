const assert = require('node:assert/strict');
const { test } = require('node:test');
const {
  TCP_RESOURCE_VERSIONS_TABLE,
  TCP_PROCESSED_MESSAGES_TABLE,
  validateConfig,
} = require('../dist/config.js');

function validConfig() {
  return {
    cuid: 'tcp-id',
    rabbitmq: { url: 'amqp://localhost' },
    transport: {
      recipientId: 'onlooker-id',
      universeEpoch: 'perspectives-universe-2',
      causalEpoch: 'perspectives-causal-1',
      privateKeyFiles: ['./transport-key.jwk'],
    },
    database: { client: 'better-sqlite3', connection: { filename: ':memory:' } },
    schema: { tables: [] },
  };
}

test('requires a dead-letter exchange when a dead-letter routing key is set', () => {
  const config = validConfig();
  config.rabbitmq.deadLetterRoutingKey = 'rejected';

  assert.throws(() => validateConfig(config), /requires deadLetterExchange/);
});

test('reserves the internal resource-version table name', () => {
  const config = validConfig();
  config.schema.tables.push({
    name: TCP_RESOURCE_VERSIONS_TABLE.toUpperCase(),
    columns: [],
  });

  assert.throws(() => validateConfig(config), /reserved table/);
});

test('reserves the internal processed-message table name', () => {
  const config = validConfig();
  config.schema.tables.push({
    name: TCP_PROCESSED_MESSAGES_TABLE.toUpperCase(),
    columns: [],
  });

  assert.throws(() => validateConfig(config), /reserved table name/);
});

test('validates bounded processing retry settings', () => {
  const config = validConfig();
  config.rabbitmq.maxProcessingAttempts = 11;
  assert.throws(() => validateConfig(config), /maxProcessingAttempts/);

  config.rabbitmq.maxProcessingAttempts = 3;
  config.rabbitmq.processingRetryDelayMs = -1;
  assert.throws(() => validateConfig(config), /processingRetryDelayMs/);
});
