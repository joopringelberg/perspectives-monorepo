const assert = require('node:assert/strict');
const { test } = require('node:test');
const {
  AMQPClient,
  queueOptionsFor,
} = require('../dist/amqp/client.js');
const { PermanentMessageError } = require('../dist/errors.js');

function message() {
  return {
    content: Buffer.from('encrypted-message'),
    fields: { deliveryTag: 17 },
  };
}

function channel() {
  const calls = [];
  return {
    calls,
    ack(msg) {
      calls.push({ type: 'ack', deliveryTag: msg.fields.deliveryTag });
    },
    nack(msg, allUpTo, requeue) {
      calls.push({
        type: 'nack',
        deliveryTag: msg.fields.deliveryTag,
        allUpTo,
        requeue,
      });
    },
  };
}

function client(handler, overrides = {}) {
  return new AMQPClient(
    'tcp',
    {
      url: 'amqp://localhost',
      maxProcessingAttempts: 3,
      processingRetryDelayMs: 0,
      ...overrides,
    },
    handler,
  );
}

test('retries transient errors within a bounded attempt count then acknowledges', async () => {
  let attempts = 0;
  const consumer = client(async () => {
    attempts += 1;
    if (attempts < 3) throw new Error('temporary database outage');
  });
  const deliveryChannel = channel();

  await consumer.handleMessage(message(), deliveryChannel);

  assert.equal(attempts, 3);
  assert.deepEqual(deliveryChannel.calls, [
    { type: 'ack', deliveryTag: 17 },
  ]);
});

test('permanently invalid messages are rejected immediately without requeue', async () => {
  let attempts = 0;
  const consumer = client(async () => {
    attempts += 1;
    throw new PermanentMessageError('unsupported message');
  });
  const deliveryChannel = channel();

  await consumer.handleMessage(message(), deliveryChannel);

  assert.equal(attempts, 1);
  assert.deepEqual(deliveryChannel.calls, [
    {
      type: 'nack',
      deliveryTag: 17,
      allUpTo: false,
      requeue: false,
    },
  ]);
});

test('retry exhaustion rejects without requeue for dead-letter routing', async () => {
  let attempts = 0;
  const consumer = client(
    async () => {
      attempts += 1;
      throw new Error('database unavailable');
    },
    { maxProcessingAttempts: 2 },
  );
  const deliveryChannel = channel();

  await consumer.handleMessage(message(), deliveryChannel);

  assert.equal(attempts, 2);
  assert.deepEqual(deliveryChannel.calls, [
    {
      type: 'nack',
      deliveryTag: 17,
      allUpTo: false,
      requeue: false,
    },
  ]);
});

test('later deliveries wait until the earlier delivery finishes retrying', async () => {
  const attempts = [];
  const consumer = client(async (body) => {
    attempts.push(body);
    if (
      body === 'first' &&
      attempts.filter((item) => item === 'first').length === 1
    ) {
      throw new Error('temporary database outage');
    }
  });
  const first = message();
  first.content = Buffer.from('first');
  const second = message();
  second.fields.deliveryTag = 18;
  second.content = Buffer.from('second');
  const deliveryChannel = channel();

  await Promise.all([
    consumer.handleMessage(first, deliveryChannel),
    consumer.handleMessage(second, deliveryChannel),
  ]);

  assert.deepEqual(attempts, ['first', 'first', 'second']);
  assert.deepEqual(deliveryChannel.calls, [
    { type: 'ack', deliveryTag: 17 },
    { type: 'ack', deliveryTag: 18 },
  ]);
});

test('redelivery after an acknowledgement error does not repeat committed effects', async () => {
  const committedBodies = new Set();
  let effects = 0;
  const consumer = client(async (body) => {
    if (committedBodies.has(body)) return;
    effects += 1;
    committedBodies.add(body);
  });
  const firstChannel = channel();
  firstChannel.ack = () => {
    throw new Error('connection lost during ack');
  };

  await consumer.handleMessage(message(), firstChannel);
  const redeliveryChannel = channel();
  await consumer.handleMessage(message(), redeliveryChannel);

  assert.equal(effects, 1);
  assert.deepEqual(redeliveryChannel.calls, [
    { type: 'ack', deliveryTag: 17 },
  ]);
});

test('dead-letter configuration asserts a durable queue with exchange and routing key', () => {
  assert.deepEqual(
    queueOptionsFor({
      url: 'amqp://localhost',
      deadLetterExchange: 'tcp.dead',
      deadLetterRoutingKey: 'quarantine',
    }),
    {
      durable: true,
      arguments: {
        'x-dead-letter-exchange': 'tcp.dead',
        'x-dead-letter-routing-key': 'quarantine',
      },
    },
  );
});
