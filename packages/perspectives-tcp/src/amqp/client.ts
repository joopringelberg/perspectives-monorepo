// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2024 Joop Ringelberg (joopringelberg@gmail.com)
// SPDX-License-Identifier: GPL-3.0-or-later
// END LICENSE

import amqp, { ChannelModel, Channel, ConsumeMessage } from 'amqplib';
import { RabbitMQConfig } from '../config';
import { PermanentMessageError } from '../errors';
import { logger } from '../logger';

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

export type MessageHandler = (content: string) => Promise<void>;

export function queueOptionsFor(config: RabbitMQConfig) {
  const { deadLetterExchange, deadLetterRoutingKey } = config;
  return deadLetterExchange
    ? {
        durable: true,
        arguments: {
          'x-dead-letter-exchange': deadLetterExchange,
          ...(deadLetterRoutingKey
            ? { 'x-dead-letter-routing-key': deadLetterRoutingKey }
            : {}),
        },
      }
    : { durable: true };
}

// ---------------------------------------------------------------------------
// AMQPClient
// ---------------------------------------------------------------------------

/**
 * Wraps an amqplib connection and provides:
 *   - Auto-reconnect with exponential back-off
 *   - Queue assertion and exchange binding on startup
 *   - Per-message acknowledgement / rejection
 */
export class AMQPClient {
  private config: RabbitMQConfig;
  private cuid: string;
  private handler: MessageHandler;
  private connection: ChannelModel | null = null;
  private channel: Channel | null = null;
  private stopped = false;
  private messageHandling: Promise<void> = Promise.resolve();

  constructor(cuid: string, config: RabbitMQConfig, handler: MessageHandler) {
    this.cuid = cuid;
    this.config = config;
    this.handler = handler;
  }

  // -------------------------------------------------------------------------
  // Public interface
  // -------------------------------------------------------------------------

  /** Connect to RabbitMQ and start consuming messages. */
  async start(): Promise<void> {
    await this.connect();
  }

  /** Gracefully stop consuming and close the connection. */
  async stop(): Promise<void> {
    this.stopped = true;
    try {
      if (this.channel) {
        await this.channel.close();
        this.channel = null;
      }
      if (this.connection) {
        await this.connection.close();
        this.connection = null;
      }
      logger.info('AMQP connection closed');
    } catch (err) {
      logger.warn('Error while closing AMQP connection:', err);
    }
  }

  // -------------------------------------------------------------------------
  // Internal – connection lifecycle
  // -------------------------------------------------------------------------

  private async connect(): Promise<void> {
    const {
      url,
      exchange = 'amq.topic',
      prefetch = 10,
      reconnectDelayMs = 5000,
    } = this.config;
    const queueName = this.config.queue ?? this.cuid;
    const routingKey = this.config.routingKey ?? this.cuid;

    while (!this.stopped) {
      try {
        logger.info(`Connecting to RabbitMQ at ${redactUrl(url)} …`);
        const conn = await amqp.connect(url);
        this.connection = conn;
        logger.info('RabbitMQ connection established');

        conn.on('error', (err) => {
          logger.error('RabbitMQ connection error:', err);
        });

        conn.on('close', () => {
          if (!this.stopped) {
            logger.warn('RabbitMQ connection closed unexpectedly – reconnecting …');
            this.channel = null;
            this.connection = null;
            void this.scheduleReconnect(reconnectDelayMs);
          }
        });

        const ch = await conn.createChannel();
        this.channel = ch;
        await ch.prefetch(prefetch);

        // Assert a durable queue named after the TCP's CUID. Existing queues
        // must already have matching dead-letter arguments when configured.
        await ch.assertQueue(queueName, queueOptionsFor(this.config));

        // Bind to the topic exchange (the RabbitMQ STOMP plugin routes Perspectives
        // transactions to `amq.topic` with the recipient's CUID as routing key)
        // NOTE commented this out because the default exchange is sufficient for direct routing to queues named after the CUID, and it avoids the need for exchange declaration and binding permissions in RabbitMQ.
        // await ch.assertExchange(exchange, 'topic', { durable: true });
        await ch.bindQueue(queueName, exchange, routingKey);

        logger.info(
          `Listening on queue "${queueName}" (exchange "${exchange}", key "${routingKey}")`,
        );

        await ch.consume(queueName, (msg) => {
          if (msg) void this.handleMessage(msg, ch);
        });

        // Successful connect – break the retry loop
        return;
      } catch (err) {
        logger.error('Failed to connect to RabbitMQ:', err);
        if (this.stopped) return;
        logger.info(`Retrying in ${reconnectDelayMs} ms …`);
        await sleep(reconnectDelayMs);
      }
    }
  }

  private async scheduleReconnect(delayMs: number): Promise<void> {
    await sleep(delayMs);
    if (!this.stopped) {
      await this.connect();
    }
  }

  // -------------------------------------------------------------------------
  // Internal – message handling
  // -------------------------------------------------------------------------

  private handleMessage(msg: ConsumeMessage, channel: Channel): Promise<void> {
    const handling = this.messageHandling.then(() =>
      this.processMessage(msg, channel),
    );
    this.messageHandling = handling.catch((err) => {
      logger.error('Unexpected error while handling AMQP delivery:', err);
    });
    return handling;
  }

  private async processMessage(
    msg: ConsumeMessage,
    channel: Channel,
  ): Promise<void> {
    const content = msg.content.toString('utf-8');
    const maxAttempts = this.config.maxProcessingAttempts ?? 3;
    const baseDelayMs = this.config.processingRetryDelayMs ?? 1000;

    for (let attempt = 1; attempt <= maxAttempts; attempt++) {
      try {
        await this.handler(content);
      } catch (err) {
        if (err instanceof PermanentMessageError) {
          logger.error('Permanently rejecting invalid message:', err);
          rejectWithoutRequeue(channel, msg);
          return;
        }
        if (attempt === maxAttempts) {
          logger.error(
            `Processing failed after ${attempt} attempt(s); rejecting without requeue:`,
            err,
          );
          rejectWithoutRequeue(channel, msg);
          return;
        }
        const delayMs = Math.min(baseDelayMs * 2 ** (attempt - 1), 30000);
        logger.warn(
          `Transient processing failure (attempt ${attempt}/${maxAttempts}); retrying in ${delayMs} ms:`,
          err,
        );
        await sleep(delayMs);
        continue;
      }

      try {
        channel.ack(msg);
        logger.debug(`Message acknowledged (deliveryTag=${msg.fields.deliveryTag})`);
      } catch (err) {
        logger.warn(
          `Acknowledgement outcome is unknown (deliveryTag=${msg.fields.deliveryTag}); broker redelivery is safe:`,
          err,
        );
      }
      return;
    }
  }
}

function rejectWithoutRequeue(channel: Channel, msg: ConsumeMessage): void {
  try {
    channel.nack(msg, false, false);
  } catch (err) {
    logger.warn(
      `Could not reject deliveryTag=${msg.fields.deliveryTag}; connection loss will leave it eligible for broker redelivery:`,
      err,
    );
  }
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

function sleep(ms: number): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, ms));
}

/**
 * Remove credentials from an AMQP URL for safe logging.
 * amqp://user:password@host → amqp://***@host
 */
function redactUrl(url: string): string {
  return url.replace(/\/\/[^@]+@/, '//***@');
}
