// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.
//
// Full text of this license can be found in the LICENSE directory in the projects root.

// END LICENSE

import * as Stomp from "@stomp/stompjs";

const outgoingSends = new WeakMap();

function clearOutgoingSends(stompClient)
{
  const sends = outgoingSends.get(stompClient);
  if (sends)
  {
    for (const entry of sends.values())
    {
      if (entry.timer !== null) globalThis.clearTimeout(entry.timer);
    }
    sends.clear();
    outgoingSends.delete(stompClient);
  }
}


export function createStompClientImpl ( url )
{
  var client = new Stomp.Client(
    { brokerURL: url
    // After sleep or a change of network, a connection can be dead without being closed. The heartbeats
    // reveal that. Then do not wait for a peer that will never answer a request to close, nor for a
    // connection attempt that gets no answer.
    , discardWebsocketOnCommFailure: true
    , connectionTimeout: 15000
    });

  // Disable heartbeating: we don't need it because we acknowledge explicitly.
  // Commented this out because RabbitMQ seems to hang up pretty quick.
  // client.heartbeat = {incoming: 0, outgoing: 0};

  return client;
}

export function deactivateImpl (stompClient)
{
  clearOutgoingSends(stompClient);
  try
  {
    stompClient.deactivate();
  }
  catch (_)
  {
    // Best effort shutdown; tests should not fail on already-closed clients.
  }
}

// This function will be called to create a Producer of Messages.
// emitStep will be bound to the constructor Emit, finishStep will be the constructor Finish.
// login and passcode must be the RabbitMQ credentials.
// vhost must identify a virtual host on the url that the stompClient was created with.
// topic is the binding key associated with the queue we subscribe to.
// queueId is the secret identification of that queue.
// If the queue does not exist, it will be created as a durable queue that will not be deleted
// on server shutdown.
export function connectAndSubscribeImpl (stompClient, params, emitStep, finishStep, emit)
{
  let pendingIncomingMessageCount = 0;
  let incomingMessageSequence = 0;
  stompClient.traceTiming = params.traceTiming ?? function() {};
  stompClient.getPendingIncomingMessageCount = function()
  {
    return pendingIncomingMessageCount;
  };

  function emitInternalMessage(body)
  {
    emit(emitStep(
      { body
      , messageId: body
      , ack: function() {}
      , markHandled: function() { return pendingIncomingMessageCount; }
      , pendingCount: pendingIncomingMessageCount
      }
    ))();
  }

  stompClient.connectHeaders =
    { login: params.login
    , passcode: params.passcode
    , host: params.vhost
  };
  stompClient.debug = function ()
    {
    // console.log(str);
  };

  stompClient.emitToPurescript = function(message)
    {
      // Emit the change to Purescript. `emit` is in Effect:
      // emit :: forall m a r. Emitter m a r -> a -> m Unit
      // so we have to apply the result we get from emit to sort the effect.
      emit( emitStep( message ) )();
    };

  stompClient.forwardIncomingMessage = function(message)
    {
      const messageId = message.headers?.receipt ?? "incoming-" + (++incomingMessageSequence);
      stompClient.traceTiming("transport.receive", messageId);
      pendingIncomingMessageCount += 1;
      stompClient.emitToPurescript(
        { body: message.body
        , messageId
        , ack: function()
          {
            try
            {
              message.ack();
            }
            catch (error)
            {
              // The connection is gone: the broker requeues the unacknowledged message
              // and redelivers it after reconnection. Its handling is idempotent.
              console.warn("Could not acknowledge AMQP message " + messageId + ": " + error);
            }
          }
        , markHandled: function()
          {
            pendingIncomingMessageCount = Math.max(0, pendingIncomingMessageCount - 1);
            return pendingIncomingMessageCount;
          }
        , pendingCount: pendingIncomingMessageCount
        });
    };

  stompClient.onConnect =
    function()
    {
      stompClient.traceTiming("transport.connected", "");
      // A restored copy also empties the queues that were used before it.
      // result = {id, unsubscribe}
      [params.queueId, ...(params.previousQueues ?? [])].forEach(queueId => stompClient.subscribe(
        // publish to amq.topic
        "/topic/" + params.topic,
        // publish to the default exchange.
        // "/queue/" + params.queueId,
        stompClient.forwardIncomingMessage,
        { durable: true
        , "auto-delete": false
        // This will be the id that we identify the STOMP-subscription with.
        , id: queueId
        // Acknowledge each message individually: "client" acknowledgement is cumulative,
        // so a later acknowledgement would also acknowledge an earlier message that we
        // deliberately left unacknowledged because it could not be stored (I-10).
        , ack: "client-individual"
        , "x-queue-name": queueId
        }));
        // Defer the connection signal so the STOMP client can finish its own
        // activation work before we try to flush queued outgoing messages.
        setTimeout(function()
        {
          emitInternalMessage("connection");
        }, 0);
      };
    stompClient.onStompError = function (frame) {
        // Will be invoked in case of error encountered at Broker
        // Bad login/passcode typically will cause an error
        // Complaint brokers will set `message` header with a brief message. Body may contain details.
        // Compliant brokers will terminate the connection after any error
        console.log('Broker reported error: ' + frame.headers['message']);
        console.log('Additional details: ' + frame.body);
      };
    stompClient.onDisconnect = function ()
      {
        clearOutgoingSends(stompClient);
        emitInternalMessage("noConnection");
      };
    stompClient.onWebSocketClose = function ()
      {
        clearOutgoingSends(stompClient);
        emitInternalMessage("noConnection");
      };
    stompClient.onWebSocketError = function ()
      {
        // After a failed connection attempt, the WebSocket of Node reports an error but does not close.
        // Without this, there would be no next attempt.
        stompClient.forceDisconnect();
      };
    stompClient.onUnhandledMessage = function(message)
    {
      console.log( "UNHANDLED: " + message );
    };
    stompClient.activate();
  };

// Unsubscribe from a queue.
export function unsubscribeImpl( stompClient, queueId )
{
  stompClient.unsubscribe( queueId );
}

// Send a message. We do not support additional headers.
export function sendImpl( stompClient, destination, receiptId, messageString )
{
  let sends = outgoingSends.get(stompClient);
  if (!sends)
  {
    sends = new Map();
    outgoingSends.set(stompClient, sends);
  }
  if (sends.has(receiptId)) return;

  // Keep the reservation after receipt too: an older outbox snapshot may still
  // try to send this ID. Disconnect clears it so unacknowledged mail can replay.
  const entry = { timer: null };
  sends.set(receiptId, entry);

  function scheduleRetry(attempt)
  {
    entry.timer = globalThis.setTimeout(function()
    {
      entry.timer = null;
      attemptSend(attempt + 1);
    }, 25);
  }

  var attemptSend = function(attempt)
  {
    if (sends.get(receiptId) !== entry) return;

    if (!stompClient.connected)
    {
      if (attempt < 200)
      {
        scheduleRetry(attempt);
      }
      else
      {
        sends.delete(receiptId);
        console.error("Could not send AMQP message " + receiptId +
          ": broker connection unavailable; message remains in outgoing post");
      }
      return;
    }

    try
    {
      stompClient.watchForReceipt( receiptId,
        function()
        {
          if (sends.get(receiptId) !== entry) return;
          stompClient.traceTiming?.("transport.receipt", receiptId);
          const pendingIncomingMessageCount =
            typeof stompClient.getPendingIncomingMessageCount === "function"
              ? stompClient.getPendingIncomingMessageCount()
              : 0;
          stompClient.emitToPurescript(
            { body: "receipt:" + receiptId
            , messageId: receiptId
            , ack: function() {}
            , markHandled: function() { return pendingIncomingMessageCount; }
            , pendingCount: pendingIncomingMessageCount
            } );
        })
      stompClient.traceTiming?.("transport.publish", receiptId);
      stompClient.publish(
        { destination: destination
        , body: messageString
        , headers: {receipt: receiptId}
        // , skipContentLengthHeader: true
        });
      stompClient.traceTiming?.("transport.published", receiptId);
    }
    catch (error)
    {
      if (error instanceof TypeError && error.message === "There is no underlying STOMP connection" && attempt < 200)
      {
        scheduleRetry(attempt);
        return;
      }
      sends.delete(receiptId);
      throw error;
    }
  };

  attemptSend(0);
}
