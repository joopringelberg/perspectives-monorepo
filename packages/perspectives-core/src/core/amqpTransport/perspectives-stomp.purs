-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- This program is free software: you can redistribute it and/or modify
-- it under the terms of the GNU General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU General Public License for more details.
--
-- You should have received a copy of the GNU General Public License
-- along with this program.  If not, see <https:--www.gnu.org/licenses/>.
--
-- Full text of this license can be found in the LICENSE directory in the projects root.

-- END LICENSE

-- | This module wraps part of Stompjs.
-- | See:
-- |  * https://github.com/stomp-js/stompjs
-- |  * https://stomp-js.github.io/guide/stompjs/using-stompjs-v5.html
-- |  * https://stomp-js.github.io/api-docs/latest/classes/Client.html

module Perspectives.AMQP.Stomp
  ( messageProducer
  , StompClient
  , createStompClient
  , deactivate
  , Message
  , AcknowledgeFunction
  , AcknowledgementHeaders
  , MarkHandledFunction
  , acknowledge
  , markHandled
  , unsubscribe
  , send
  , sendToTopic
  , sendToQueue
  , StructuredMessage
  , ConnectAndSubscriptionParameters
  , QueueId
  ) where

import Prelude

import Control.Coroutine (Producer, Transform(..), Transformer, ($~))
import Control.Coroutine.Aff (Emitter, Step(..), produce')
import Control.Monad.Except (runExcept)
import Control.Monad.Free.Trans (liftFreeT)
import Control.Monad.Rec.Class (forever)
import Control.Monad.Trans.Class (lift)
import Data.Either (Either(..), isRight)
import Data.List.NonEmpty (cons, singleton)
import Data.Maybe (Maybe, fromJust, isJust)
import Data.Tuple (Tuple(..))
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn4, EffectFn5, runEffectFn1, runEffectFn2, runEffectFn4, runEffectFn5)
import Foreign (ForeignError(..), MultipleErrors)
import Partial.Unsafe (unsafePartial)
import Perspectives.Identifiers (getFirstMatch)
import Perspectives.Persistence.Types (MonadPouchdb)
import Perspectives.Performance (traceTimingImpl)
import Perspectives.UnschemedIdentifiers (UnschemedResourceIdentifier(..))
import Simple.JSON (class ReadForeign, readJSON')

-----------------------------------------------------------
-- STOMPURL
-----------------------------------------------------------
-- The Stomp server we want to subscribe to.
type StompUrl = String

-----------------------------------------------------------
-- STOMPCLIENT
-----------------------------------------------------------
-- | Represents the type of instances of the (foreign) Javascript Stomp Client object.
-- | Use a Stomp Client to create a Producer of Messages.
foreign import data StompClient :: Type

foreign import createStompClientImpl :: EffectFn1 StompUrl StompClient

createStompClient :: StompUrl -> Effect StompClient
createStompClient stompUrl = runEffectFn1 createStompClientImpl stompUrl

foreign import deactivateImpl :: EffectFn1 StompClient Unit

deactivate :: StompClient -> Effect Unit
deactivate client = runEffectFn1 deactivateImpl client

-----------------------------------------------------------
-- CONNECTANDSUBSCRIBE
-----------------------------------------------------------
type QueueId = String

type ConnectAndSubscriptionParameters p =
  { topic :: String -- the routing / binding key
  , queueId :: QueueId -- the (secret) identification of the queue that we subscribe to.
  , login :: String -- RabbitMQ login name
  , passcode :: String -- RabbitMQ password
  , vhost :: String -- vhost name on the RabbitMQ server that the user credentials belong to.
  , previousQueues :: Array QueueId -- other queues to read, only during recovery (docsources/recovery.md).
  | p
  }

-- -- | We model a parameterless acknowledgement function, as we have no use case for parameters (yet).
-- type AcknowledgeFunction = Unit -> Unit
type AcknowledgementHeaders = {}
type AcknowledgeFunction = EffectFn1 AcknowledgementHeaders Unit
type MarkHandledFunction = EffectFn1 AcknowledgementHeaders Int

type Message =
  { body :: String
  , messageId :: String
  , ack :: AcknowledgeFunction
  , markHandled :: MarkHandledFunction
  , pendingCount :: Int
  }

foreign import connectAndSubscribeImpl
  :: forall p
   . EffectFn5
       StompClient
       (ConnectAndSubscriptionParameters p)
       (Message -> Step Message Unit)
       (Unit -> Step Message Unit)
       (Emitter Effect Message Unit)
       Unit

-- | Takes an EventSource and produces a function that takes an Emitter.
-- | Apply `produce` or `produce'` to it to create a Producer of Foreign.
connectAndSubscribe
  :: forall p
   . StompClient
  -> (ConnectAndSubscriptionParameters p)
  -> (Emitter Effect Message Unit)
  -> Effect Unit
connectAndSubscribe stompClient params = runEffectFn5 connectAndSubscribeImpl
  stompClient
  { topic: params.topic
  , queueId: params.queueId
  , login: params.login
  , passcode: params.passcode
  , vhost: params.vhost
  , previousQueues: params.previousQueues
  , traceTiming: traceTimingImpl
  }
  Emit
  Finish

-----------------------------------------------------------
-- MESSAGEPRODUCER
-----------------------------------------------------------
-- | A Producer of Messages.
messageProducer' :: forall f p. StompClient -> ConnectAndSubscriptionParameters p -> Producer Message (MonadPouchdb f) Unit
messageProducer' stompClient params = produce' (connectAndSubscribe stompClient params)

type StructuredMessage f =
  { body :: f
  , messageId :: String
  , ack :: AcknowledgeFunction
  , markHandled :: MarkHandledFunction
  , pendingCount :: Int
  }

messageProducer :: forall t f p. ReadForeign t => StompClient -> ConnectAndSubscriptionParameters p -> Producer (Either MultipleErrors (StructuredMessage t)) (MonadPouchdb f) Unit
messageProducer stompClient params = (messageProducer' stompClient params) $~ (forever decodeAndAcknowledgeUndecodable)
  where
  -- A message from the broker that cannot be decoded will never be handled: acknowledge it,
  -- so that the broker does not redeliver it after every reconnection. Internal messages
  -- (connection state, receipts) are always recognised and have a no-op acknowledgement.
  decodeAndAcknowledgeUndecodable :: Transformer Message (Either MultipleErrors (StructuredMessage t)) (MonadPouchdb f) Unit
  decodeAndAcknowledgeUndecodable = do
    Tuple decoded message <- liftFreeT $ Transform \m -> let d = decodeMessage m in Tuple d (Tuple d m)
    if isRight decoded || recognised message.body then pure unit
    else lift $ liftEffect $ runEffectFn1 message.ack {}

  recognised :: String -> Boolean
  recognised body = body == "noConnection" || body == "connection" || isAReceipt body

  decodeMessage :: Message -> Either MultipleErrors (StructuredMessage t)
  decodeMessage { body, messageId, ack, markHandled: markHandledFn, pendingCount } = case runExcept $ readJSON' body of
    Left e -> case body of
      "noConnection" -> Left $ singleton $ ForeignError "noConnection"
      "connection" -> Left $ singleton $ ForeignError "connection"
      -- The STOMP spec is precise on this. From the RECEIPT section:

      -- "A RECEIPT frame is an acknowledgment that the corresponding client frame has been processed by the server. 
      -- Since STOMP is stream based, the receipt is also a cumulative acknowledgment that all the previous frames 
      -- have been received by the server. However, these previous frames may not yet be fully processed."

      -- So watchForReceipt fires when the broker has processed the SEND frame — meaning it has accepted the message. 
      -- For RabbitMQ (which is what this code targets, given amq.topic), "processed" means the message has been 
      -- accepted and enqueued by the broker. It does not mean:

      -- The message has been delivered to a consumer
      -- The consumer has acknowledged it
      -- It is a publisher confirmation from the broker, not an end-to-end delivery guarantee. 
      -- If the destination queue exists and the broker successfully stored the message, that's what the receipt confirms.

      -- NOTICE that we misuse / overload the TypeMismatch constructor here for our purposes.
      s | isAReceipt s -> Left $ singleton (TypeMismatch "receipt" (unsafePartial $ fromJust $ getReceipt s))
      otherwise -> Left $ cons (ForeignError body) e
    Right m -> Right { body: m, messageId, ack, markHandled: markHandledFn, pendingCount }

  isAReceipt :: String -> Boolean
  isAReceipt = isJust <<< getReceipt

  getReceipt :: String -> Maybe String
  getReceipt = getFirstMatch (unsafeRegex "receipt:(.+)" noFlags)

-----------------------------------------------------------
-- ACKNOWLEDGE
-----------------------------------------------------------

acknowledge :: forall f. AcknowledgeFunction -> MonadPouchdb f Unit
acknowledge ack = liftEffect $ runEffectFn1 ack {}

markHandled :: forall f. MarkHandledFunction -> MonadPouchdb f Int
markHandled handled = liftEffect $ runEffectFn1 handled {}

-----------------------------------------------------------
-- UNSUBSCRIBE
-----------------------------------------------------------

foreign import unsubscribeImpl :: EffectFn2 StompClient QueueId Unit

-- | Unsubscribe from the queue.
unsubscribe :: StompClient -> QueueId -> Effect Unit
unsubscribe stompClient queueId = runEffectFn2 unsubscribeImpl stompClient queueId

-----------------------------------------------------------
-- SEND
-----------------------------------------------------------
type Destination = String
type Queue = String
type MessageId = String

foreign import sendImpl :: EffectFn4 StompClient Destination MessageId String Unit

-- | Send a string to a destination.
-- | Destinations start either with "/topic/" or with "/queue/".
send :: StompClient -> Destination -> MessageId -> String -> Effect Unit
send stompClient destination messageId messageString = runEffectFn4 sendImpl stompClient destination messageId messageString

sendToTopic :: StompClient -> UnschemedResourceIdentifier -> MessageId -> String -> Effect Unit
sendToTopic stompClient (UnschemedResourceIdentifier topic) messageId messageString = runEffectFn4 sendImpl stompClient ("/topic/" <> topic) messageId messageString

sendToQueue :: StompClient -> Queue -> MessageId -> String -> Effect Unit
sendToQueue stompClient queue messageId messageString = runEffectFn4 sendImpl stompClient ("/queue/" <> queue) messageId messageString
