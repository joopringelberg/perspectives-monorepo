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
-- along with this program.  If not, see <https://www.gnu.org/licenses/>.
--
-- Full text of this license can be found in the LICENSE directory in the projects root.
-- END LICENSE

module Perspectives.AMQP.IncomingPost
  ( incomingPost
  , retrieveBrokerService
  , pendingIncomingPostMessage
  ) where

import Control.Coroutine (Consumer, Producer, await, runProcess, ($$))
import Control.Monad.Error.Class (try)
import Control.Monad.Rec.Class (forever)
import Control.Monad.Trans.Class (lift)
import Data.Array (length, sort)
import Data.Array as Arr
import Data.Either (Either(..))
import Data.List.NonEmpty (head)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (size)
import Data.String (take)
import Data.Traversable (for, traverse)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Uncurried (runEffectFn1)
import Foreign (ForeignError(..), MultipleErrors)
import Perspectives.AMQP.Stomp (StructuredMessage, acknowledge, markHandled, messageProducer, sendToTopic)
import Perspectives.Assignment.Update (setProperty)
import Perspectives.Authenticate (decryptForRecipient, getTransportPrivateKey)
import Perspectives.CoreTypes (BrokerService, MonadPerspectives, MonadPerspectivesQuery, (##>))
import Perspectives.Data.EncodableMap (keys)
import Perspectives.Identifiers (buitenRol)
import Perspectives.Instances.ObjectGetters (context, externalRole, getProperty)
import Perspectives.Logging (debugBroker, traceBroker, warnBroker)
import Perspectives.ModelDependencies (accountHolder, accountHolderName, accountHolderPassword, accountHolderQueueName, brokerEndpoint, brokerServiceContractInUse, brokerServiceExchange, connectedToAMQPBroker, myBrokers, sysUser)
import Perspectives.Names (getMySystem, lookupIndexedContext)
import Perspectives.Persistence.API (cleanupDeletedDocs, deleteDocument, documentsInDatabase, excludeDocs, getDocument_)
import Perspectives.Persistence.Durability (acknowledgeWhenDurable, isRecovering, makeDurable, outsideTransactions)
import Perspectives.Persistence.PendingTransactionStore (storePendingTransaction)
import Perspectives.Persistence.RecoveryStore (queueInUse, queuesInUseBefore)
import Perspectives.Performance (ProfileSession, captureSession, countDecrypted, countEncrypted, profile, sessionEnabled, timed, traceTiming)
import Perspectives.Persistent (postDatabaseName)
import Perspectives.PerspectivesState (getBrokerService, getCurrentLanguage, getPerspectivesUser, getStompClientFactory, pushMessage, pushSystemMessage, removeMessage, setBrokerService, setStompClient, stompClient, transactionLevel, withTransactionPriority)
import Perspectives.Query.UnsafeCompiler (getPropertyFunction, getRoleInstances)
import Perspectives.Representation.InstanceIdentifiers (RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.ResourceIdentifiers (takeGuid)
import Perspectives.RunMonadPerspectivesTransaction (detectPublicStateChanges, runMonadPerspectivesTransaction')
import Perspectives.Sync.HandleTransaction (executeTransactionWithOutcome)
import Perspectives.Sync.HistoryRequest (HistoryRequestMessage(..), answerHistoryRequest)
import Perspectives.Sync.Recovery (RecoveryMessage, handleRecoveryMessage, isFromReplacedInstallation, refuseReplacedInstallation)
import Perspectives.Sync.SignedDelta (SignedDelta)
import Perspectives.Sync.PendingTransactions (DrainMode(..), drainPendingTransactions, settleIncomingTransaction, showEscalationNotice)
import Perspectives.Sync.OutgoingTransaction (OutgoingTransaction(..))
import Perspectives.Sync.TransactionForPeer (EncryptedTransactionForPeer(..), TransactionForPeer)
import Perspectives.TransactionQueue (TransactionPriority(..))
import Prelude (Unit, bind, ifM, pure, show, unit, void, when, ($), (*>), (<$>), (<>), (==), (>), (>>=), (<<<), (>=>), (>>>), discard, map)
import Simple.JSON (readJSON, writeJSON)

incomingPost :: MonadPerspectives Unit
incomingPost = do
  post <- postDatabaseName
  pushMessage "Cleaning up post database"
  nrOfKeptDocs <- cleanupDeletedDocs post
  debugBroker $ "Cleanup complete. Kept " <> show nrOfKeptDocs <> " non-deleted documents."
  removeMessage "Cleaning up post database"
  setConnectionState false
  { topic, queueId, login, passcode, vhost, url, previousQueues } <- getBrokerService
  -- Create a Stomp Client using the factory stored in state (real or test stub).
  factory <- getStompClientFactory
  stpClient <- liftEffect $ factory url
  -- Save the client in state.
  setStompClient stpClient
  -- Create a messageProducer: ConnectAndSubscriptionParameters
  (transactionProducer :: Producer (Either MultipleErrors (StructuredMessage EncryptedTransactionForPeer)) MonadPerspectives Unit) <- pure $ messageProducer stpClient
    { topic -- the PerspectivesSystem identifier.
    , queueId
    , login
    , passcode
    , vhost
    , previousQueues
    }
  -- Retry transactions that were stored as pending in an earlier session.
  drainPendingTransactions AtStartup
  debugBroker "Starting transaction consumer"
  void $ runProcess $ transactionProducer $$ transactionConsumer

  where
  transactionConsumer :: Consumer (Either MultipleErrors (StructuredMessage EncryptedTransactionForPeer)) MonadPerspectives Unit
  transactionConsumer = do
    postDB <- lift $ postDatabaseName
    forever do
      change <- await
      case change of
        Left me -> case head me of
          ForeignError "noConnection" -> lift $ timed "connection.state" "disconnected" (setConnectionState false)
          ForeignError "connection" -> lift do
            timed "connection.state" "connected" (setConnectionState true)
            timed "outbox.replay" "connection" sendOutgoingPost
          TypeMismatch "receipt" docId -> do
            -- The broker has acknowledged that it has received and stored the message with id docId.
            lift $ debugBroker $ "Received receipt for message with id " <> show docId <> ", deleting from post database"
            void $ lift $ timed "outbox.receipt-delete" docId (deleteDocument postDB docId Nothing)
          _ -> lift $ warnBroker ("Perspectives.AMQP.IncomingPost.transactionConsumer: " <> show me)
        Right { body, messageId, ack, markHandled: markHandled_, pendingCount } -> do
          lift $ liftEffect $ traceTiming "consumer.receive" messageId
          -- Nothing that goes wrong with a single message may stop this consumer.
          handled <- lift $ try $ timed "incoming.total" messageId do
            showPendingIncomingTransactions pendingCount
            padding <- transactionLevel
            debugBroker $ padding <> "Executing incoming post transaction from author " <> unwrap (unwrap body).author <> " and timestamp " <> show (unwrap body).timeStamp
            profileSession <- liftEffect captureSession
            decrypted <- profile profileSession "decrypt" $ timed "incoming.decrypt" messageId (decryptTransaction profileSession body)
            case decrypted of
              -- We cannot read the message now, but may later (when our transport key is available):
              -- leave it unacknowledged, so that the broker redelivers it after reconnection.
              NotYetReadable reason -> warnBroker $ "Leaving an incoming message unacknowledged: " <> reason
              -- We will never be able to read this message: acknowledge it, so that the broker does not
              -- redeliver it forever. History requests repair the gaps it may leave (§10.6).
              Unreadable reason -> do
                warnBroker $ "Dropping an unreadable incoming message: " <> reason
                timed "consumer.ack" messageId (acknowledge ack)
              -- A history request (§10.6) is answered outside any transaction; it is never stored as pending.
              -- It is acknowledged even if answering fails: the requester will ask again.
              ReadHistoryRequest historyRequest -> do
                answered <- try $ answerHistoryRequest historyRequest
                case answered of
                  Left e -> warnBroker $ "Could not answer a history request: " <> show e
                  Right _ -> pure unit
                timed "consumer.ack" messageId (acknowledge ack)
              -- The protocol repeats what is lost, so this is acknowledged even if it fails.
              ReadRecoveryMessage message -> do
                try (handleRecoveryMessage message) >>= case _ of
                  Left e -> warnBroker $ "Could not handle a message about recovery: " <> show e
                  Right _ -> pure unit
                timed "consumer.ack" messageId (acknowledgeWhenDurable $ runEffectFn1 ack {})
              ReadTransaction transaction ->
                ifM (isFromReplacedInstallation transaction)
                  (refuseReplacedInstallation transaction *> acknowledgeWhenDurable (runEffectFn1 ack {})) $
                  ifM (liftEffect isRecovering)
                    -- It will be executed when this copy has learned what the lost computer knew.
                    (storePendingTransaction transaction [] *> acknowledgeWhenDurable (runEffectFn1 ack {}))
                    do
                      liftEffect $ traceTiming "incoming.admission.requested" messageId
                      outcome <- try $ withTransactionPriority BackgroundTransaction do
                        liftEffect $ traceTiming "incoming.admission.granted" messageId
                        o <- profile profileSession "incomingCascade"
                          $ timed "incoming.transaction" messageId
                          $
                            runMonadPerspectivesTransaction'
                              false
                              (ENR $ EnumeratedRoleType sysUser)
                              (profile profileSession "executeTransaction" (executeTransactionWithOutcome transaction))
                        profile profileSession "publicStates" $ timed "incoming.public-states" messageId detectPublicStateChanges
                        pure o
                      -- Acknowledge late (I-10): only once the transaction has been executed, rejected, quarantined
                      -- or durably stored as pending. If even storing it fails, the message stays unacknowledged
                      -- and the broker redelivers it after reconnection; handling a redelivery is idempotent.
                      settled <- try $ settleIncomingTransaction transaction outcome
                      case settled of
                        Left e -> warnBroker $ "Could not store an incoming transaction; it stays unacknowledged: " <> show e
                        Right _ -> timed "consumer.ack" messageId (acknowledgeWhenDurable $ runEffectFn1 ack {})
          case handled of
            Left e -> lift $ warnBroker $ "Could not handle an incoming message; it stays unacknowledged: " <> show e
            Right _ -> pure unit
          lift do
            remainingCount <- markHandled markHandled_
            showPendingIncomingTransactions remainingCount
            -- Under a continuous stream of messages, the periodic save does this.
            when (remainingCount == 0)
              $ try makeDurable >>= case _ of
                  Left e -> warnBroker $ "The results of incoming messages could not be saved; they stay unacknowledged: " <> show e
                  Right _ -> pure unit
          -- This transaction may have filled gaps that block stored transactions.
          lift $ timed "incoming.drain-pending" messageId (drainPendingTransactions AfterIncoming)

  setConnectionState :: Boolean -> MonadPerspectives Unit
  setConnectionState c = do
    mySystem <- getMySystem
    padding <- transactionLevel
    debugBroker $ padding <> "Setting connection state to " <> show c
    withTransactionPriority BackgroundTransaction
      $ void
      $ runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) (setProperty [ RoleInstance $ buitenRol mySystem ] (EnumeratedPropertyType connectedToAMQPBroker) Nothing [ Value $ show c ])
    pure unit

  -- | Send all transactions that have accumulated in the post database while we had no connection to the Broker.
  sendOutgoingPost :: MonadPerspectives Unit
  sendOutgoingPost = outsideTransactions do
    postDB <- postDatabaseName
    (waitingTransactions :: Array String) <- documentsInDatabase postDB excludeDocs >>= _.rows >>> map _.id >>> pure
    mstompClient <- stompClient
    case mstompClient of
      -- TODO. Order transactions to increasing timestamps (TransactionForPeer, timeStamp)
      Just stompClient -> do
        (transactions :: Array OutgoingTransaction) <- sort <$> traverse (getDocument_ postDB) waitingTransactions
        -- We do not delete here; only when we receive the receipt.
        if length transactions > 0 then
          debugBroker $ "Sending " <> show (length transactions) <> " outgoing transactions that were waiting in the post database"
        else pure unit
        void $ for transactions \(OutgoingTransaction { _id, receiver, transaction }) -> liftEffect $ sendToTopic stompClient receiver _id (writeJSON transaction)
      _ -> pure unit

  decryptTransaction :: ProfileSession -> EncryptedTransactionForPeer -> MonadPerspectives DecryptedMessage
  decryptTransaction profileSession (EncryptedTransactionForPeer { encryptedDeltas }) = do
    profiling <- liftEffect $ sessionEnabled profileSession
    when profiling $ liftEffect $ countEncrypted profileSession encryptedDeltas.ciphertext (length encryptedDeltas.wrappedKeys)
    currentUser <- getPerspectivesUser
    transportPrivateKey <- getTransportPrivateKey
    case transportPrivateKey, Arr.head (Arr.filter (\wrappedKey -> unwrap wrappedKey.recipient == takeGuid (unwrap currentUser)) encryptedDeltas.wrappedKeys) of
      Nothing, _ -> pure $ NotYetReadable "no transport private key available"
      _, Nothing -> pure $ Unreadable ("no wrapped transport key found for recipient " <> show currentUser)
      Just privateKey, Just wrappedKey -> do
        decryption <- try $ liftAff $ decryptForRecipient encryptedDeltas.ciphertext encryptedDeltas.iv wrappedKey.wrappedKey privateKey
        case decryption of
          Left e -> pure $ Unreadable ("could not decrypt: " <> show e)
          Right payload -> case readJSON payload of
            Right (HistoryRequestMessage { historyRequest }) -> pure $ ReadHistoryRequest historyRequest
            Left _ -> case readJSON payload of
              Right (message :: RecoveryMessage) -> pure $ ReadRecoveryMessage message
              Left _ -> case readJSON payload of
                Right (transaction :: TransactionForPeer) -> do
                  when profiling $ liftEffect $ countDecrypted profileSession payload (length (unwrap transaction).deltas) (size $ keys (unwrap transaction).publicKeys)
                  pure $ ReadTransaction transaction
                Left e -> pure $ Unreadable ("could not decode decrypted transaction payload: " <> show e)

-- | The result of decrypting an incoming message.
-- | NotYetReadable: we may be able to read it later; it must not be acknowledged.
-- | Unreadable: we will never be able to read it; it should be acknowledged.
data DecryptedMessage
  = NotYetReadable String
  | Unreadable String
  | ReadHistoryRequest SignedDelta
  | ReadRecoveryMessage RecoveryMessage
  | ReadTransaction TransactionForPeer

-- | Construct the BrokerService from the database, if possible, and set it in PerspectivesState.
retrieveBrokerService :: MonadPerspectives Unit
retrieveBrokerService = lookupIndexedContext myBrokers
  >>=
    ( \mbrokers -> case mbrokers of
        Nothing -> do
          debugBroker "No BrokerService instance found in myBrokers context"
          pure Nothing
        Just brokers -> do
          traceBroker ("Retrieved brokerservices: " <> show brokers)
          brokers ##>
            getRoleInstances (CR $ CalculatedRoleType brokerServiceContractInUse)
            >=> context
            >=> getRoleInstances (ENR $ EnumeratedRoleType accountHolder)
            >=> constructBrokerServiceForUser
    )
  >>= \bs -> do
    traceBroker $ "Retrieved BrokerService instance: " <> show bs
    setBrokerService bs

-- | Construct a BrokerService object for a particular AccountHolder.
constructBrokerServiceForUser :: RoleInstance -> MonadPerspectivesQuery BrokerService
constructBrokerServiceForUser accountHolder = do
  (Value login) <- getProperty (EnumeratedPropertyType accountHolderName) accountHolder
  (Value passcode) <- getProperty (EnumeratedPropertyType accountHolderPassword) accountHolder

  brokerContractExternal <- (context >=> externalRole) accountHolder
  endpointGetter <- lift $ lift $ getPropertyFunction brokerEndpoint
  (Value url) <- endpointGetter brokerContractExternal
  exchangeGetter <- lift $ lift $ getPropertyFunction brokerServiceExchange
  (Value vhost) <- exchangeGetter brokerContractExternal
  queueNameGetter <- lift $ lift $ getPropertyFunction accountHolderQueueName
  (Value queueName) <- queueNameGetter brokerContractExternal
  recovering <- liftEffect isRecovering
  previousQueues <- lift $ lift $ if recovering then queuesInUseBefore queueName else pure []
  queueId <- lift $ lift $ queueInUse queueName
  -- The topic is the unique identifier of this peer (his PerspectivesUsers instance).
  -- RabbitMQ will forward the messages sent to this topic to the various queues the user has, 
  -- one for each PerspectivesSystem (i.e. one for each installation).
  perspectivesUser <- lift $ lift $ getPerspectivesUser
  lift $ lift $ debugBroker $ "Constructing BrokerService for user: " <> show (unwrap perspectivesUser)
  pure $
    { topic: (takeGuid $ unwrap perspectivesUser)
    , queueId
    , login
    , passcode
    , vhost
    , url
    , previousQueues
    }

showPendingIncomingTransactions :: Int -> MonadPerspectives Unit
showPendingIncomingTransactions pendingCount =
  if pendingCount > 0 then do
    language <- getCurrentLanguage
    debugBroker $ "There are " <> show pendingCount <> " pending incoming transactions"
    pushSystemMessage (pendingIncomingPostMessage language pendingCount)
  else do
    debugBroker "There are no pending incoming transactions"
    -- Give the navbar back to the notice about escalated pending transactions, if any (§10.7).
    showEscalationNotice

pendingIncomingPostMessage :: String -> Int -> String
pendingIncomingPostMessage language pendingCount =
  if take 2 language == "nl" then
    "Bezig met " <> show pendingCount <> (if pendingCount == 1 then " inkomend bericht" else " inkomende berichten")
  else if pendingCount == 1 then
    "Working on 1 incoming message"
  else
    "Working on " <> show pendingCount <> " incoming messages"
