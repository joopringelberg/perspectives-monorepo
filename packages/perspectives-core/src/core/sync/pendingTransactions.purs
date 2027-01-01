-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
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

-- | Running incoming peer transactions and retrying the ones that were stored in the
-- | PendingTransactionStore (blocked by version gaps or failed with an exception).
-- | See docsources/delta-ordering.md §10 (unblocking).
-- |
-- | All functions in this module run in MonadPerspectives, *outside* any transaction:
-- | each (re)execution is its own outermost transaction, admitted as background work.
-- | Never call them from within a MonadPerspectivesTransaction or from within
-- | withTransactionPriority: that would deadlock on the transaction flag or the admission queue.
module Perspectives.Sync.PendingTransactions
  ( DrainMode(..)
  , runIncomingTransaction
  , settleIncomingTransaction
  , drainPendingTransactions
  , escalationDelay
  , isEscalated
  , escalationNotice
  , showEscalationNotice
  , refreshEscalation
  , PendingTransactionSummary
  , pendingTransactionSummaries
  , restartPendingTransactionById
  , discardPendingTransactionById
  ) where

import Prelude

import Control.Monad (unlessM)
import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.Error.Class (try)
import Data.Array (catMaybes, elem, filter, filterA, length, nub, null, sortBy)
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Foldable (any)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.String (take)
import Data.Traversable (for)
import Effect.Class (liftEffect)
import Effect.Exception (Error)
import Effect.Now (now)
import Effect.Ref as Ref
import Perspectives.CoreTypes (MonadPerspectives, PendingDrainGuard(..), PendingDrainState)
import Perspectives.Logging (traceSync, warnSync)
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Persistence.DeltaStore (extractDeltaInfo, safeKey)
import Perspectives.Persistence.PendingTransactionStore (MissingDelta, PendingTransactionRecord(..), blockedStatus, failedStatus, getAllPendingTransactions, getPendingTransactionsForResource, pendingTransactionDocId, recordFailedTransaction, removePendingTransactionById, removePendingTransactionFor, restartPendingTransaction)
import Perspectives.Persistence.Durability (isRecovering)
import Perspectives.Persistence.RecoveryStore (Recovery(..), getRecovery)
import Perspectives.Persistence.ResourceVersionStore (getResourceVersion)
import Perspectives.PerspectivesState (getCurrentLanguage, pushSystemMessage, removeSystemMessage, withTransactionPriority)
import Perspectives.Representation.TypeIdentifiers (EnumeratedRoleType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (detectPublicStateChanges, runMonadPerspectivesTransaction')
import Perspectives.Sync.HandleTransaction (TransactionOutcome(..), executeTransactionWithOutcome)
import Perspectives.Sync.HistoryRequest (requestHistoryNow, requestMissingHistory)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.TransactionForPeer (TransactionForPeer)
import Perspectives.Sync.DateTime (SerializableDateTime)
import Perspectives.TransactionQueue (TransactionPriority(..))

-- | AfterIncoming: retry only blocked records that may have become executable: those whose
-- |   recorded gap keys have advanced, and those that failed with an exception.
-- | AtStartup: retry every record once, including those with failed status, so that records
-- |   stored before a restart are reconsidered. Later passes of the same drain use AfterIncoming.
data DrainMode = AfterIncoming | AtStartup

derive instance Eq DrainMode

-- | Execute an incoming transaction as an outermost, non-sharing background transaction and
-- | maintain the PendingTransactionStore accordingly. Does not drain.
runIncomingTransaction :: TransactionForPeer -> MonadPerspectives Unit
runIncomingTransaction t = do
  outcome <- try $ withTransactionPriority BackgroundTransaction do
    o <- runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) (executeTransactionWithOutcome t)
    detectPublicStateChanges
    pure o
  void $ settleIncomingTransaction t outcome

-- | Record the result of (re)executing an incoming transaction in the PendingTransactionStore.
-- | * An exception is never lost: the transaction is stored as pending, with the error (I-10).
-- | * A blocked transaction has already been stored by executeTransaction'.
-- | * Otherwise a pending record for this transaction (if any) is removed.
-- | Returns true iff the transaction no longer needs to be retried.
settleIncomingTransaction :: TransactionForPeer -> Either Error TransactionOutcome -> MonadPerspectives Boolean
settleIncomingTransaction t = case _ of
  Left e -> do
    warnSync $ "Incoming transaction failed and is kept for a retry: " <> show e
    recordFailedTransaction t (show e)
    pure false
  Right (Blocked _) -> pure false
  Right (Rejected reason) -> do
    -- A transaction that could not be verified changes nothing. If it was stored before,
    -- count this as a failed attempt; otherwise drop it, as before.
    known <- pendingTransactionDocId t >>= getPendingTransactionsForResource
    case known of
      Just _ -> recordFailedTransaction t reason *> pure false
      Nothing -> pure true
  Right Executed -> removePendingTransactionFor t *> pure true
  Right Quarantined -> removePendingTransactionFor t *> pure true

-- | Retry pending transactions until a pass makes no progress.
-- | Each retry is its own outermost background transaction that goes through the complete
-- | receive pipeline (epoch, verification, baselines, gap check).
-- | If a drain is requested while one is running, the running drain makes another pass.
-- | Finally, history is requested for transactions that have been blocked for too long.
drainPendingTransactions :: DrainMode -> MonadPerspectives Unit
drainPendingTransactions mode = unlessM (liftEffect isRecovering) do
  PendingDrainGuard guard <- gets _.pendingTransactionDrain
  { draining } <- liftEffect $ Ref.read guard
  if draining then liftEffect $ Ref.modify_ (_ { dirty = true }) guard
  else do
    liftEffect $ Ref.modify_ (_ { draining = true, dirty = false }) guard
    result <- try (pass guard mode)
    -- What is still blocked after the passes may need a history request (§10.6).
    requested <- try requestMissingHistory
    liftEffect $ Ref.modify_ (_ { draining = false, dirty = false }) guard
    -- What is still pending after the passes may have to be brought to the user's attention (§10.7).
    escalated <- try refreshEscalation
    case result of
      Left e -> warnSync $ "Draining pending transactions failed: " <> show e
      Right _ -> pure unit
    case requested of
      Left e -> warnSync $ "Requesting missing history failed: " <> show e
      Right _ -> pure unit
    case escalated of
      Left e -> warnSync $ "Escalating pending transactions failed: " <> show e
      Right _ -> pure unit

  where
  pass :: Ref.Ref PendingDrainState -> DrainMode -> MonadPerspectives Unit
  pass guard passMode = do
    liftEffect $ Ref.modify_ (_ { dirty = false }) guard
    -- Recovered changes are retried by Perspectives.Sync.Recovery, without automatic actions.
    recovered <- maybe [] (\(Recovery { waiting }) -> waiting) <$> getRecovery
    records <- filter (\(PendingTransactionRecord { _id }) -> not $ elem _id recovered) <$> getAllPendingTransactions
    candidates <- filterA (eligible passMode) (sortBy byTime records)
    if null candidates then pure unit
    else do
      traceSync $ "Retrying " <> show (length candidates) <> " pending transaction(s)"
      progress <- for candidates retry
      { dirty } <- liftEffect $ Ref.read guard
      if any identity progress || dirty then pass guard AfterIncoming else pure unit

  byTime :: PendingTransactionRecord -> PendingTransactionRecord -> Ordering
  byTime (PendingTransactionRecord a) (PendingTransactionRecord b) =
    compare (unwrap a.transaction).timeStamp (unwrap b.transaction).timeStamp
      <> compare (unwrap a.transaction).author (unwrap b.transaction).author

  eligible :: DrainMode -> PendingTransactionRecord -> MonadPerspectives Boolean
  eligible AtStartup _ = pure true
  eligible AfterIncoming (PendingTransactionRecord r) =
    if r.status /= blockedStatus then pure false
    -- A failed execution has no recorded gaps; retry it (bounded by maxFailedAttempts).
    else if null r.missingDeltas then pure true
    -- A record is worth a full retry once one of its recorded gaps has been filled.
    else do
      advanced <- for r.missingDeltas \m -> (_ >= m.expectedVersion) <$> getResourceVersion m.resourceKey
      pure $ any identity advanced

  retry :: PendingTransactionRecord -> MonadPerspectives Boolean
  retry (PendingTransactionRecord r) = do
    outcome <- try $ withTransactionPriority BackgroundTransaction do
      o <- runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) (executeTransactionWithOutcome r.transaction)
      detectPublicStateChanges
      pure o
    done <- settleIncomingTransaction r.transaction outcome
    -- Remove the record we retried by its own identifier as well, so that a drain can never
    -- keep retrying a record that it considers handled.
    when done (removePendingTransactionById r._id)
    pure done

-----------------------------------------------------------
-- ESCALATION (§10.7)
-----------------------------------------------------------

-- | A transaction that has been blocked on version gaps for this many milliseconds is
-- | brought to the user's attention.
escalationDelay :: Number
escalationDelay = 24.0 * 60.0 * 60000.0

-- | Whether this pending record should be brought to the user's attention at `time`
-- | (milliseconds since the epoch). Escalation is derived, not stored:
-- | * a failed record (it is no longer retried automatically, only at startup);
-- | * a record that has been blocked on version gaps for at least escalationDelay.
-- | An escalated record is still retried, and history is still requested for it.
isEscalated :: Number -> PendingTransactionRecord -> Boolean
isEscalated time (PendingTransactionRecord r) =
  r.status == failedStatus || (r.status == blockedStatus && not (null r.missingDeltas) && since)
  where
  since = case r.blockedSince of
    Nothing -> false
    Just t -> time - t >= escalationDelay

-- | Count the escalated records and their distinct authors and keep the counts in the drain
-- | guard. Shows the notice when there are escalated records; removes it when the last one
-- | has gone (so that a notice of another kind is left alone).
refreshEscalation :: MonadPerspectives Unit
refreshEscalation = do
  time <- currentMillis
  records <- filter (isEscalated time) <$> getAllPendingTransactions
  let
    escalated = length records
    escalatedPeers = length $ nub $ map (\(PendingTransactionRecord r) -> (unwrap r.transaction).author) records
  PendingDrainGuard guard <- gets _.pendingTransactionDrain
  previous <- liftEffect $ Ref.read guard
  liftEffect $ Ref.modify_ (_ { escalated = escalated, escalatedPeers = escalatedPeers }) guard
  if escalated > 0 then showEscalationNotice
  else if previous.escalated > 0 then removeSystemMessage
  else pure unit

-- | Show the escalation notice in the navbar if there are escalated records (as counted at
-- | the end of the last drain), otherwise clear the navbar message.
showEscalationNotice :: MonadPerspectives Unit
showEscalationNotice = do
  PendingDrainGuard guard <- gets _.pendingTransactionDrain
  { escalated, escalatedPeers } <- liftEffect $ Ref.read guard
  if escalated > 0 then do
    language <- getCurrentLanguage
    pushSystemMessage (escalationNotice language escalated escalatedPeers)
  else removeSystemMessage

escalationNotice :: String -> Int -> Int -> String
escalationNotice language transactions peers =
  if take 2 language == "nl" then
    show transactions <> (if transactions == 1 then " transactie" else " transacties") <> " van "
      <> show peers
      <> (if peers == 1 then " peer" else " peers")
      <> (if transactions == 1 then " wacht" else " wachten")
      <> " op ontbrekende gegevens"
  else
    show transactions <> (if transactions == 1 then " transaction" else " transactions") <> " from "
      <> show peers
      <> (if peers == 1 then " peer" else " peers")
      <> (if transactions == 1 then " is" else " are")
      <> " waiting for missing data"

-----------------------------------------------------------
-- USER ACTIONS (§10.7)
-----------------------------------------------------------

-- | What the user gets to see of a pending transaction.
type PendingTransactionSummary =
  { id :: String
  , author :: String
  , timeStamp :: SerializableDateTime
  , status :: String
  , attempts :: Int
  , lastError :: Maybe String
  , blockedSince :: Maybe Number
  , historyRequestedAt :: Maybe Number
  , historyRequests :: Int
  , missingDeltas :: Array MissingDelta
  , resourceKeys :: Array String
  , escalated :: Boolean
  }

-- | All pending transactions, oldest first.
pendingTransactionSummaries :: MonadPerspectives (Array PendingTransactionSummary)
pendingTransactionSummaries = do
  time <- currentMillis
  records <- getAllPendingTransactions
  pure $ map (summarise time) (sortBy byStoredTime records)
  where
  byStoredTime (PendingTransactionRecord a) (PendingTransactionRecord b) =
    compare (unwrap a.transaction).timeStamp (unwrap b.transaction).timeStamp

  summarise :: Number -> PendingTransactionRecord -> PendingTransactionSummary
  summarise time record@(PendingTransactionRecord r) =
    { id: r._id
    , author: unwrap (unwrap r.transaction).author
    , timeStamp: (unwrap r.transaction).timeStamp
    , status: r.status
    , attempts: r.attempts
    , lastError: r.lastError
    , blockedSince: r.blockedSince
    , historyRequestedAt: r.historyRequestedAt
    , historyRequests: r.historyRequests
    , missingDeltas: r.missingDeltas
    , resourceKeys: nub $ catMaybes $ map
        (\(SignedDelta { encryptedDelta }) -> (safeKey <<< _.resourceKey) <$> extractDeltaInfo encryptedDelta)
        (unwrap r.transaction).deltas
    , escalated: isEscalated time record
    }

-- | The user asks to retry a pending transaction: give its record a fresh start (it becomes
-- | eligible for automatic retries again and its escalation clock restarts) and, if it is
-- | blocked on gaps, ask its author for the missing history right away.
-- | Returns false if there is no such record. Does not drain: the caller should start a
-- | drain (outside any transaction) to retry the record.
restartPendingTransactionById :: String -> MonadPerspectives Boolean
restartPendingTransactionById docId = do
  time <- currentMillis
  mrecord <- restartPendingTransaction docId time
  case mrecord of
    Nothing -> pure false
    Just record -> do
      -- Neither a failing history request nor a failing notice undoes the restart.
      void $ try $ requestHistoryNow record
      void $ try refreshEscalation
      pure true

-- | The user accepts the loss of a pending transaction: remove its record.
-- | Its deltas can still arrive later, by redelivery or as history.
discardPendingTransactionById :: String -> MonadPerspectives Unit
discardPendingTransactionById docId = do
  warnSync $ "Discarding pending transaction " <> docId <> " on the user's request"
  removePendingTransactionById docId
  void $ try refreshEscalation

currentMillis :: MonadPerspectives Number
currentMillis = liftEffect $ unwrap <<< unInstant <$> now
