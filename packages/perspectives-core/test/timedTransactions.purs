-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.TimedTransactions where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.Reader (ask)
import Control.Parallel (parallel, sequential)
import Data.Either (Either(..), isLeft)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, error, forkAff, joinFiber, killFiber, supervise, throwError, try)
import Effect.Aff.AVar (empty, put, read, take, tryRead)
import Effect.Aff.Class (liftAff)
import Main (forkTimedTransactions, forkTrackedTimedTransaction, stopTrackedTimedTransactions)
import Perspectives.CoreTypes (RepeatingTransaction(..))
import Perspectives.ModelDependencies (sysUser)
import Perspectives.PerspectivesState (transactionFlag)
import Perspectives.Repetition (Duration(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedRoleType(..), RoleType(..), StateIdentifier(..))
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  suite "Timed transaction shutdown" do
    test "stopping the dispatcher and its children releases active transactions" $ withinTimeout $
      runPerspectivesWithoutCouchdb "timed-transaction-test" do
        state <- ask
        timing <- gets _.transactionWithTiming
        flag <- transactionFlag
        liftAff do
          entered <- empty
          never <- empty
          let actor = ENR $ EnumeratedRoleType sysUser
          scheduler <- forkAff $ forkTimedTransactions timing state
          put
            ( PostponedTransaction
                { transaction: pure unit
                , instanceId: "delayed"
                , stateId: StateIdentifier "state"
                , authoringRole: actor
                , startMoment: Minute 1.0
                }
            )
            timing
          put
            ( SettledTransaction
                { transaction: liftAff $ put unit entered *> take never
                , instanceId: "unkeyed"
                , stateId: Nothing
                , authoringRole: actor
                , capturedBindings: []
                }
            )
            timing
          take entered
          children <- _.timedTransactionChildren <$> read state
          equal 2 $ Map.size children
          killFiber (error "stop dispatcher") scheduler
          stopTrackedTimedTransactions state
          remaining <- _.timedTransactionChildren <$> read state
          equal 0 $ Map.size remaining
          tryRead flag >>= equal (Just true)

    test "completed and failed children remove their tracking entries" $ withinTimeout $
      runPerspectivesWithoutCouchdb "timed-transaction-test" do
        state <- ask
        liftAff do
          finished <- empty
          failed <- empty
          failNow <- empty
          successFiber <- forkTrackedTimedTransaction state false Nothing $ put unit finished
          failedFiber <- forkTrackedTimedTransaction state false Nothing $ put unit failed *> take failNow *> throwError (error "synthetic failure")
          take finished
          take failed
          joinFiber successFiber
          observer <- forkAff $ try $ joinFiber failedFiber
          put unit failNow
          result <- joinFiber observer
          assert "The child failure must remain observable" $ isLeft result
          let
            waitForCleanup = do
              children <- _.timedTransactionChildren <$> read state
              if Map.isEmpty children then pure unit
              else delay (Milliseconds 1.0) *> waitForCleanup
          waitForCleanup

    test "cancelling the dispatcher during registration cannot orphan its child" $ withinTimeout $
      runPerspectivesWithoutCouchdb "timed-transaction-test" do
        state <- ask
        liftAff do
          entered <- empty
          never <- empty
          held <- take state
          dispatcher <- forkAff $ forkTrackedTimedTransaction state false Nothing $ put unit entered *> take never
          delay (Milliseconds 0.0)
          cancelling <- forkAff $ killFiber (error "cancel during registration") dispatcher
          delay (Milliseconds 0.0)
          put held state
          joinFiber cancelling
          take entered
          children <- _.timedTransactionChildren <$> read state
          equal 1 $ Map.size children
          stopTrackedTimedTransactions state
          remaining <- _.timedTransactionChildren <$> read state
          equal 0 $ Map.size remaining

withinTimeout :: forall a. Aff a -> Aff a
withinTimeout action = do
  outcome <- sequential $
    parallel (delay (Milliseconds 3000.0) *> pure Nothing) <|> parallel (Just <$> try (supervise action))
  case outcome of
    Nothing -> throwError $ error "Timed transaction test timed out"
    Just (Left failure) -> throwError failure
    Just (Right value) -> pure value
