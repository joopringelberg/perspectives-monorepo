-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.RuntimeLifecycle where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.AvarMonadAsk (modify)
import Control.Monad.Reader (ask)
import Control.Parallel (parallel, sequential)
import Data.Either (Either(..), isLeft)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), bracket, delay, error, forkAff, joinFiber, killFiber, supervise, throwError, try)
import Effect.AVar (AVar)
import Effect.Aff.AVar (empty, put, read, tryTake)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref (new) as Ref
import Main (RuntimeServices, forkDatabasePersistence, forkJustInTimeModelLoader, forkReferentialIntegrityFixer, forkTimedTransactions, stopRuntime, stopTrackedTimedTransactions)
import Perspectives.CoreTypes (IntegrityFix(..), JustInTimeModelLoad(..), PerspectivesState, RepeatingTransaction(..), ResourceToBeStored(..))
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Representation.InstanceIdentifiers (RoleInstance(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedRoleType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (runMonadPerspectivesTransaction)
import Perspectives.RunPerspectives (runPerspectivesWithState, runPerspectivesWithoutCouchdb)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  suite "Deterministic runtime lifecycle harness" do
    test "starts and stops local core services without installation or model loading"
      $ withinTimeout
      $ runPerspectivesWithoutCouchdb "runtime-lifecycle-harness" do
          state <- ask
          liftAff $ bracket
            ( do
                modelToLoad <- _.modelToLoad <$> read state
                missingResource <- _.missingResource <$> read state
                transactionWithTiming <- _.transactionWithTiming <$> read state
                modelFiber <- forkAff $ forkJustInTimeModelLoader modelToLoad
                integrityFiber <- forkAff $ forkReferentialIntegrityFixer missingResource
                persistenceFiber <- forkAff $ forkDatabasePersistence state
                timedFiber <- forkAff $ forkTimedTransactions transactionWithTiming state
                pure { modelToLoad, missingResource, modelFiber, integrityFiber, persistenceFiber, timedFiber }
            )
            ( \services -> do
                put Stop services.modelToLoad
                joinFiber services.modelFiber
                put StopFixing services.missingResource
                joinFiber services.integrityFiber
                killFiber (error "Stopping synthetic persistence service") services.persistenceFiber
                killFiber (error "Stopping synthetic timed-transaction dispatcher") services.timedFiber
                stopTrackedTimedTransactions state
            )
            \_ -> do
              delay (Milliseconds 0.0)
              pure unit
          liftAff do
            children <- _.timedTransactionChildren <$> read state
            equal 0 $ Map.size children

    test "stopping finishes work that was triggered by earlier work, saves, and lets nothing start afterwards"
      $ withinTimeout
      $ withServices \state services finished -> do
          { transactionWithTiming } <- read state
          let
            record = put unit finished
            settled transaction = SettledTransaction
              { transaction, instanceId: "test", stateId: Nothing, authoringRole: actor, capturedBindings: [] }
          put
            ( settled do
                liftAff $ delay (Milliseconds 20.0)
                -- Triggers more work, as an action can.
                liftAff $ put (settled $ liftAff record) transactionWithTiming
            )
            transactionWithTiming
          stopRuntime state services
          tryTake finished >>= equal (Just unit)
          later <- forkAff $ runPerspectivesWithState (runMonadPerspectivesTransaction actor $ liftAff record) state
          delay (Milliseconds 50.0)
          tryTake finished >>= equal Nothing
          killFiber (error "end of test") later

    test "a failed save is reported, leaves the runtime working, and stopping can be tried again"
      $ withinTimeout
      $ withServices \state services finished -> do
          -- This resource is not in the cache, so it cannot be saved.
          runPerspectivesWithState (modify _ { entitiesToBeStored = [ Rle $ RoleInstance "def:#lost" ] }) state
          failed <- try $ stopRuntime state services
          assert "Stopping must fail" $ isLeft failed
          void $ runPerspectivesWithState (runMonadPerspectivesTransaction actor $ liftAff $ put unit finished) state
          tryTake finished >>= equal (Just unit)
          runPerspectivesWithState (modify _ { entitiesToBeStored = [] }) state
          stopRuntime state services

actor :: RoleType
actor = ENR $ EnumeratedRoleType sysUser

withServices :: (AVar PerspectivesState -> Ref RuntimeServices -> AVar Unit -> Aff Unit) -> Aff Unit
withServices action = runPerspectivesWithoutCouchdb "runtime-lifecycle-harness" do
  state <- ask
  liftAff do
    { transactionWithTiming } <- read state
    timed <- forkAff $ forkTimedTransactions transactionWithTiming state
    persistence <- forkAff $ forkDatabasePersistence state
    services <- liftEffect $ Ref.new { persistence: Just persistence, others: [ timed ] }
    finished <- empty
    action state services finished

withinTimeout :: forall a. Aff a -> Aff a
withinTimeout action = do
  outcome <- sequential $
    parallel (delay (Milliseconds 5000.0) *> pure Nothing) <|> parallel (Just <$> try (supervise action))
  case outcome of
    Nothing -> throwError $ error "Deterministic runtime lifecycle test timed out"
    Just (Left failure) -> throwError failure
    Just (Right value) -> pure value
