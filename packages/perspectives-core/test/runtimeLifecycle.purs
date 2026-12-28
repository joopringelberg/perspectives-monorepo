-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.RuntimeLifecycle where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Reader (ask)
import Control.Parallel (parallel, sequential)
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), bracket, delay, error, forkAff, joinFiber, killFiber, supervise, throwError, try)
import Effect.Aff.AVar (put, read)
import Effect.Aff.Class (liftAff)
import Main (forkDatabasePersistence, forkJustInTimeModelLoader, forkReferentialIntegrityFixer, forkTimedTransactions, stopTrackedTimedTransactions)
import Perspectives.CoreTypes (IntegrityFix(..), JustInTimeModelLoad(..))
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Test.Unit (suite, test)
import Test.Unit.Assert (equal)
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

withinTimeout :: forall a. Aff a -> Aff a
withinTimeout action = do
  outcome <- sequential $
    parallel (delay (Milliseconds 5000.0) *> pure Nothing) <|> parallel (Just <$> try (supervise action))
  case outcome of
    Nothing -> throwError $ error "Deterministic runtime lifecycle test timed out"
    Just (Left failure) -> throwError failure
    Just (Right value) -> pure value
