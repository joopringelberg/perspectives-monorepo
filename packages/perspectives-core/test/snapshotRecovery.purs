-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.SnapshotRecovery where

import Prelude

import Control.Monad.Error.Class (try)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (bracket, finally)
import Effect.Aff.Class (liftAff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import IDBKeyVal (idbDel)
import Perspectives.Cuid2 (cuid2)
import Perspectives.Persistence.API (addDocument_, getDocument_, tryGetDocument_)
import Perspectives.Persistence.Types (runMonadPouchdb)
import Perspectives.Representation.InstanceIdentifiers (PerspectivesUser(..))
import Test.PDRInstance (destroyUserDatabases, loadKeypair, restoreSnapshot, snapshotExists, snapshotPDR)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

foreign import temporarySnapshot :: EffectFnAff { directory :: String, cleanup :: EffectFnAff Unit }
foreign import writeTestAttachment :: String -> EffectFnAff Unit
foreign import readTestAttachment :: String -> EffectFnAff String
foreign import removeTestSnapshotStore :: String -> String -> EffectFnAff Unit
foreign import makeLegacyTestSnapshot :: String -> String -> EffectFnAff Unit

main :: Effect Unit
main = runTest do
  suite "Test snapshot recovery" do
    test "preserves and clears synchronization stores and invalidates incomplete captures" $
      bracket (fromEffectFnAff temporarySnapshot) (\fixture -> fromEffectFnAff fixture.cleanup) \fixture -> do
        user <- liftEffect $ cuid2 "snapshot-recovery"
        let
          system = user <> "macbook"
          suffixes =
            [ "_entities"
            , "_post"
            , "_models"
            , "_invertedqueries"
            , "_deltastore"
            , "_resourceversions"
            , "_pendingtransactions"
            , "_peerdelivery"
            , "_causal"
            , "_quarantinedtransactions"
            ]
          inDatabase action = runMonadPouchdb "test" "test" (PerspectivesUser user) system Nothing action
        finally (destroyUserDatabases system) do
          loadKeypair user
          inDatabase $ for_ suffixes \suffix ->
            void $ addDocument_ (system <> suffix) { _id: "marker", value: suffix } "marker"
          fromEffectFnAff $ writeTestAttachment system
          snapshotPDR system user fixture.directory
          snapshotExists fixture.directory >>= assert "A complete test snapshot should be present"
          mismatch <- try $ restoreSnapshot (system <> "-other") user fixture.directory
          assert "A mismatched snapshot identity must fail" $ isLeft mismatch
          destroyUserDatabases system
          inDatabase $ for_ suffixes \suffix -> do
            missing :: Maybe { _id :: String, value :: String } <- tryGetDocument_ (system <> suffix) "marker"
            liftAff $ equal Nothing missing
          restoreSnapshot system user fixture.directory
          inDatabase $ for_ suffixes \suffix -> do
            document :: { _id :: String, value :: String } <- getDocument_ (system <> suffix) "marker"
            liftAff $ equal suffix document.value
          attachment <- fromEffectFnAff $ readTestAttachment system
          equal "synthetic bytes" attachment
          fromEffectFnAff $ removeTestSnapshotStore fixture.directory system
          completeWithoutStore <- snapshotExists fixture.directory
          assert "A versioned snapshot with a missing store must be incomplete" $ not completeWithoutStore
          missingStore <- try $ restoreSnapshot system user fixture.directory
          assert "Restoring a versioned snapshot with a missing store must fail" $ isLeft missingStore
          snapshotPDR system user fixture.directory
          fromEffectFnAff $ makeLegacyTestSnapshot fixture.directory system
          snapshotExists fixture.directory >>= assert "Legacy test fixtures should remain readable"
          destroyUserDatabases system
          restoreSnapshot system user fixture.directory
          inDatabase do
            document :: { _id :: String, value :: String } <- getDocument_ (system <> "_entities") "marker"
            liftAff $ equal "_entities" document.value
            missing :: Maybe { _id :: String, value :: String } <- tryGetDocument_ (system <> "_pendingtransactions") "marker"
            liftAff $ equal Nothing missing
          snapshotPDR system user fixture.directory
          idbDel (user <> "_privateKey")
          failed <- try $ snapshotPDR system user fixture.directory
          assert "Missing keys must fail the capture" $ isLeft failed
          complete <- snapshotExists fixture.directory
          assert "A failed replacement must not leave the old completion marker" $ not complete
