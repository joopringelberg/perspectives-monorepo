-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.PublicModelFixtures where

import Prelude

import Control.Promise (Promise, toAffE)
import Control.Monad.Error.Class (throwError)
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (Foreign)
import Perspectives.Cuid2 (cuid2)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.ModelBundle (readModelBundle)
import Perspectives.Persistence.API (createDatabase, getDocumentAtRevision, getDocument_, withDatabaseConnector)
import Perspectives.Persistence.Types (PouchdbDatabase)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Test.Unit (suite, test)
import Test.Unit.Main (runTest)

foreign import readFixtures :: Effect (Array { id :: String, document :: Foreign })
foreign import readManifestFixtures :: Effect (Array { id :: String, revision :: String })
foreign import putFixture :: PouchdbDatabase -> Foreign -> Effect (Promise Unit)
foreign import fixtureDatabase :: Effect String
foreign import fixtureManifestDatabase :: Effect String

main :: Effect Unit
main = runTest $ suite "Captured public model bundles" do
  test "decode and validate all captured models with the runtime" do
    fixtures <- liftEffect readFixtures
    unique <- liftEffect $ cuid2 "public-model-fixtures"
    remoteDatabase <- liftEffect fixtureDatabase
    manifestDatabase <- liftEffect fixtureManifestDatabase
    manifests <- liftEffect readManifestFixtures
    runPerspectivesWithoutCouchdb unique do
      let database = if remoteDatabase == "" then unique <> "_models" else remoteDatabase
      when (remoteDatabase == "") do
        createDatabase database
        connector <- withDatabaseConnector database pure
        for_ fixtures \fixture ->
          liftAff $ toAffE $ putFixture connector fixture.document
      for_ fixtures \fixture -> do
        void $ readModelBundle database fixture.id
      when (remoteDatabase /= "") do
        when (manifestDatabase == "")
          $ throwError
          $ error "MYCONTEXTS_PUBLIC_MANIFEST_DATABASE must be set for remote validation"
        for_ manifests \manifest -> do
          PerspectRol _ <- getDocument_ manifestDatabase manifest.id
          PerspectRol _ <- getDocumentAtRevision manifestDatabase manifest.id manifest.revision
          pure unit
