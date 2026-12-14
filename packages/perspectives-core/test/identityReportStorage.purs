-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joop.ringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.IdentityReportStorage where

import Prelude

import Control.Monad.Error.Class (try)
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..))
import Data.MediaType (MediaType(..))
import Effect (Effect)
import Effect.Aff (error, throwError)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Foreign (unsafeToForeign)
import Perspectives.Couchdb (DeleteCouchdbDocument(..))
import Perspectives.Cuid2 (cuid2)
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.Extern.Parsing (storeIdentityReport)
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Persistence.API (addAttachment, addDocument, createDatabase, fromBlob, getAttachment, retrieveDocumentVersion, toFile)
import Perspectives.Representation.TypeIdentifiers (EnumeratedRoleType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (runMonadPerspectivesTransaction')
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.Sidecar.StableIdMapping (Stable, emptyStableIdMapping)
import Simple.JSON (readJSON, writeJSON)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest $ suite "Stored identity reports" do
  test "write only after the stored source and mapping match" do
    unique <- liftEffect $ cuid2 "identity-report-test"
    runPerspectivesWithoutCouchdb unique do
      let
        database = unique <> "_identity"
        document = "model.json"
        source = "source"
        model = DomeinFile (defaultDomeinFileRecord { _id = document, arc = "source\n" }) :: DomeinFile Stable
      createDatabase database
      rev <- addDocument database model document
      file <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON emptyStableIdMapping)
      DeleteCouchdbDocument { rev: mappingRev } <- addAttachment database document rev "stableIdMapping.json" file (MediaType "application/json")
      runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) $
        storeIdentityReport database document source Nothing emptyStableIdMapping
      reportBlob <- getAttachment database document "identityChanges.json" >>= case _ of
        Nothing -> liftAff $ throwError $ error "Identity report was not written"
        Just blob -> pure blob
      reportText <- liftAff $ fromBlob reportBlob
      case readJSON reportText of
        Left err -> liftAff $ throwError $ error (show err)
        Right (report :: { source :: String, revision :: String, baselineAvailable :: Boolean }) -> liftAff do
          equal source report.source
          equal (Just report.revision) mappingRev
          assert "A first compilation has no comparison" (not report.baselineAvailable)
      before <- retrieveDocumentVersion database document
      failed <- try $ runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) $
        storeIdentityReport database document "different source" Nothing emptyStableIdMapping
      after <- retrieveDocumentVersion database document
      liftAff do
        assert "Mismatched source is rejected" (isLeft failed)
        equal before after
