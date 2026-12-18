-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.ModelBundle where

import Prelude

import Control.Monad.Error.Class (try)
import Data.Array (elem)
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..))
import Data.MediaType (MediaType(..))
import Data.Traversable (sequence)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object (delete, fromFoldable, insert, keys)
import Perspectives.Cuid2 (cuid2)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.ModelBundle (readModelBundle, readModelBundleAtRevision, recoverModelBundle, replaceModelAttachment, writeModelBundle)
import Perspectives.ModelBundleExport (exportModelBundle)
import Perspectives.Persistence.API (addAttachment, addDocument_, createDatabase, fromBlob, getAttachmentAtRevision, getDocument_, toFile)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.Representation.TypeIdentifiers (ContextType(..))
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable, Stable)
import Perspectives.Sidecar.StableIdMapping (emptyStableIdMapping)
import Simple.JSON (readJSON, writeJSON)
import Effect.Aff.Class (liftAff)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

foreign import inspectArchive :: Foreign -> Effect { document :: String, names :: Array String, translation :: String, binary :: Array Int, binaryType :: String }
foreign import binaryData :: Effect Foreign

main :: Effect Unit
main = runTest $ suite "Model bundles" do
  test "writes, verifies and reads a single revision; rejects incomplete and conflicting writes" do
    unique <- liftEffect $ cuid2 "model-bundle"
    runPerspectivesWithoutCouchdb unique do
      let
        database = unique <> "_models"
        document = "model.json"
        modelId = ModelUri "model://example.com#example" :: ModelUri Stable
        model = DomeinFile $ defaultDomeinFileRecord { id = modelId, _id = document, arc = "original" }
        mapping = emptyStableIdMapping { modelIdentifier = modelId }
        makeFile name text = do
          file <- toFile name "application/json" (unsafeToForeign text)
          pure $ Tuple name (Tuple (MediaType "application/json") (Just $ unsafeToForeign file))
      createDatabase database
      attachments <- liftEffect $ fromFoldable <$> sequence
        [ makeFile "stableIdMapping.json" (writeJSON mapping)
        , makeFile "storedQueries.json" "[]"
        , makeFile "modelDependencies.json" "null"
        , makeFile "translationtable.json" "{}"
        ]
      first <- writeModelBundle database document Nothing model attachments
      incomplete <- try $ writeModelBundle database document (Just first.revision) model (delete "stableIdMapping.json" attachments)
      badTranslation <- liftEffect $ toFile "translationtable.json" "application/json" (unsafeToForeign "not JSON")
      corrupt <- try $ writeModelBundle database document (Just first.revision) model $
        insert "translationtable.json" (Tuple (MediaType "application/json") (Just $ unsafeToForeign badTranslation)) attachments
      wrongMapping <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON (mapping { modelIdentifier = ModelUri "model://example.com#wrong" }))
      mismatch <- try $ writeModelBundle database document (Just first.revision) model $
        insert "stableIdMapping.json" (Tuple (MediaType "application/json") (Just $ unsafeToForeign wrongMapping)) attachments
      let
        inconsistentModel = DomeinFile $ defaultDomeinFileRecord
          { id = modelId
          , namespace = ModelUri "model://example.com#Example" :: ModelUri Readable
          , toStableContextType = EM.singleton (ContextType "model://example.com#Example$Room") (ContextType "model://example.com#example$wrong")
          }
      mismatchType <- try $ writeModelBundle database document (Just first.revision) inconsistentModel attachments
      afterIncomplete <- readModelBundle database document
      liftAff do
        assert "An incomplete bundle must be rejected" (isLeft incomplete)
        assert "Invalid translation JSON must be rejected" (isLeft corrupt)
        assert "A mapping for a different model must be rejected" (isLeft mismatch)
        assert "A mapping inconsistent with the compiled type IDs must be rejected" (isLeft mismatchType)
        equal first.revision afterIncomplete.revision
      extra <- liftEffect $ toFile "conversations.json" "application/json" (unsafeToForeign "{\"version\":1}")
      second <- replaceModelAttachment database document "conversations.json" (MediaType "application/json") (unsafeToForeign extra)
      old <- readModelBundleAtRevision database document first.revision
      conflict <- try $ writeModelBundle database document (Just first.revision) model attachments
      latest <- readModelBundle database document
      backup :: { _rev :: String, sourceRevision :: String } <- getDocument_ database (document <> ".last-known-good")
      backupModel <- getAttachmentAtRevision database (document <> ".last-known-good") backup._rev "modelBundleDocument.json"
      backupText <- liftAff $ fromBlob backupModel
      void $ addAttachment database document (Just second.revision) "translationtable.json" badTranslation (MediaType "application/json")
      damaged <- try $ readModelBundle database document
      afterDamage :: { _rev :: String } <- getDocument_ database document
      binary <- liftEffect binaryData
      binaryFile <- liftEffect $ toFile "binary.dat" "application/octet-stream" binary
      void $ addAttachment database document (Just afterDamage._rev) "binary.dat" binaryFile (MediaType "application/octet-stream")
      exportedRevision :: { _rev :: String } <- getDocument_ database document
      zip <- exportModelBundle database document
      exported <- liftEffect $ inspectArchive zip
      wrongModel <- try $ recoverModelBundle database document exportedRevision._rev (ModelUri "model://example.com#wrong") zip
      extraFile <- liftEffect $ toFile "extra.txt" "text/plain" (unsafeToForeign "newer")
      void $ addAttachment database document (Just exportedRevision._rev) "extra.txt" extraFile (MediaType "text/plain")
      newer :: { _rev :: String } <- getDocument_ database document
      staleZip <- try $ recoverModelBundle database document newer._rev modelId zip
      staleRevision <- try $ recoverModelBundle database document exportedRevision._rev modelId zip
      currentZip <- exportModelBundle database document
      recovered <- recoverModelBundle database document newer._rev modelId currentZip
      refreshedBackup :: { sourceRevision :: String } <- getDocument_ database (document <> ".last-known-good")
      liftAff do
        assert "A stale revision must conflict" (isLeft conflict)
        equal second.revision latest.revision
        equal first.revision old.revision
        equal second.revision backup.sourceRevision
        assert "Recovery contains the stored model" (backupText == writeJSON second.model)
        assert "Corrupt stored attachments must fail verification" (isLeft damaged)
        assert "Recovery rejects a different model identity" (isLeft wrongModel)
        assert "Recovery requires a ZIP of the current revision" (isLeft staleZip)
        assert "Recovery rejects a concurrent update" (isLeft staleRevision)
        equal "original" (case recovered.model of DomeinFile value -> value.arc)
        assert "Recovery removes attachments absent from the recovery copy" (not ("binary.dat" `elem` keys recovered.attachments))
        equal recovered.revision refreshedBackup.sourceRevision
        equal "not JSON" exported.translation
        equal [ 0, 255, 13, 128 ] exported.binary
        equal "application/octet-stream" exported.binaryType
        assert "Export includes the mapping even when validation fails" ("stableIdMapping.json" `elem` exported.names)
        case (readJSON exported.document :: Either _ { _id :: String, _rev :: String, arc :: String }) of
          Left e -> assert ("Exported document is invalid: " <> show e) false
          Right saved -> do
            equal document saved._id
            equal "original" saved.arc
            equal exportedRevision._rev saved._rev

  test "exports an incomplete document without inventing missing attachments" do
    unique <- liftEffect $ cuid2 "model-bundle-incomplete"
    runPerspectivesWithoutCouchdb unique do
      let database = unique <> "_models"
      createDatabase database
      void $ addDocument_ database { _id: "incomplete.json", arc: "source" } "incomplete.json"
      zip <- exportModelBundle database "incomplete.json"
      exported <- liftEffect $ inspectArchive zip
      before :: { _rev :: String } <- getDocument_ database "incomplete.json"
      missingCopy <- try $ recoverModelBundle database "incomplete.json" before._rev (ModelUri "model://example.com#example") zip
      after :: { _rev :: String } <- getDocument_ database "incomplete.json"
      liftAff do
        assert "Recovery without a recovery copy must fail" (isLeft missingCopy)
        equal before._rev after._rev
        equal [] exported.names
        case (readJSON exported.document :: Either _ { _id :: String, arc :: String }) of
          Left e -> assert ("Exported document is invalid: " <> show e) false
          Right saved -> do
            equal "incomplete.json" saved._id
            equal "source" saved.arc

  test "rejects a damaged recovery copy without replacing the current revision" do
    unique <- liftEffect $ cuid2 "model-bundle-damaged-recovery"
    runPerspectivesWithoutCouchdb unique do
      let
        database = unique <> "_models"
        document = "model.json"
        modelId = ModelUri "model://example.com#example" :: ModelUri Stable
        model = DomeinFile $ defaultDomeinFileRecord { id = modelId, _id = document }
        mapping = emptyStableIdMapping { modelIdentifier = modelId }
        makeFile name text = do
          file <- toFile name "application/json" (unsafeToForeign text)
          pure $ Tuple name (Tuple (MediaType "application/json") (Just $ unsafeToForeign file))
      createDatabase database
      attachments <- liftEffect $ fromFoldable <$> sequence
        [ makeFile "stableIdMapping.json" (writeJSON mapping)
        , makeFile "storedQueries.json" "[]"
        , makeFile "modelDependencies.json" "null"
        , makeFile "translationtable.json" "{}"
        ]
      current <- writeModelBundle database document Nothing model attachments
      backup :: { _rev :: String } <- getDocument_ database (document <> ".last-known-good")
      corrupt <- liftEffect $ toFile "storedQueries.json" "application/json" (unsafeToForeign "[ ]")
      void $ addAttachment database (document <> ".last-known-good") (Just backup._rev) "storedQueries.json" corrupt (MediaType "application/json")
      archive <- exportModelBundle database document
      failed <- try $ recoverModelBundle database document current.revision modelId archive
      latest <- readModelBundle database document
      liftAff do
        assert "A recovery attachment with a changed digest must be rejected" (isLeft failed)
        equal current.revision latest.revision
