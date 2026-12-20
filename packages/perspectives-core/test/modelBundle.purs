-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.ModelBundle where

import Prelude

import Control.Monad.Error.Class (try)
import Data.Array (any, elem)
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..))
import Data.MediaType (MediaType(..))
import Data.Traversable (sequence)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (error, throwError)
import Effect.Class (liftEffect)
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object (delete, fromFoldable, insert, keys, lookup, singleton)
import Perspectives.Cuid2 (cuid2)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.Extern.Parsing (uploadToRepository_)
import Perspectives.ModelBundle (readModelBundle, readModelBundleAtRevision, recoverModelBundle, replaceModelAttachment, writeModelBundle)
import Perspectives.ModelBundleExport (exportModelBundle)
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Persistence.API (addAttachment, addDocument_, createDatabase, fromBlob, getAttachmentAtRevision, getDocument_, toFile, withDatabaseConnector)
import Perspectives.Persistence.Types (PouchdbDatabase, withTransactionOwnership)
import Perspectives.PerspectivesState (transactionFlag)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.RunMonadPerspectivesTransaction (runMonadPerspectivesTransaction')
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable, Stable)
import Perspectives.Sidecar.IdentityChanges (IdentityReport, bundledRevision)
import Perspectives.Sidecar.StableIdMapping (emptyStableIdMapping)
import Simple.JSON (readJSON, writeJSON)
import Effect.Aff.Class (liftAff)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

foreign import inspectArchive :: Foreign -> Effect { document :: String, names :: Array String, translation :: String, binary :: Array Int, binaryType :: String }
foreign import binaryData :: Effect Foreign
foreign import countBundleOperations :: PouchdbDatabase -> String -> Effect (Effect { modelGets :: Int, modelAttachments :: Int, modelPuts :: Int, recoveryPuts :: Int })
foreign import changeModelBeforeSecondRead :: PouchdbDatabase -> String -> Effect Unit
foreign import failNextModelReadback :: PouchdbDatabase -> String -> Effect Unit

main :: Effect Unit
main = runTest $ suite "Model bundles" do
  test "publishes the identity report in the same model write" do
    unique <- liftEffect $ cuid2 "model-bundle-report"
    runPerspectivesWithoutCouchdb unique do
      let
        database = unique <> "_models"
        document = "model.json"
        split = { repositoryUrl: database, documentName: document }
        modelId = ModelUri "model://example.com#example" :: ModelUri Stable
        model source = DomeinFile $ defaultDomeinFileRecord { id = modelId, _id = document, arc = source <> "\n", modelDependencies = Just [] }
        name = "model://example.com#Example"
        mapping = emptyStableIdMapping
          { modelIdentifier = modelId
          , contextKeys = singleton name { fqn: name, declaringContextFqn: "", aspects: [], roles: [], properties: [] }
          , contextCuids = singleton name "example"
          }
        publish revision source baseline = runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) $
          uploadToRepository_ split revision (model source) [] mapping source baseline Nothing Nothing
        reportFrom bundle = case lookup "identityChanges.json" bundle.attachments of
          Just (Tuple _ (Just blob)) -> do
            text <- liftAff $ fromBlob blob
            case readJSON text of
              Left problem -> liftAff $ throwError $ error (show problem)
              Right report -> pure (report :: IdentityReport)
          _ -> liftAff $ throwError $ error "Missing identity report"
      createDatabase database
      databaseHandle <- withDatabaseConnector database pure
      counts <- liftEffect $ countBundleOperations databaseHandle document
      publish Nothing "first" Nothing
      first <- readModelBundle database document
      firstReport <- reportFrom first
      firstCounts <- liftEffect counts
      liftAff do
        equal 1 firstCounts.modelPuts
        equal 1 firstCounts.recoveryPuts
        equal "first" firstReport.source
        equal bundledRevision firstReport.revision
        assert "First publication has no baseline" (not firstReport.baselineAvailable)
      publish (Just first.revision) "second" (Just mapping)
      second <- readModelBundle database document
      secondReport <- reportFrom second
      secondCounts <- liftEffect counts
      liftAff do
        equal 2 secondCounts.modelPuts
        equal 3 secondCounts.recoveryPuts
        equal "second" secondReport.source
        equal bundledRevision secondReport.revision
        assert "The actual compilation baseline is reported" secondReport.baselineAvailable
        assert "The report compares the supplied baseline" (any (\change -> change.result == "unchanged") secondReport.changes)
        assert "A new report has a new identifier" (firstReport.id /= secondReport.id)
        equal (writeJSON mapping) (writeJSON second.mapping)
        equal "second\n" (case second.model of DomeinFile value -> value.arc)
      stale <- try $ publish (Just first.revision) "stale" (Just mapping)
      mismatch <- try $ runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) $
        uploadToRepository_ split (Just second.revision) (model "different") [] mapping "second" (Just mapping) Nothing Nothing
      latest <- readModelBundle database document
      afterConflict :: { sourceRevision :: String } <- getDocument_ database (document <> ".last-known-good")
      liftAff do
        assert "A stale publication must fail" (isLeft stale)
        assert "A report source that differs from the compiled model must fail" (isLeft mismatch)
        equal second.revision latest.revision
        equal second.revision afterConflict.sourceRevision
      liftEffect $ failNextModelReadback databaseHandle document
      failedReadback <- try $ publish (Just second.revision) "third" (Just mapping)
      afterFailure <- readModelBundle database document
      thirdReport <- reportFrom afterFailure
      afterReadbackFailure :: { sourceRevision :: String } <- getDocument_ database (document <> ".last-known-good")
      liftAff do
        assert "A failed publication readback must propagate" (isLeft failedReadback)
        equal "third" thirdReport.source
        equal second.revision afterReadbackFailure.sourceRevision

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

  test "reuses verified revisions within a transaction and skips unchanged attachments" do
    unique <- liftEffect $ cuid2 "model-bundle-reuse"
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
      first <- writeModelBundle database document Nothing model attachments
      databaseHandle <- withDatabaseConnector database pure
      counts <- liftEffect $ countBundleOperations databaseHandle document
      flag <- transactionFlag
      second <- withTransactionOwnership flag do
        void $ readModelBundleAtRevision database document first.revision
        void $ readModelBundleAtRevision database document first.revision
        initial <- liftEffect counts
        liftAff do
          equal 1 initial.modelGets
          equal 4 initial.modelAttachments
        same <- liftEffect $ toFile "translationtable.json" "application/json" (unsafeToForeign "{}")
        noChange <- replaceModelAttachment database document "translationtable.json" (MediaType "application/json") (unsafeToForeign same)
        afterNoChange <- liftEffect counts
        liftAff do
          equal first.revision noChange.revision
          equal 0 afterNoChange.modelPuts
          equal 0 afterNoChange.recoveryPuts
          equal 4 afterNoChange.modelAttachments
        extra <- liftEffect $ toFile "conversations.json" "application/json" (unsafeToForeign "{}")
        changed <- replaceModelAttachment database document "conversations.json" (MediaType "application/json") (unsafeToForeign extra)
        afterChange <- liftEffect counts
        liftAff do
          assert "A changed attachment must create a new revision" (changed.revision /= first.revision)
          equal 1 afterChange.modelPuts
          equal 2 afterChange.recoveryPuts
          equal 9 afterChange.modelAttachments
        void $ readModelBundleAtRevision database document changed.revision
        afterCachedRead <- liftEffect counts
        liftAff $ equal afterChange.modelAttachments afterCachedRead.modelAttachments
        retagged <- replaceModelAttachment database document "conversations.json" (MediaType "text/plain") (unsafeToForeign extra)
        afterRetag <- liftEffect counts
        liftAff do
          assert "A changed content type must create a new revision" (retagged.revision /= changed.revision)
          equal 2 afterRetag.modelPuts
          equal 4 afterRetag.recoveryPuts
          equal 14 afterRetag.modelAttachments
        newBody <- liftEffect $ toFile "conversations.json" "text/plain" (unsafeToForeign "{\"changed\":true}")
        rewritten <- replaceModelAttachment database document "conversations.json" (MediaType "text/plain") (unsafeToForeign newBody)
        afterRewrite <- liftEffect counts
        liftAff do
          assert "Changed bytes must create a new revision" (rewritten.revision /= retagged.revision)
          equal 3 afterRewrite.modelPuts
          equal 6 afterRewrite.recoveryPuts
          equal 19 afterRewrite.modelAttachments
        pure rewritten
      beforeOutside <- liftEffect counts
      void $ readModelBundle database document
      outside <- liftEffect counts
      liftAff do
        equal (beforeOutside.modelGets + 1) outside.modelGets
        equal 24 outside.modelAttachments
      newer <- withTransactionOwnership flag do
        void $ readModelBundleAtRevision database document second.revision
        extra <- liftEffect $ toFile "later.txt" "text/plain" (unsafeToForeign "later")
        void $ addAttachment database document (Just second.revision) "later.txt" extra (MediaType "text/plain")
        current <- readModelBundle database document
        old <- readModelBundleAtRevision database document second.revision
        liftAff do
          assert "Current reads must discover a new revision" (current.revision /= second.revision)
          assert "The new revision must contain the new attachment" ("later.txt" `elem` keys current.attachments)
          assert "The cached old revision must remain distinct" (not ("later.txt" `elem` keys old.attachments))
        pure current
      liftEffect $ changeModelBeforeSecondRead databaseHandle document
      same <- liftEffect $ toFile "translationtable.json" "application/json" (unsafeToForeign "{}")
      raced <- try $ replaceModelAttachment database document "translationtable.json" (MediaType "application/json") (unsafeToForeign same)
      latest :: { _rev :: String } <- getDocument_ database document
      backup :: { sourceRevision :: String } <- getDocument_ database (document <> ".last-known-good")
      liftAff do
        assert "An unchanged attachment must not hide a concurrent update" (isLeft raced)
        assert "The concurrent update must remain in place" (latest._rev /= newer.revision)
        equal second.revision backup.sourceRevision
      liftEffect $ failNextModelReadback databaseHandle document
      withTransactionOwnership flag do
        replacement <- liftEffect $ toFile "conversations.json" "text/plain" (unsafeToForeign "{\"changed\":false}")
        failed <- try $ replaceModelAttachment database document "conversations.json" (MediaType "text/plain") (unsafeToForeign replacement)
        afterFailure <- liftEffect counts
        current <- readModelBundle database document
        afterRetry <- liftEffect counts
        backupAfterFailure :: { sourceRevision :: String } <- getDocument_ database (document <> ".last-known-good")
        liftAff do
          assert "A failed post-write readback must propagate" (isLeft failed)
          assert "The write may have succeeded before readback failed" (current.revision /= latest._rev)
          equal latest._rev backupAfterFailure.sourceRevision
          equal (afterFailure.modelAttachments + 6) afterRetry.modelAttachments
