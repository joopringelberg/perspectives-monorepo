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

-- | This module defines External Core functions for model://perspectives.domains#Couchdb.

module Perspectives.Extern.Parsing where

import Prelude

import Control.Monad (unless)
import Control.Monad.Error.Class (catchError, throwError, try)
import Control.Monad.State (StateT, execStateT, get, put)
import Control.Monad.Trans.Class (lift)
import Data.Array (elem, head)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.MediaType (MediaType(..))
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Decacheable (decache)
import Effect.Aff (error, message)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object (Object, delete, empty, filterKeys, fromFoldable, insert, isEmpty, lookup, singleton, union)
import Main.RecompileBasicModels (UninterpretedDomeinFile(..), recompileModelsAtUrl)
import Partial.Unsafe (unsafePartial)
import Perspectives.Assignment.Update (saveFile)
import Perspectives.CoreTypes (type (~~>), MonadPerspectives, MonadPerspectivesQuery, MonadPerspectivesTransaction, TranslationTable(..), mkLibEffect1, mkLibEffect2, mkLibEffect3, mkLibFunc1, mkLibFunc2, mkLibFunc3, (##>), (##>>))
import Perspectives.Couchdb (DeleteCouchdbDocument(..), DocWithAttachmentInfo)
import Perspectives.Couchdb.Revision (Revision_, changeRevision)
import Perspectives.Cuid2 (cuid2)
import Perspectives.DependencyTracking.Array.Trans (ArrayT(..))
import Perspectives.DomeinCache (AttachmentFiles, lookupStableModelUri_)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Error.Boundaries (handleExternalFunctionError, handleExternalStatementError)
import Perspectives.Error.Pretty (renderMultiplePerspectivesErrors, renderPerspectivesError)
import Perspectives.ErrorLogging (logPerspectivesError, warnModeller, warnModellerWithError)
import Perspectives.Extern.Couchdb (createVersionedModelManifestDependency, retrieveModelFromLocalStore, updateModel)
import Perspectives.Extern.Files (getPFileTextValue)
import Perspectives.Instances.Values (parsePerspectivesFile)
import Perspectives.External.HiddenFunctionCache (HiddenFunctionDescription)
import Perspectives.Identifiers (ModelUriString, isModelUri, modelUri2LocalName, modelUri2ModelUrl, modelUriVersion, typeUri2couchdbFilename, unversionedModelUri)
import Perspectives.Instances.ObjectGetters (context)
import Perspectives.InvertedQuery.Storable (StoredQueries)
import Perspectives.ModelDependencies (modelURIReadable, sysUser, versionedModelManifestModelCuid, versionedModelManifestPublished) as MD
import Perspectives.ModelBundle (ModelBundle, readModelBundle, readModelBundleAtRevision, recoverModelBundle, replaceModelAttachment, writeModelBundle)
import Perspectives.ModelBundleExport (exportModelBundle)
import Perspectives.ModelTranslation (augmentModelTranslation, emptyTranslationTable, generateFirstTranslation, generateTranslationTable, parseTranslation_pass1, parseTranslation_pass2, writeReadableTranslationYaml, writeTranslationYaml) as MT
import Perspectives.ModelTranslation.Representation (ModelTranslation(..))
import Perspectives.Parsing.Arc.PhaseTwoDefs (withStableDomeinFile)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (addAttachment, addDocument, deleteDocument, fromBlob, getAttachment, getDocument_, retrieveDocumentVersion, toFile, tryGetDocument_)
import Perspectives.Persistent (entitiesDatabaseName, modelDatabaseName)
import Perspectives.PerspectivesState (addWarning, getModelUris, getWarnings, modelsDatabaseName, resetWarnings, setModelUri, setModelUris, setWarnings)
import Perspectives.Query.UnsafeCompiler (getPropertyValues)
import Perspectives.Representation.Class.Cacheable (cacheEntity, tryReadEntiteitFromCache)
import Perspectives.Representation.InstanceIdentifiers (RoleInstance, Value(..))
import Perspectives.ResourceIdentifiers (resourceIdentifier2WriteDocLocator)
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (runEmbeddedTransaction)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sidecar.StableIdMapping (ModelUri(..), StableIdMapping, loadStableMapping, loadStableMapping_, Stable) as Sidecar
import Perspectives.Sidecar.IdentityChanges (identityReport)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.TCP.Configuration (buildTCPConfiguration) as TCP
import Perspectives.TypePersistence.LoadArc (loadAndCompileArcFile_, loadAndCompileArcFileWithBaseline_, normalizeTrailingWhitespace)
import Perspectives.Warning (PerspectivesWarning(..))
import Simple.JSON (readJSON, readJSON_, writeJSON)
import Unsafe.Coerce (unsafeCoerce)

-- | Read the .arc file, parse it and try to compile it. Does neither cache nor store.
-- | However, will load, cache and store dependencies of the model.
-- | The ModelUriString should be versioned.
-- | Warnings are returned as a result value; they are not sent to the client.
parseAndCompileArc :: Array ModelUriString -> Array ArcSource -> Array ModelUriString -> (RoleInstance ~~> Value)
parseAndCompileArc modelUri_ arcSource_ basedOnVersion_ versionedModelManifest =
  try
    ( case head modelUri_, head arcSource_, head basedOnVersion_ of
        Nothing, _, _ -> pure $ Value "No model name given!"
        _, Nothing, _ -> pure $ Value "No arc source given!"
        Just modelUri, Just arcSource, mbasedOnVersion -> catchError
          do
            previousWarnings <- lift $ lift $ getWarnings
            lift $ lift $ resetWarnings
            Value modelCuid <- getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelManifestModelCuid) versionedModelManifest
            Value modelUriReadable <- getPropertyValues (CP $ CalculatedPropertyType MD.modelURIReadable) versionedModelManifest
            r <- lift $ lift $ runEmbeddedTransaction true (ENR $ EnumeratedRoleType MD.sysUser)
              (loadAndCompileArcFile_ (Sidecar.ModelUri modelUri) arcSource false modelCuid modelUriReadable mbasedOnVersion)
            case r of
              Left errs -> ArrayT do
                rendered <- lift $ traverse renderPerspectivesError errs
                pure (Value <$> rendered)
              -- Als er meldingen zijn, geef die dan terug.
              Right _ -> do
                warnings <- lift $ lift $ getWarnings
                lift $ lift $ setWarnings (warnings <> previousWarnings)
                -- Can we send the warnings back here through the other communication channel?
                pure $ Value "OK"
          \e -> ArrayT $ pure [ Value (show e) ]
    )
    >>= handleExternalFunctionError "model://perspectives.domains#Parsing$ParseAndCompileArc"

-- | Parse and compile the Arc file, saves in cache. Warnings are sent to the client.
applyImmediately :: Array ModelUriString -> Array ArcSource -> Array ModelUriString -> RoleInstance -> MonadPerspectivesTransaction Unit
applyImmediately modelUri_ arcSource_ basedOnVersion_ versionedModelManifest =
  try
    ( case head modelUri_, head arcSource_, head basedOnVersion_ of
        Nothing, _, _ -> lift $ addWarning { message: "Parsing$ApplyImmediately: no model name given!", error: "", externalRoleId: "", contextName: "" }
        _, Nothing, _ -> lift $ addWarning { message: "Parsing$ApplyImmediately: no arc source given!", error: "", externalRoleId: "", contextName: "" }
        Just modelUri, Just arcSource, mbasedOnVersion -> catchError
          do
            mmodelCuid <- lift (versionedModelManifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelManifestModelCuid))
            mmodelUriReadable <- lift (versionedModelManifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.modelURIReadable))
            case mmodelCuid, mmodelUriReadable of
              Nothing, _ -> lift $ addWarning { message: "Parsing$ApplyImmediately: no model CUID given!", error: "", externalRoleId: "", contextName: "" }
              _, Nothing -> lift $ addWarning { message: "Parsing$ApplyImmediately: no model URI Readable given!", error: "", externalRoleId: "", contextName: "" }
              Just (Value modelCuid), Just (Value modelUriReadable) -> do
                r <- lift $ runEmbeddedTransaction true (ENR $ EnumeratedRoleType MD.sysUser)
                  (loadAndCompileArcFile_ (Sidecar.ModelUri modelUri) arcSource true modelCuid modelUriReadable mbasedOnVersion)
                case r of
                  Left errs -> do
                    rendered <- lift $ renderMultiplePerspectivesErrors errs
                    lift $ addWarning ({ message: "Error in Parsing$ApplyImmediately.", error: rendered, externalRoleId: "", contextName: "" })
                  Right _ -> pure unit
          \e -> lift $ addWarning ({ message: "Error in Parsing$ApplyImmediately.", error: show e, externalRoleId: "", contextName: "" })
    )
    >>= handleExternalStatementError "model://perspectives.domains#Parsing$ApplyImmediately"

type ArcSource = String
type Url = String

exportRepositoryBundle :: Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
exportRepositoryBundle modelUris manifest = case head modelUris of
  Nothing -> throwError $ error "A versioned model URI is required to export a repository bundle."
  Just modelUri -> do
    unless (isModelUri modelUri) $ throwError $ error "Invalid model URI for repository bundle export."
    case modelUriVersion modelUri of
      Nothing -> throwError $ error "A versioned model URI is required to export a repository bundle."
      Just _ -> pure unit
    let { repositoryUrl, documentName } = unsafePartial modelUri2ModelUrl modelUri
    archive <- lift $ exportModelBundle repositoryUrl documentName
    property <- lift repositoryBundleProperty
    void $ saveFile manifest property archive "application/zip" (Just $ documentName <> ".zip")

repositoryBundleProperty :: MonadPerspectives EnumeratedPropertyType
repositoryBundleProperty = do
  let readableProperty = EnumeratedPropertyType "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$RepositoryBundle"
  property <- toStable readableProperty
  when (property == readableProperty) $ throwError $ error "Cannot resolve the RepositoryBundle property."
  pure property

recoverRepositoryBundle :: Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
recoverRepositoryBundle modelUris manifest = case head modelUris of
  Nothing -> throwError $ error "A versioned model URI is required to recover a repository bundle."
  Just modelUri -> do
    unless (isModelUri modelUri) $ throwError $ error "Invalid model URI for repository bundle recovery."
    case modelUriVersion modelUri of
      Nothing -> throwError $ error "A versioned model URI is required to recover a repository bundle."
      Just _ -> pure unit
    published <- lift (manifest ##> getPropertyValues (ENP $ EnumeratedPropertyType MD.versionedModelManifestPublished))
    when (published == Just (Value "true")) $ throwError $ error "Cannot recover a published model release."
    let { repositoryUrl, documentName } = unsafePartial modelUri2ModelUrl modelUri
    revision <- lift (retrieveDocumentVersion repositoryUrl documentName) >>= case _ of
      Nothing -> throwError $ error "Cannot recover without first exporting the current Repository model."
      Just value -> pure value
    property <- lift repositoryBundleProperty
    fileValue <- lift (manifest ##> getPropertyValues (ENP property)) >>= case _ of
      Nothing -> throwError $ error "Export the current Repository bundle before recovery."
      Just (Value value) -> pure value
    file <- case parsePerspectivesFile fileValue of
      Left err -> throwError $ error ("Invalid Repository bundle file: " <> show err)
      Right value -> pure value
    database <- case file.database of
      Nothing -> lift entitiesDatabaseName
      Just value -> pure value
    archive <- lift (getAttachment database file.roleFileName (typeUri2couchdbFilename $ unwrap file.propertyType)) >>= case _ of
      Nothing -> throwError $ error "The prepared Repository bundle ZIP is missing."
      Just value -> pure value
    void $ lift $ recoverModelBundle repositoryUrl documentName revision (Sidecar.ModelUri $ unversionedModelUri modelUri) archive

-- | Parse and compile the Arc file. Upload to the repository. Does neither cache, nor stores it in the local collection of DomeinFiles.
-- | If the file is not valid, nothing happens.
-- | The ModelUriString should be versioned (e.g. model://perspectives.domains#System@1.0).
uploadToRepository
  :: Array ModelUriString
  -> Array ArcSource
  -> Array ModelUriString
  -> RoleInstance
  -> MonadPerspectivesTransaction Unit
uploadToRepository modelUri_ arcSource_ basedOnVersion_ versionedModelManifest =
  try
    ( case head modelUri_, head arcSource_, head basedOnVersion_ of
        Just modelUri, Just arcSource, mbasedOnVersion -> do
          let split = unsafePartial modelUri2ModelUrl modelUri
          isPublished <- lift (versionedModelManifest ##> getPropertyValues (ENP $ EnumeratedPropertyType MD.versionedModelManifestPublished))
          if isPublished == Just (Value "true") then do
            lift $ warnModeller (RefusingToOverwritePublishedModelRelease split.documentName)
            throwError $ error ("Refusing to overwrite published model release " <> split.documentName <> ". Publish a new version instead.")
          else do
            mmodelCuid <- lift (versionedModelManifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelManifestModelCuid))
            mmodelUriReadable <- lift (versionedModelManifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.modelURIReadable))
            case mmodelCuid, mmodelUriReadable of
              Nothing, _ -> throwError $ error "Parsing$UploadToRepository: no model CUID given"
              _, Nothing -> throwError $ error "Parsing$UploadToRepository: no readable model URI given"
              Just (Value modelCuid), Just (Value modelUriReadable) -> do
                -- Capture the document revision before loading its sidecar and
                -- compiling. The eventual document write must use this exact
                -- revision so a concurrent baseline replacement cannot win.
                expectedRevision <- lift $ retrieveDocumentVersion split.repositoryUrl split.documentName
                Tuple baseline r <- loadAndCompileArcFileWithBaseline_ ((Sidecar.ModelUri modelUri) :: Sidecar.ModelUri Sidecar.Stable) arcSource false modelCuid modelUriReadable mbasedOnVersion
                case r of
                  Left m -> do
                    rendered <- lift $ renderMultiplePerspectivesErrors m
                    throwError $ error ("uploadToRepository: " <> rendered)
                  -- Here we will have a tuple of the DomeinFile and an instance of StoredQueries plus the updated mapping.
                  Right (Tuple df@(DomeinFile { id, namespace }) (Tuple invertedQueries mapping')) -> do
                    void $ uploadToRepository_ split expectedRevision df invertedQueries mapping' mbasedOnVersion (Just versionedModelManifest)
                    storeRepositoryIdentityReport split.repositoryUrl split.documentName arcSource baseline mapping'
        _, _, _ -> throwError $ error "uploadToRepository lacks arguments"
    )
    >>= case _ of
      Left e -> throwError e
      Right result -> pure result

type URL = String

-- | As uploadToRepository, but provide the DomeinFile as argument.
-- | The attachments that follow from compilation (stored queries, stable id mapping, model dependencies) are replaced.
-- | Other attachments are handled as follows:
-- |   * when the DomeinFile already exists in the repository (a new build of the same version), its other
-- |     attachments (such as translationtable.json and conversations.json) are preserved;
-- |   * when the version has no translation table with entries (a new version, or one whose table was emptied),
-- |     the table is copied from the version this version is based on (if given and available),
-- |     so that existing translations carry over (they are keyed by Stable identifiers, which are shared across versions);
-- |   * otherwise, an empty translation table is attached.
-- | Writing the document itself removes all its attachments, so they are read before the document is written.
uploadToRepository_ :: { repositoryUrl :: String, documentName :: String } -> Maybe String -> DomeinFile Sidecar.Stable -> StoredQueries -> Sidecar.StableIdMapping -> Maybe ModelUriString -> Maybe RoleInstance -> MonadPerspectivesTransaction Unit
uploadToRepository_ splitName expectedRevision (DomeinFile df) invertedQueries mapping mbasedOnVersion versionedModelManifest = do
  let mVersion = expectedRevision
  retained <- lift case mVersion of
    Just revision -> _.attachments <$> readModelBundleAtRevision splitName.repositoryUrl splitName.documentName revision
    Nothing -> pure empty
  -- A version without translations (new, or emptied by an earlier upload) starts from the translations of the version it is based on.
  hasTranslations <- lift $ hasTranslationTable retained
  seeded <- lift
    if hasTranslations then pure empty
    else maybe (pure empty) seededAttachments mbasedOnVersion
  regenerated <- lift regeneratedAttachments
  defaults <- lift defaultAttachments
  let attachments = combineUploadAttachments { regenerated, retained: seeded `union` retained, defaults }
  -- The _id of df will be a versionless identifier. If we don't set it to the versioned name, the document
  -- will be stored under the versionless name.
  void $ lift $ writeModelBundle splitName.repositoryUrl splitName.documentName mVersion (DomeinFile df) attachments
  case versionedModelManifest, df.modelDependencies of
    Just manifestExternal, Just dependencies -> do
      manifestContext <- lift (manifestExternal ##>> context)
      for_ dependencies $ createVersionedModelManifestDependency manifestContext
    _, _ -> pure unit

  where
  -- Attachments built from the mapping, the inverted queries and the model dependencies that result from compilation.
  regeneratedAttachments :: MonadPerspectives AttachmentFiles
  regeneratedAttachments = do
    dependenciesFile <- liftEffect $ toFile "modelDependencies.json" "application/json" (unsafeToForeign $ writeJSON df.modelDependencies)
    mappingFile <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON mapping)
    queryFile <- liftEffect $ toFile "storedQueries.json" "application/json" (unsafeToForeign $ writeJSON invertedQueries)
    pure $ fromFoldable
      [ Tuple "modelDependencies.json" (Tuple (MediaType "application/json") (Just $ unsafeCoerce dependenciesFile))
      , Tuple "stableIdMapping.json" (Tuple (MediaType "application/json") (Just $ unsafeCoerce mappingFile))
      , Tuple "storedQueries.json" (Tuple (MediaType "application/json") (Just $ unsafeCoerce queryFile))
      ]

  -- An empty translation table, used when there is no table to preserve or to seed from.
  defaultAttachments :: MonadPerspectives AttachmentFiles
  defaultAttachments = do
    translationsFile <- liftEffect $ toFile translationTableAttachment "application/json" (unsafeToForeign $ writeJSON MT.emptyTranslationTable)
    pure $ singleton translationTableAttachment (Tuple (MediaType "application/json") (Just $ unsafeCoerce translationsFile))

  -- The base version must be verified before any of its attachments are reused.
  seededAttachments :: ModelUriString -> MonadPerspectives AttachmentFiles
  seededAttachments basedOnVersion = do
    let { repositoryUrl, documentName } = unsafePartial modelUri2ModelUrl basedOnVersion
    bundle <- readModelBundle repositoryUrl documentName
    case lookup translationTableAttachment bundle.attachments of
      Nothing -> throwError $ error ("Base model is missing its translation table: " <> basedOnVersion)
      Just table -> pure $ singleton translationTableAttachment table

-- | True if the attachments hold a translation table with at least one entry.
hasTranslationTable :: AttachmentFiles -> MonadPerspectives Boolean
hasTranslationTable attachments = case lookup translationTableAttachment attachments of
  Just (Tuple _ (Just blob)) -> do
    text <- liftAff $ fromBlob blob
    pure case readJSON text of
      Right (TranslationTable table) -> not $ isEmpty table
      Left _ -> false
  _ -> pure false

-- | Only the attachment stubs of a document; all other members are ignored when reading.
type AttachmentStubs = { _attachments :: Maybe (Object { content_type :: String }) }

translationTableAttachment :: String
translationTableAttachment = "translationtable.json"

-- | Attachments that are recomputed whenever a model is compiled; their previous versions must not be preserved.
isRegeneratedAttachment :: String -> Boolean
isRegeneratedAttachment = flip elem [ "storedQueries.json", "stableIdMapping.json", "modelDependencies.json", "identityChanges.json" ]

-- A report is attached only after the compiled model and its mapping have been stored.
storeIdentityReport :: String -> String -> String -> Maybe Sidecar.StableIdMapping -> Sidecar.StableIdMapping -> MonadPerspectivesTransaction Unit
storeIdentityReport database document source baseline mapping = do
  revision <- lift $ retrieveDocumentVersion database document
  storedRevision <- case revision of
    Nothing -> throwError $ error "Cannot store identity report: compiled model is missing."
    Just rev -> pure rev
  stored :: { arc :: String } <- lift $ getDocument_ database document
  storedMapping <- lift $ Sidecar.loadStableMapping_ database document
  unless (stored.arc == normalizeTrailingWhitespace source && (writeJSON <$> storedMapping) == Just (writeJSON mapping))
    $ throwError
    $ error "Cannot store identity report: the compiled model or mapping changed during storage."
  reportId <- liftEffect $ cuid2 "identity-report"
  file <- liftEffect $ toFile "identityChanges.json" "application/json" (unsafeToForeign $ writeJSON (identityReport reportId storedRevision source baseline mapping))
  void $ lift $ addAttachment database document revision "identityChanges.json" file (MediaType "application/json")

storeRepositoryIdentityReport :: String -> String -> String -> Maybe Sidecar.StableIdMapping -> Sidecar.StableIdMapping -> MonadPerspectivesTransaction Unit
storeRepositoryIdentityReport database document source baseline mapping = do
  bundle <- lift $ readModelBundle database document
  unless ((unwrap bundle.model).arc == normalizeTrailingWhitespace source && writeJSON bundle.mapping == writeJSON mapping)
    $ throwError
    $ error "Cannot store identity report: the compiled model or mapping changed during storage."
  reportId <- liftEffect $ cuid2 "identity-report"
  file <- liftEffect $ toFile "identityChanges.json" "application/json" (unsafeToForeign $ writeJSON (identityReport reportId bundle.revision source baseline mapping))
  let attachments = insert "identityChanges.json" (Tuple (MediaType "application/json") (Just $ unsafeCoerce file)) bundle.attachments
  void $ lift $ writeModelBundle database document (Just bundle.revision) bundle.model attachments

-- | The attachments to upload with a compiled model. The results of compilation take precedence over
-- | retained (or seeded) attachments, which in turn take precedence over the defaults.
combineUploadAttachments :: { regenerated :: AttachmentFiles, retained :: AttachmentFiles, defaults :: AttachmentFiles } -> AttachmentFiles
combineUploadAttachments { regenerated, retained, defaults } = regenerated `union` (filterKeys (not <<< isRegeneratedAttachment) retained `union` defaults)

-- | Remove the DomeinFile from the repository.
-- | ModelUriString should be versioned (e.g. model://perspectives.domains#System@1.0).
removeFromRepository
  :: Array ModelUriString
  -> RoleInstance
  -> MonadPerspectivesTransaction Unit
removeFromRepository modelUris _ =
  try
    ( case head modelUris of
        Just modelUri ->
          if isModelUri modelUri then void $ lift $ removeFromRepository_ (unsafePartial modelUri2ModelUrl modelUri)
          else logPerspectivesError $ DomeinFileErrorBoundary "RemoveFromRepository" ("This modelURI is not well-formed: " <> modelUri)
        _ -> logPerspectivesError $ Custom ("removeFromRepository lacks the ModelURI argument.")
    )
    >>= handleExternalStatementError "model://perspectives.domains#Parsing$RemoveFromRepository"

  where
  removeFromRepository_ :: { repositoryUrl :: String, documentName :: String } -> MonadPerspectives Boolean
  removeFromRepository_ splitName = deleteDocument splitName.repositoryUrl splitName.documentName Nothing

-- | Parse and compile all models found at the URL, e.g. https://perspectives.domains/models_perspectives_domains
compileRepositoryModels
  :: Array Url
  -> Array Url
  -> RoleInstance
  -> MonadPerspectivesTransaction Unit
compileRepositoryModels modelsurl_ manifestsurl_ _ =
  try
    ( case head modelsurl_, head manifestsurl_ of
        Just modelsurl, Just manifestsurl -> recompileModelsAtUrl modelsurl manifestsurl
        _, _ -> logPerspectivesError $ Custom ("compileRepositoryModels lacks arguments")
    )
    >>= handleExternalStatementError "model://perspectives.domains#Parsing$CompileRepositoryModels"

-------------------------------------------------------------------------------
---- PARSE AND STORE LOCALLY ONLY
------------------------------------------------------------------------------- 
-- | Parse and compile the Arc file. Store in the local model database. Does not cache.
-- | If the file is not valid, nothing happens.
-- | The ModelUriString should be versioned (e.g. model://perspectives.domains#System@1.0).
-- | Attachments are taken from the local model database, 
-- | where the StoredQueries that result from model compilation overwrite those from the local store. 
-- | The translation is that of the Repository, though.
storeModelLocally_
  :: Array ModelUriString
  -> Array ArcSource
  -> Array ModelUriString
  -> RoleInstance
  -> MonadPerspectivesTransaction Unit
storeModelLocally_ modelUri_ arcSource_ basedOnVersion_ versionedModelManifest =
  try
    ( case head modelUri_, head arcSource_, head basedOnVersion_ of
        Just modelUri, Just arcSource, mbasedOnVersion -> do
          mmodelCuid <- lift (versionedModelManifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.versionedModelManifestModelCuid))
          mmodelUriReadable <- lift (versionedModelManifest ##> getPropertyValues (CP $ CalculatedPropertyType MD.modelURIReadable))
          case mmodelCuid, mmodelUriReadable of
            Nothing, _ -> lift $ addWarning { message: "Parsing$StoreModelLocally: no model CUID given!", error: "", externalRoleId: "", contextName: "" }
            _, Nothing -> lift $ addWarning { message: "Parsing$StoreModelLocally: no model URI Readable given!", error: "", externalRoleId: "", contextName: "" }
            Just (Value modelCuid), Just (Value modelUriReadable) -> do
              Tuple baseline r <- loadAndCompileArcFileWithBaseline_ (Sidecar.ModelUri modelUri) arcSource false modelCuid modelUriReadable mbasedOnVersion
              case r of
                Left m -> do
                  rendered <- lift $ renderMultiplePerspectivesErrors m
                  logPerspectivesError $ Custom ("StoreModelLocally: " <> rendered)
                -- Here we will have a tuple of the DomeinFile and an instance of StoredQueries.
                Right (Tuple (DomeinFile dfr@{ id, namespace }) (Tuple invertedQueries mapping')) -> do
                  (Tuple _ attachments) <- retrieveModelFromLocalStore id
                  theFile <- liftEffect $ toFile "storedQueries.json" "application/json" (unsafeToForeign $ writeJSON invertedQueries)
                  mappingFile <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON mapping')
                  attachments' <- pure $ insert
                    "storedQueries.json"
                    (Tuple (MediaType "application/json") (Just $ unsafeCoerce theFile))
                    ( insert
                        "stableIdMapping.json"
                        (Tuple (MediaType "application/json") (Just $ unsafeCoerce mappingFile))
                        (delete "identityChanges.json" attachments)
                    )
                  -- Also saves the inverted queries in the inverted query database.
                  updateModel false {-with dependencies-}  true {-install for first time if necessary-}  id (Tuple dfr attachments') invertedQueries
                  database <- lift modelDatabaseName
                  { documentName } <- lift $ resourceIdentifier2WriteDocLocator (unwrap id)
                  storeIdentityReport database documentName arcSource baseline mapping'

        _, _, _ -> logPerspectivesError $ Custom ("StoreModelLocally lacks arguments")
    )
    >>= handleExternalStatementError "model://perspectives.domains#Parsing$StoreModelLocally"

-------------------------------------------------------------------------------
---- MODEL TRANSLATION
-------------------------------------------------------------------------------
-- | From the DomeinFile indicated by the namespace, generate ModelTranslation and serialise it to a PString.
-- | The ModelUriString should be versioned (e.g. model://perspectives.domains#System@1.0).
generateFirstTranslation :: Array ModelUriString -> (RoleInstance ~~> Value)
generateFirstTranslation modelURI_ _ = case head modelURI_ of
  Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GenerateFirstTranslation"
    (Left (error "Model URI should be provided."))
  Just dfName -> do
    case (unsafePartial modelUri2ModelUrl dfName) of
      { repositoryUrl, documentName } -> do
        x <- try $ lift $ lift $ _.model <$> readModelBundle repositoryUrl documentName
        case x of
          Left e -> handleExternalFunctionError "model://perspectives.domains#Parsing$GenerateFirstTranslation"
            (Left e)
          Right df -> pure $ Value $ writeJSON $ MT.generateFirstTranslation df

-- | From a serialised ModelTranslation, generate YAML (a PString)
getTranslationYaml :: Array String -> (RoleInstance ~~> Value)
getTranslationYaml modelTranslation_ _ = case head modelTranslation_ of
  Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GetTranslationYaml"
    (Left (error "A ModelTranslation should be provided."))
  Just modelTranslation -> case readJSON modelTranslation of
    Left e -> handleExternalFunctionError "model://perspectives.domains#Parsing$GetTranslationYaml"
      (Left $ error (show e))
    Right m@(ModelTranslation translation) -> do
      let versionedModelUri = Sidecar.ModelUri (translation.namespace <> "@" <> translation.version)
      result <- lift $ lift $ withRepositoryBundle versionedModelUri (\bundle -> MT.writeReadableTranslationYaml bundle.mapping m)
      pure $ Value result

-- Just mapping -> do
--   lift $ lift (Value <$> MT.writeReadableTranslationYaml mapping m)

-- | From a YAML string, generate a (serialised) ModelTranslation.
-- | The YAML holds local names; they are qualified with the readable namespace of the model and then
-- | mapped to Stable identifiers. The model (namespace and version) is taken from the YAML itself.
-- | If the file cannot be processed, the modeller receives a TranslationTableNotUpdated warning
-- | (on the next API response, see docsources/pdr-messaging.md) and the result is empty.
parseYamlTranslation :: Array String -> (RoleInstance ~~> Value)
parseYamlTranslation pfile_ _ = case head pfile_ of
  Nothing -> ArrayT $ pure []
  Just pfile -> do
    let fileName = either (const "the translation file") _.fileName (parsePerspectivesFile pfile)
    mYaml <- lift $ lift $ getPFileTextValue pfile
    case mYaml of
      Nothing -> notProcessed fileName "The file could not be read as text. Upload it as a YAML file (MIME type text/yaml)."
      Just yaml -> do
        translation' <- liftEffect $ MT.parseTranslation_pass1 yaml
        case translation' of
          Left e -> notProcessed fileName (message e)
          Right (ModelTranslation translation) -> do
            let (versionedModelUri :: Sidecar.ModelUri Sidecar.Stable) = Sidecar.ModelUri (translation.namespace <> "@" <> translation.version)
            -- Notice we need to provide the Readable ModelUri to pass2.
            r <- lift $ lift $ try $ withRepositoryBundle versionedModelUri (\{ model: DomeinFile { namespace } } -> MT.parseTranslation_pass2 (ModelTranslation translation) namespace)
            case r of
              Left e -> notProcessed fileName
                ( "The model named in the file (" <> unwrap versionedModelUri
                    <> ", taken from its first line and its version) could not be retrieved from the repository or processed: "
                    <> message e
                )
              Right translation'' -> pure $ Value $ writeJSON translation''
  where
  notProcessed :: String -> String -> MonadPerspectivesQuery Value
  notProcessed fileName err = ArrayT do
    lift $ warnModellerWithError (TranslationTableNotUpdated fileName) err
    pure []

withRepositoryModel :: forall a. Sidecar.ModelUri Sidecar.Stable -> (DomeinFile Sidecar.Stable -> MonadPerspectives a) -> MonadPerspectives a
withRepositoryModel versionedModelName thunk = withRepositoryBundle versionedModelName (thunk <<< _.model)

withRepositoryBundle :: forall a. Sidecar.ModelUri Sidecar.Stable -> (ModelBundle -> MonadPerspectives a) -> MonadPerspectives a
withRepositoryBundle (Sidecar.ModelUri versionedModelName) thunk = do
  { repositoryUrl, documentName } <- pure $ unsafePartial modelUri2ModelUrl versionedModelName
  bundle@{ model: dfile@(DomeinFile { id, namespace }) } <- readModelBundle repositoryUrl documentName
  mcurrentVersionOfDomeinFile :: Maybe (DomeinFile Sidecar.Stable) <- tryReadEntiteitFromCache id
  -- Store the Repository version in cache.
  void $ cacheEntity id dfile
  -- Add the pair ModelUri Readable - ModelUri Stable to the mapping in PerspectivesState.
  currentMapping <- getModelUris
  setModelUri namespace id
  result <- try (thunk bundle)
  -- Restore the original cache state, also when the thunk failed.
  setModelUris currentMapping
  case mcurrentVersionOfDomeinFile of
    -- We had nothing in cache, so remove from cache again.
    Nothing -> decache id
    -- Restore the original cached version.
    Just currentVersionOfDomeinFile -> void $ cacheEntity id currentVersionOfDomeinFile
  case result of
    Left e -> throwError e
    Right r -> pure r

-- | From a PString that holds a ModelTranslation, generate the table and upload to the repository.
-- | The ModelUriString should be versioned (e.g. model://perspectives.domains#System@1.0).
generateTranslationTable :: Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
generateTranslationTable translation_ modelUri_ _ = case head translation_, head modelUri_ of
  Nothing, _ -> handleExternalStatementError "model://perspectives.domains#Parsing$GenerateTranslationTable"
    (Left (error "A String holding a ModelTranslation should be provided."))
  _, Nothing -> handleExternalStatementError "model://perspectives.domains#Parsing$GenerateTranslationTable"
    (Left (error "A Versioned model name should be provided. (e.g. model://perspectives.domains#System@1.0)"))
  Just modelTranslationString, Just modelUri -> case readJSON modelTranslationString of
    Left e -> lift $ warnModellerWithError (TranslationTableNotUpdated modelUri) ("The model translation could not be read: " <> show e)
    -- Generate the table and upload as attachment to the repository DomeinFile.
    Right (modelTranslation :: ModelTranslation) -> case (unsafePartial modelUri2ModelUrl modelUri) of
      { repositoryUrl, documentName } -> do
        table <- pure (MT.generateTranslationTable modelTranslation)
        theFile <- liftEffect $ toFile "translationtable.json" "application/json" (unsafeToForeign $ writeJSON table)
        void $ lift $ replaceModelAttachment repositoryUrl documentName "translationtable.json" (MediaType "application/json") (unsafeCoerce theFile)

-- | Generate a TCP configuration (a JSON query plan) from the DomeinFile identified by the
-- | versioned model URI. The TCP uses this plan to create SQL views that materialise all
-- | Onlooker perspectives in the model, enabling direct SQL reporting without PDR involvement.
-- | The ModelUriString should be versioned (e.g. model://perspectives.domains#MyApp@1.0).
-- |
-- | NOTE: This is currently a stub. Full implementation follows the design in
-- |       packages/perspectives-tcp/docs/pl-query-to-sql-design.md
generateTCPConfiguration :: Array ModelUriString -> (RoleInstance ~~> Value)
generateTCPConfiguration modelUri_ _ = case head modelUri_ of
  Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GenerateTCPConfiguration"
    (Left (error "A versioned model URI should be provided (e.g. model://perspectives.domains#MyApp@1.0)."))
  Just modelUri -> do
    -- unsafePartial is safe here: the ARC runtime only passes well-formed model URIs to
    -- external functions; malformed URIs are rejected at parse time.
    let { repositoryUrl, documentName } = unsafePartial modelUri2ModelUrl modelUri
    x <- try $ lift $ lift $ _.model <$> readModelBundle repositoryUrl documentName
    case x of
      Left e -> handleExternalFunctionError "model://perspectives.domains#Parsing$GenerateTCPConfiguration"
        (Left e)
      Right (domeinFile :: DomeinFile Sidecar.Stable) -> lift $ lift $ withStableDomeinFile (Sidecar.ModelUri $ unversionedModelUri modelUri) domeinFile do
        config <- TCP.buildTCPConfiguration domeinFile modelUri
        pure $ Value (writeJSON config)

-- | Fill a ModelTranslation freshly generated from a DomeinFile, with translations taken from a TranslationTable.
-- | NOTE: the TranslationTable must be available on the versioned model in the repository. It is not a property value.
-- | The ModelTranslation must be passed in as a string.
-- | The result is the (serialised) ModelTranslation.
-- | An incomplete or invalid Repository bundle is reported as an error.
augmentModelTranslation :: Array String -> Array String -> (RoleInstance ~~> Value)
augmentModelTranslation translation_ modelUri_ _ = case head translation_, head modelUri_ of
  Nothing, _ -> handleExternalFunctionError "model://perspectives.domains#Parsing$AugmentModelTranslation"
    (Left (error "A String holding a ModelTranslation should be provided."))
  _, Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$AugmentModelTranslation"
    (Left (error "A Versioned model name should be provided. (e.g. model://perspectives.domains#System@1.0)"))
  Just modelTranslationString, Just modelUriString -> case readJSON_ modelTranslationString of
    -- Fail silently
    Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$AugmentModelTranslation"
      (Left (error "The model translation string could not be parsed."))
    -- Retrieve the Existing Translation from the repository and apply it to the ModelTranslation.
    Just (modelTranslation :: ModelTranslation) -> case (unsafePartial modelUri2ModelUrl modelUriString) of
      { repositoryUrl, documentName } -> do
        bundle <- lift $ lift $ readModelBundle repositoryUrl documentName
        case lookup "translationtable.json" bundle.attachments of
          Just (Tuple _ (Just translationTableBlob)) -> do
            translationTableString <- liftAff $ fromBlob translationTableBlob
            case readJSON translationTableString of
              Left e -> lift $ lift $ throwError $ error ("Invalid translationtable.json: " <> show e)
              Right translationTable -> pure $ Value $ writeJSON (MT.augmentModelTranslation translationTable modelTranslation)
          _ -> lift $ lift $ throwError $ error "Model bundle is missing translationtable.json"

getLocalArcSource :: Array ModelUriString -> (RoleInstance ~~> Value)
getLocalArcSource modelUris _ = case head modelUris of
  Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GetLocalArcSource"
    (Left (error "No model URI provided."))
  Just modelUri -> do
    mstableModelUri <- lift $ lift $ lookupStableModelUri_ (ModelUri modelUri)
    case mstableModelUri of
      Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GetLocalArcSource"
        (Left $ error ("Cannot find stable model URI for model URI: " <> modelUri))
      Just (ModelUri stableModelUri) -> do
        { documentName } <- pure $ unsafePartial modelUri2ModelUrl stableModelUri
        modelsdb <- lift $ lift $ modelsDatabaseName
        UninterpretedDomeinFile udf <- lift $ lift $ getDocument_ modelsdb documentName
        pure $ Value udf.arc

-- Hoe krijg je de Cuid gegeven de Readable LocalModelName en de namespace?
-- 	- Je kunt ModelURIReadable berekenen als de Repository er is en de LocalModelName
-- 	- ik geef ModelURIReadable nu mee aan GetLocalModelCuid
-- 	- met lookupStableModelUri_ kun je de stable identifier opzoeken en daar zit de CUID in.
-- 	- met modelUri2LocalName haal je uit de stable identifier de CUID.
getLocalModelCuid :: Array ModelUriString -> (RoleInstance ~~> Value)
getLocalModelCuid modelUris _ = case head modelUris of
  Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GetLocalModelCuid"
    (Left (error "No model URI provided."))
  Just modelUri -> do
    mstableModelUri <- lift $ lift $ lookupStableModelUri_ (ModelUri modelUri)
    case mstableModelUri of
      Nothing -> handleExternalFunctionError "model://perspectives.domains#Parsing$GetLocalModelCuid"
        (Left $ error ("Cannot find stable model URI for model URI: " <> modelUri))
      Just (ModelUri stableModelUri) -> do
        let cuid = unsafePartial $ modelUri2LocalName stableModelUri
        pure $ Value cuid

-- | An Array of External functions. Each External function is inserted into the ExternalFunctionCache and can be retrieved
-- | with `Perspectives.External.HiddenFunctionCache.lookupHiddenFunction`.
externalFunctions :: Array (Tuple String HiddenFunctionDescription)
externalFunctions =
  [ mkLibFunc3 "model://perspectives.domains#Parsing$ParseAndCompileArc" True parseAndCompileArc
  , mkLibEffect3 "model://perspectives.domains#Parsing$ApplyImmediately" True applyImmediately
  , mkLibEffect3 "model://perspectives.domains#Parsing$UploadToRepository" True uploadToRepository
  , mkLibEffect3 "model://perspectives.domains#Parsing$StoreModelLocally" True storeModelLocally_
  , mkLibEffect1 "model://perspectives.domains#Parsing$RemoveFromRepository" True removeFromRepository
  , mkLibEffect1 "model://perspectives.domains#Parsing$ExportRepositoryBundle" True exportRepositoryBundle
  , mkLibEffect1 "model://perspectives.domains#Parsing$RecoverRepositoryBundle" True recoverRepositoryBundle
  , mkLibEffect2 "model://perspectives.domains#Parsing$CompileRepositoryModels" True compileRepositoryModels
  , mkLibEffect2 "model://perspectives.domains#Parsing$CompileRepositoryModels" True compileRepositoryModels
  , mkLibFunc1 "model://perspectives.domains#Parsing$GenerateFirstTranslation" True generateFirstTranslation
  , mkLibFunc1 "model://perspectives.domains#Parsing$GetTranslationYaml" True getTranslationYaml
  , mkLibFunc1 "model://perspectives.domains#Parsing$ParseYamlTranslation" True parseYamlTranslation
  , mkLibEffect2 "model://perspectives.domains#Parsing$GenerateTranslationTable" True generateTranslationTable
  , mkLibFunc2 "model://perspectives.domains#Parsing$AugmentModelTranslation" True augmentModelTranslation
  , mkLibFunc1 "model://perspectives.domains#Parsing$GenerateTCPConfiguration" True generateTCPConfiguration
  , mkLibFunc1 "model://perspectives.domains#Parsing$GetLocalArcSource" True getLocalArcSource
  , mkLibFunc1 "model://perspectives.domains#Parsing$GetLocalModelCuid" True getLocalModelCuid
  ]
