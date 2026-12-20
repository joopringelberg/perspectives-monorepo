-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Perspectives.ModelBundle
  ( BundleAttachments
  , ModelBundle
  , readModelBundle
  , readModelBundleAtRevision
  , recoverModelBundle
  , replaceModelAttachment
  , writeModelBundle
  ) where

import Prelude

import Control.Monad (unless)
import Control.Monad.Error.Class (throwError)
import Control.Promise (Promise, toAffE)
import Data.Array (head, sort)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Maybe (Maybe(..))
import Data.MediaType (MediaType(..))
import Data.Newtype (unwrap)
import Data.Nullable (Nullable, toMaybe)
import Data.String (Pattern(..), split)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (error)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object (Object, delete, empty, insert, keys, lookup)
import Perspectives.CoreTypes (MonadPerspectives, TranslationTable)
import Perspectives.Couchdb (AttachmentInfo)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DomeinFile (DomeinFile(..), ModelDependency)
import Perspectives.Identifiers (startsWithSegments)
import Perspectives.InvertedQuery.Storable (StoredQueries)
import Perspectives.ModelBundleExport (exportModelBundleAtRevision)
import Perspectives.Persistence.API (fromBlob, getAttachmentAtRevision, getDocumentAtRevision, getDocument_, putDocumentWithAttachments, retrieveDocumentVersion, toFile)
import Perspectives.Persistence.Types (transactionScope)
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType, CalculatedRoleType, ContextType, EnumeratedPropertyType, EnumeratedRoleType, StateIdentifier, ViewType)
import Perspectives.SideCar.PhantomTypedNewtypes (ContextUri(..), ModelUri, PropertyUri(..), RoleUri(..), Stable, StateUri(..), ViewUri(..))
import Perspectives.Sidecar.StableIdMapping (StableIdMapping, decodeStableMapping, idUriForContext, idUriForProperty, idUriForRole, idUriForState, idUriForView)
import Simple.JSON (readJSON, writeJSON)

type BundleAttachments = Object (Tuple MediaType (Maybe Foreign))

type ModelBundle =
  { model :: DomeinFile Stable
  , revision :: String
  , attachments :: BundleAttachments
  , mapping :: StableIdMapping
  , queries :: StoredQueries
  }

foreign import sameAttachment :: Foreign -> Foreign -> Effect (Promise Boolean)
foreign import sameDocument :: String -> String -> Boolean
foreign import lookupTransactionBundle :: Ref Boolean -> String -> Effect (Nullable ModelBundle)
foreign import rememberTransactionBundle :: Ref Boolean -> String -> ModelBundle -> Effect Unit

readModelBundle :: String -> String -> MonadPerspectives ModelBundle
readModelBundle database document = do
  model@(DomeinFile record) <- getDocument_ database document
  revision <- case record._rev of
    Nothing -> throwError $ error ("Model document has no revision: " <> document)
    Just rev -> pure rev
  cached <- cachedBundle database document revision
  case cached of
    Just bundle -> pure bundle
    Nothing -> do
      bundle <- assembleModelBundle database document revision model
      rememberBundle database document bundle
      pure bundle

readModelBundleAtRevision :: String -> String -> String -> MonadPerspectives ModelBundle
readModelBundleAtRevision database document revision = do
  cached <- cachedBundle database document revision
  case cached of
    Just bundle -> pure bundle
    Nothing -> do
      bundle <- readFreshModelBundleAtRevision database document revision
      rememberBundle database document bundle
      pure bundle

readFreshModelBundleAtRevision :: String -> String -> String -> MonadPerspectives ModelBundle
readFreshModelBundleAtRevision database document revision = do
  model@(DomeinFile record) <- getDocumentAtRevision database document revision
  unless (record._rev == Just revision) $ throwError $ error ("Wrong model revision returned for " <> document)
  assembleModelBundle database document revision model

assembleModelBundle :: String -> String -> String -> DomeinFile Stable -> MonadPerspectives ModelBundle
assembleModelBundle database document revision model@(DomeinFile record) = do
  attachments <- case record._attachments of
    Nothing -> pure empty
    Just stubs -> traverseWithIndex
      (\name stub -> Tuple (MediaType stub.content_type) <<< Just <$> getAttachmentAtRevision database document revision name)
      stubs
  { mapping, queries } <- validateModelBundle model attachments
  pure { model, revision, attachments, mapping, queries }

cachedBundle :: String -> String -> String -> MonadPerspectives (Maybe ModelBundle)
cachedBundle database document revision = do
  scope <- transactionScope
  case scope of
    Nothing -> pure Nothing
    Just { active } -> do
      isActive <- liftEffect $ Ref.read active
      if isActive then liftEffect $ toMaybe <$> lookupTransactionBundle active (writeJSON [ database, document, revision ])
      else pure Nothing

rememberBundle :: String -> String -> ModelBundle -> MonadPerspectives Unit
rememberBundle database document bundle = do
  scope <- transactionScope
  case scope of
    Nothing -> pure unit
    Just { active } -> do
      isActive <- liftEffect $ Ref.read active
      when isActive $ liftEffect $ rememberTransactionBundle active (writeJSON [ database, document, bundle.revision ]) bundle

validateModelBundle :: DomeinFile Stable -> BundleAttachments -> MonadPerspectives { mapping :: StableIdMapping, queries :: StoredQueries }
validateModelBundle (DomeinFile model) attachments = do
  mappingText <- requiredText "stableIdMapping.json"
  mapping <- case decodeStableMapping mappingText of
    Left err -> throwError $ error ("Invalid stableIdMapping.json: " <> err)
    Right value -> pure value
  unless (mapping.modelIdentifier == model.id) $ throwError $ error "Stable mapping belongs to a different model"
  let
    own name = name `startsWithSegments` unwrap model.namespace
    check name actual expected =
      unless (not (own name) || actual == Just expected)
        $ throwError
        $ error ("Stable mapping does not match model type: " <> name)
  for_ (EM.toUnfoldable model.toStableContextType :: Array (Tuple ContextType ContextType)) \(Tuple name stable) ->
    check (unwrap name) (idUriForContext mapping (ContextUri $ unwrap name)) (unwrap stable)
  for_ (EM.toUnfoldable model.toStableEnumeratedRoleType :: Array (Tuple EnumeratedRoleType EnumeratedRoleType)) \(Tuple name stable) ->
    check (unwrap name) (idUriForRole mapping (RoleUri $ unwrap name)) (unwrap stable)
  for_ (EM.toUnfoldable model.toStableCalculatedRoleType :: Array (Tuple CalculatedRoleType CalculatedRoleType)) \(Tuple name stable) ->
    check (unwrap name) (idUriForRole mapping (RoleUri $ unwrap name)) (unwrap stable)
  for_ (EM.toUnfoldable model.toStableEnumeratedPropertyType :: Array (Tuple EnumeratedPropertyType EnumeratedPropertyType)) \(Tuple name stable) ->
    check (unwrap name) (idUriForProperty mapping (PropertyUri $ unwrap name)) (unwrap stable)
  for_ (EM.toUnfoldable model.toStableCalculatedPropertyType :: Array (Tuple CalculatedPropertyType CalculatedPropertyType)) \(Tuple name stable) ->
    check (unwrap name) (idUriForProperty mapping (PropertyUri $ unwrap name)) (unwrap stable)
  for_ (EM.toUnfoldable model.toStableStateIdentifier :: Array (Tuple StateIdentifier StateIdentifier)) \(Tuple name stable) ->
    check (unwrap name) (idUriForState mapping (StateUri $ unwrap name)) (unwrap stable)
  for_ (EM.toUnfoldable model.toStableViewType :: Array (Tuple ViewType ViewType)) \(Tuple name stable) ->
    check (unwrap name) (idUriForView mapping (ViewUri $ unwrap name)) (unwrap stable)
  queriesText <- requiredText "storedQueries.json"
  queries <- case readJSON queriesText of
    Left err -> throwError $ error ("Invalid storedQueries.json: " <> show err)
    Right value -> pure value
  dependenciesText <- requiredText "modelDependencies.json"
  case (readJSON dependenciesText :: Either _ (Maybe (Array ModelDependency))) of
    Left err -> throwError $ error ("Invalid modelDependencies.json: " <> show err)
    Right dependencies -> unless (dependencies == model.modelDependencies || (dependencies == Just [] && model.modelDependencies == Nothing))
      $ throwError
      $ error "Model dependencies do not match model"
  translationText <- requiredText "translationtable.json"
  case (readJSON translationText :: Either _ TranslationTable) of
    Left err -> throwError $ error ("Invalid translationtable.json: " <> show err)
    Right _ -> pure unit
  pure { mapping, queries }
  where
  requiredText name = case lookup name attachments of
    Just (Tuple _ (Just blob)) -> liftAff $ fromBlob blob
    _ -> throwError $ error ("Model bundle is missing " <> name)

writeModelBundle :: String -> String -> Maybe String -> DomeinFile Stable -> BundleAttachments -> MonadPerspectives ModelBundle
writeModelBundle database document expectedRevision (DomeinFile model) attachments = do
  let candidate = DomeinFile (model { _id = document, _rev = expectedRevision })
  void $ validateModelBundle candidate attachments
  case expectedRevision of
    Nothing -> do
      recoveryRevision <- retrieveDocumentVersion database (document <> ".last-known-good")
      for_ recoveryRevision \_ -> throwError $ error ("A recovery bundle already exists for missing model " <> document <> "; restore or resolve it before creating the model")
    Just _ -> pure unit
  for_ expectedRevision \revision -> readModelBundleAtRevision database document revision >>= saveRecoveryBundle database document
  stored <- putAndVerifyModelBundle database document expectedRevision (DomeinFile model) attachments
  saveRecoveryBundle database document stored
  pure stored

putAndVerifyModelBundle :: String -> String -> Maybe String -> DomeinFile Stable -> BundleAttachments -> MonadPerspectives ModelBundle
putAndVerifyModelBundle database document expectedRevision (DomeinFile model) attachments = do
  let candidate = DomeinFile (model { _id = document, _rev = expectedRevision })
  void $ validateModelBundle candidate attachments
  bodies <- traverseWithIndex
    ( \name (Tuple (MediaType contentType) body) -> case body of
        Nothing -> throwError $ error ("Model attachment is missing: " <> name)
        Just data_ -> pure { content_type: contentType, data: data_ }
    )
    attachments
  revision <- putDocumentWithAttachments database candidate document bodies >>= case _ of
    Nothing -> throwError $ error ("Model write returned no revision: " <> document)
    Just rev -> pure rev
  stored <- readFreshModelBundleAtRevision database document revision
  unless (sort (keys attachments) == sort (keys stored.attachments))
    $ throwError
    $ error ("Model attachment list verification failed: " <> document)
  void $ traverseWithIndex
    ( \name (Tuple expectedType body) -> case body, lookup name stored.attachments of
        Just expected, Just (Tuple actualType (Just actual)) | expectedType == actualType -> do
          equal <- liftAff $ toAffE $ sameAttachment expected actual
          unless equal $ throwError $ error ("Model attachment verification failed: " <> name)
        _, _ -> throwError $ error ("Model attachment verification failed: " <> name)
    )
    attachments
  let
    expectedModel = model { _id = document, _rev = Nothing, _attachments = Nothing }
    actualModel = (unwrap stored.model) { _rev = Nothing, _attachments = Nothing }
  unless (sameDocument (writeJSON (DomeinFile expectedModel)) (writeJSON (DomeinFile actualModel))) $ throwError $ error ("Model document verification failed: " <> document)
  rememberBundle database document stored
  pure stored

recoverModelBundle :: String -> String -> String -> ModelUri Stable -> Foreign -> MonadPerspectives ModelBundle
recoverModelBundle database document expectedRevision expectedId preparedArchive = do
  currentArchive <- exportModelBundleAtRevision database document expectedRevision
  matches <- liftAff $ toAffE $ sameAttachment preparedArchive currentArchive
  unless matches $ throwError $ error "Prepare a new Repository bundle ZIP for the current model revision before recovery."
  let recoveryId = document <> ".last-known-good"
  initial :: { _rev :: String } <- getDocument_ database recoveryId
  recovery :: { _rev :: String, sourceRevision :: String, _attachments :: AttachmentInfo } <-
    getDocumentAtRevision database recoveryId initial._rev
  unless (recovery._rev == initial._rev) $ throwError $ error ("Wrong recovery revision returned for " <> recoveryId)
  sourceFile <- getAttachmentAtRevision database recoveryId recovery._rev "modelBundleDocument.json"
  sourceText <- liftAff $ fromBlob sourceFile
  model@(DomeinFile record) <- case readJSON sourceText of
    Left err -> throwError $ error ("Cannot decode recovery model: " <> show err)
    Right value -> pure value
  unless (record._id == document && record._rev == Just recovery.sourceRevision && record.id == expectedId)
    $ throwError
    $ error ("Recovery copy does not identify the expected model and revision: " <> document)
  let
    recoveryStubs = delete "modelBundleDocument.json" recovery._attachments
    sourceStubs = case record._attachments of
      Nothing -> empty
      Just stubs -> stubs
  unless (sort (keys recoveryStubs) == sort (keys sourceStubs))
    $ throwError
    $ error ("Recovery copy has missing or unexpected attachments: " <> document)
  attachments <- traverseWithIndex
    ( \name stub -> case lookup name sourceStubs of
        Just original | original.content_type == stub.content_type && original.digest == stub.digest && original.length == stub.length ->
          Tuple (MediaType stub.content_type) <<< Just <$> getAttachmentAtRevision database recoveryId recovery._rev name
        _ -> throwError $ error ("Recovery attachment metadata does not match model: " <> name)
    )
    recoveryStubs
  void $ validateModelBundle model attachments
  stored <- putAndVerifyModelBundle database document (Just expectedRevision) model attachments
  saveRecoveryBundle database document stored
  pure stored

-- A separate document avoids relying on CouchDB's compactable revision history.
-- Its metadata is not a model document, so it is excluded from model views.
saveRecoveryBundle :: String -> String -> ModelBundle -> MonadPerspectives Unit
saveRecoveryBundle database document bundle = do
  let
    recoveryId = document <> ".last-known-good"
    modelAttachment = "modelBundleDocument.json"
    generation rev = head (split (Pattern "-") rev) >>= fromString
  sourceGeneration <- case generation bundle.revision of
    Nothing -> throwError $ error ("Invalid model revision: " <> bundle.revision)
    Just n -> pure n
  case lookup modelAttachment bundle.attachments of
    Just _ -> throwError $ error ("Reserved recovery attachment already exists: " <> modelAttachment)
    Nothing -> pure unit
  recoveryRevision <- retrieveDocumentVersion database recoveryId
  for_ recoveryRevision \rev -> do
    old :: { sourceRevision :: String } <- getDocumentAtRevision database recoveryId rev
    oldGeneration <- case generation old.sourceRevision of
      Nothing -> throwError $ error ("Invalid recovery revision: " <> old.sourceRevision)
      Just n -> pure n
    unless (oldGeneration < sourceGeneration || old.sourceRevision == bundle.revision)
      $ throwError
      $ error ("Refusing to replace a newer or conflicting recovery bundle for " <> document)
  modelFile <- liftEffect $ toFile modelAttachment "application/json" (unsafeToForeign $ writeJSON bundle.model)
  let allAttachments = insert modelAttachment (Tuple (MediaType "application/json") (Just $ unsafeToForeign modelFile)) bundle.attachments
  bodies <- traverseWithIndex
    ( \name (Tuple (MediaType contentType) body) -> case body of
        Nothing -> throwError $ error ("Recovery attachment is missing: " <> name)
        Just data_ -> pure { content_type: contentType, data: data_ }
    )
    allAttachments
  let metadata = { _id: recoveryId, _rev: recoveryRevision, sourceRevision: bundle.revision }
  revision <- putDocumentWithAttachments database metadata recoveryId bodies >>= case _ of
    Nothing -> throwError $ error ("Recovery write returned no revision: " <> recoveryId)
    Just rev -> pure rev
  stored :: { sourceRevision :: String, _attachments :: AttachmentInfo } <- getDocumentAtRevision database recoveryId revision
  unless (stored.sourceRevision == bundle.revision) $ throwError $ error ("Recovery metadata verification failed: " <> recoveryId)
  unless (sort (keys allAttachments) == sort (keys stored._attachments))
    $ throwError
    $ error ("Recovery attachment list verification failed: " <> recoveryId)
  void $ traverseWithIndex
    ( \name (Tuple (MediaType contentType) body) -> case body, lookup name stored._attachments of
        Just expected, Just stub | stub.content_type == contentType -> do
          actual <- getAttachmentAtRevision database recoveryId revision name
          equal <- liftAff $ toAffE $ sameAttachment expected actual
          unless equal $ throwError $ error ("Recovery attachment verification failed: " <> name)
        _, _ -> throwError $ error ("Recovery attachment verification failed: " <> name)
    )
    allAttachments

replaceModelAttachment :: String -> String -> String -> MediaType -> Foreign -> MonadPerspectives ModelBundle
replaceModelAttachment database document name contentType body = do
  bundle <- readModelBundle database document
  unchanged <- case lookup name bundle.attachments of
    Just (Tuple previousType (Just previous)) | previousType == contentType ->
      liftAff $ toAffE $ sameAttachment previous body
    _ -> pure false
  if unchanged then do
    currentRevision <- retrieveDocumentVersion database document
    unless (currentRevision == Just bundle.revision)
      $ throwError
      $ error ("Model changed while checking unchanged attachment: " <> document)
    pure bundle
  else
    writeModelBundle database document (Just bundle.revision) bundle.model $
      insert name (Tuple contentType (Just body)) bundle.attachments
