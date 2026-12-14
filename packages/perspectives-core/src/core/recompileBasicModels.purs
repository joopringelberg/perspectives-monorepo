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

module Main.RecompileBasicModels where

-- | Recompiles a number of essential models. Use this function when the definition of the DomeinFile
-- | has changed. The local models directory of the user that is provided, will have the freshly compiled
-- | DomeinFiles, so this user can be booted. The essential models include model:ModelManagement, so that
-- | using this account, all models can be recompiled from the client.

import Prelude

import Control.Monad.AvarMonadAsk (modify)
import Control.Monad.Error.Class (class MonadThrow, throwError)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.State (execState, execStateT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Writer (runWriterT)
import Data.Array (catMaybes, difference, elemIndex, filter, head, null)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.MediaType (MediaType(..))
import Data.Newtype (unwrap)
import Data.String (Pattern(..), Replacement(..), replace)
import Data.Traversable (for, traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..), fst)
import Effect.Aff (try)
import Effect.Class (liftEffect)
import Foreign (unsafeToForeign)
import Foreign.Object (empty)
import Partial.Unsafe (unsafePartial)
import Perspectives.Assignment.StateCache (clearModelStates)
import Perspectives.ContextAndRole (rol_property)
import Perspectives.CoreTypes (MonadPerspectivesTransaction, MonadPerspectives)
import Perspectives.Couchdb (AttachmentInfo, DeleteCouchdbDocument(..))
import Perspectives.DependencyTracking.Array.Trans (runArrayT)
import Perspectives.DomeinCache (addAttachments, storeDomeinFileInCouchdbPreservingAttachments)
import Perspectives.DomeinFile (DomeinFile(..), addDownStreamAutomaticEffect, addDownStreamNotification)
import Perspectives.Error.Boundaries (handleDomeinFileError)
import Perspectives.Error.Pretty (renderMultiplePerspectivesErrors)
import Perspectives.ExecuteInTopologicalOrder (executeInTopologicalOrder) as TOP
import Perspectives.Extern.Couchdb (roleInstancesFromCouchdb)
import Perspectives.Identifiers (domeinFileVersion, modelUri2LocalName, modelUriVersion)
import Perspectives.Instances.Indexed (indexedContexts_, indexedRoles_)
import Perspectives.InvertedQuery.Storable (removeInvertedQueriesContributedByModel, saveInvertedQueries)
import Perspectives.Logging (debugUpgrade, errorUpgrade, infoUpgrade)
import Perspectives.ModelDependencies (domeinFileName, indexedContext, indexedRole, modelManifest, versionToInstall)
import Perspectives.Parsing.Messages (MultiplePerspectivesErrors)
import Perspectives.Persistence.API (Keys(..), addAttachment, addDocument, documentsInDatabase, getAttachment, includeDocs, retrieveDocumentVersion, toFile)
import Perspectives.Persistence.Types (Url)
import Perspectives.Persistent (getDomeinFile, getPerspectRol, modelDatabaseName)
import Perspectives.Persistent.FromViews (getSafeViewOnDatabase)
import Perspectives.PerspectivesState (clearQueryCache)
import Perspectives.Representation.Class.Cacheable (setRevision)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance, Value(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..))
import Perspectives.SideCar.PhantomTypedNewtypes (Stable)
import Perspectives.Sidecar.StableIdMapping (ModelUri(..), fromLocalModels, fromRepository, loadStableMapping)
import Perspectives.TypePersistence.LoadArc (loadAndCompileArcFileWithSidecar_)
import Simple.JSON (class ReadForeign, read, read', writeJSON)

-- | Parse and compile the versions to install of all models found at the URL, e.g. https://perspectives.domains/models_perspectives_domains
recompileModelsAtUrl :: Url -> Url -> MonadPerspectivesTransaction Unit
recompileModelsAtUrl modelsDb manifestsDb = do
  manifests :: Array RoleInstance <- lift $ getSafeViewOnDatabase manifestsDb "defaultViews/roleView" (Key modelManifest)
  versionsToCompile <- traverse getVersionedDomeinFileName manifests >>= pure <<< catMaybes
  { rows: allModels } <- lift $ documentsInDatabase modelsDb includeDocs
  uninterpretedDomeinFiles <- for (filter (isJust <<< (flip elemIndex versionsToCompile) <<< _.id) allModels) \({ id, doc }) -> case read <$> doc of
    Just (Left errs) -> (lift $ errorUpgrade ("Cannot interpret model document as UninterpretedDomeinFile: '" <> id <> "' " <> show errs)) *> pure Nothing
    Nothing -> (lift $ errorUpgrade ("No document retrieved for model '" <> id <> "'.")) *> pure Nothing
    Just (Right (df :: UninterpretedDomeinFile)) -> pure $ Just df
  r <- runExceptT (executeInTopologicalOrder (catMaybes uninterpretedDomeinFiles) recompileModelAtUrl)
  case r of
    Left errors -> do
      rendered <- lift $ renderMultiplePerspectivesErrors errors
      lift $ errorUpgrade ("recompileModelsAtUrl: " <> rendered)
    _ -> pure unit
  where
  -- This function is similar to recompileModel, but it does not distribute the state notifications and automatic effects over the other models.
  -- However, it does preserve attachments found in the original model.
  recompileModelAtUrl :: UninterpretedDomeinFile -> ExceptT MultiplePerspectivesErrors MonadPerspectivesTransaction UninterpretedDomeinFile
  recompileModelAtUrl model@(UninterpretedDomeinFile { id, namespace, _id, _rev, arc, _attachments }) =
    do
      lift $ lift $ debugUpgrade ("Recompiling " <> namespace)
      case domeinFileVersion $ _id of
        Nothing -> lift $ (lift $ errorUpgrade ("recompileModelAtUrl: no version found in model id '" <> unwrap id <> "'.")) *> pure model
        Just version -> do
          -- Load sidecar from repository DB and compile with it. We need the version to take the right sidecar.
          mRepoMapping <- lift $ lift $ loadStableMapping (ModelUri $ unwrap id <> "@" <> version) fromRepository
          -- We have to provide the CUID that has been chosen for the model. This is stored in ModelManifest$External$ModelCuid.
          r <- lift $ loadAndCompileArcFileWithSidecar_ (ModelUri $ unwrap id) arc false mRepoMapping (unsafePartial modelUri2LocalName (unwrap id)) (namespace <> "@" <> version) (Just version)
          case r of
            Left m -> do
              rendered <- lift $ lift $ renderMultiplePerspectivesErrors m
              lift $ lift $ errorUpgrade ("recompileModelsAtUrl: " <> rendered)
            Right (Tuple df@(DomeinFile dfr@{ id: id' }) (Tuple invertedQueries mapping')) -> lift $ lift do
              infoUpgrade $ "Recompiled '" <> namespace <> "' succesfully (" <> namespace <> ")!"
              df' <- pure $ DomeinFile dfr { _id = _id, _rev = Just _rev, _attachments = _attachments }
              _rev' <- addDocument modelsDb df' namespace
              attachments <- case _attachments of
                Nothing -> pure empty
                Just atts -> traverseWithIndex
                  (\attName { content_type } -> Tuple (MediaType content_type) <$> getAttachment modelsDb _id attName)
                  atts
              newRev <- execStateT (addAttachments modelsDb _id attachments) _rev'
              -- Persist updated sidecar to repository DB
              mappingFile <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON mapping')
              DeleteCouchdbDocument { rev: newRev2 } <- addAttachment modelsDb _id newRev "stableIdMapping.json" mappingFile (MediaType "application/json")
              queryFile <- liftEffect $ toFile "storedQueries.json" "application/json" (unsafeToForeign $ writeJSON invertedQueries)
              DeleteCouchdbDocument { rev: newRev3 } <- addAttachment modelsDb _id newRev2 "storedQueries.json" queryFile (MediaType "application/json")
              setRevision id' newRev3
          pure model

getVersionedDomeinFileName :: RoleInstance -> MonadPerspectivesTransaction (Maybe String)
getVersionedDomeinFileName rid = do
  r <- lift $ getPerspectRol rid
  case head $ rol_property r (EnumeratedPropertyType domeinFileName), head $ rol_property r (EnumeratedPropertyType versionToInstall) of
    Just (Value dfName), Just (Value version) -> pure $ Just $ (replace (Pattern ".json") (Replacement "") dfName) <> "@" <> version <> ".json"
    _, _ -> pure Nothing

-- | As this function recompiles a model stored in the local models database, it not only actually recompiles the source, but also
-- | distributes the state notifications and automatic effects over the other models.
-- | It preserves attachments found in the original model.
recompileModel :: UninterpretedDomeinFile -> ExceptT MultiplePerspectivesErrors MonadPerspectivesTransaction UninterpretedDomeinFile
recompileModel model@(UninterpretedDomeinFile { _rev, _id, id, namespace, arc, _attachments }) =
  do
    lift $ lift $ debugUpgrade ("Recompiling " <> namespace)
    -- Load sidecar from local DB and compile with it
    mlocalMapping <- lift $ lift $ loadStableMapping (ModelUri $ unwrap id) fromLocalModels
    -- If no local sidecar is found, fall back to fetching it from the repository.
    mMapping <- case mlocalMapping of
      Just _ -> pure mlocalMapping
      Nothing -> case modelUriVersion _id of
        Nothing -> do
          lift $ lift $ infoUpgrade ("recompileModel: no local sidecar for '" <> namespace <> "' and no version in '" <> _id <> "', cannot fall back to repository.")
          pure Nothing
        Just version -> do
          lift $ lift $ infoUpgrade ("recompileModel: no local sidecar for '" <> namespace <> "', falling back to repository sidecar.")
          lift $ lift $ loadStableMapping (ModelUri $ unwrap id <> "@" <> version) fromRepository
    -- We have to provide the CUID that has been chosen for the model. This is stored in ModelManifest$External$ModelCuid.
    -- It should also be the local part of the id.
    r <- lift $ loadAndCompileArcFileWithSidecar_ (ModelUri $ unwrap id) arc true mMapping (unsafePartial modelUri2LocalName (unwrap id)) (namespace <> (fromMaybe "" ((<>) "@" <$> (modelUriVersion _id)))) (modelUriVersion _id)
    case r of
      Left m -> throwError m
      Right (Tuple df@(DomeinFile drf@{ invertedQueriesInOtherDomains, upstreamStateNotifications, upstreamAutomaticEffects }) (Tuple invertedQueries mapping')) -> lift $ lift do
        infoUpgrade $ "Recompiled '" <> namespace <> "' succesfully!"
        -- We have to add the _id here manually.
        df' <- pure $ DomeinFile drf { _id = _id, _attachments = _attachments }
        storeDomeinFileInCouchdbPreservingAttachments df'
        -- State ids survive recompilation, but cached actions still close over the old definitions.
        void $ pure $ clearModelStates id
        -- Drop the inverted queries of the previous compilation first; otherwise queries that refer to types
        -- that no longer exist (e.g. removed states) survive and break the runtime.
        removeInvertedQueriesContributedByModel id
        saveInvertedQueries invertedQueries
        clearQueryCache
        -- Right after recompiling the System model, add indexed resources.
        -- Even though we retrieve those indexed resources before running data upgrades, they may not be present in state because 
        -- retrieving them requires access to the System model. We typically recompile when DomeinFile shape has changed.
        -- In that case, no indexed resources are present and we rely on them on compiling models that import this model.
        if namespace == "model://perspectives.domains#System" then do
          infoUpgrade "Adding indexed resources after recompiling System model."
          addIndexedNames
        else pure unit
        -- Persist updated sidecar mapping back to local DB
        db <- modelDatabaseName
        mRev <- retrieveDocumentVersion db _id
        mappingFile <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON mapping')
        DeleteCouchdbDocument { rev: mappingRev } <- addAttachment db _id mRev "stableIdMapping.json" mappingFile (MediaType "application/json")
        queryFile <- liftEffect $ toFile "storedQueries.json" "application/json" (unsafeToForeign $ writeJSON invertedQueries)
        void $ addAttachment db _id mappingRev "storedQueries.json" queryFile (MediaType "application/json")

        -- Distribute upstream state notifications over the other domains.
        forWithIndex_ upstreamStateNotifications
          \domainName notifications -> do
            (try $ getDomeinFile (ModelUri domainName)) >>=
              handleDomeinFileError "recompileModel"
                \(DomeinFile dfr) -> do
                  (storeDomeinFileInCouchdbPreservingAttachments (DomeinFile $ execState (for_ notifications addDownStreamNotification) dfr))
        -- Distribute upstream automatic effects over the other domains.
        forWithIndex_ upstreamAutomaticEffects
          \domainName automaticEffects -> do
            (try $ getDomeinFile (ModelUri domainName)) >>=
              handleDomeinFileError "recompileModel"
                \(DomeinFile dfr) -> do
                  (storeDomeinFileInCouchdbPreservingAttachments (DomeinFile $ execState (for_ automaticEffects addDownStreamAutomaticEffect) dfr))
    pure model

-- | Retrieve all instances of sys:Model$IndexedRole and sys:Model$IndexedContext and create a table of
-- | all known indexed names and their private replacements in PerspectivesState.
-- | By retrieving the role and context instances directly from Couchdb using a view, we don't have to 
-- | rely on model://perspectives.domains$System in this early stage of starting up.
addIndexedNames :: MonadPerspectives Unit
addIndexedNames = do
  (roleInstances :: Array RoleInstance) <- fst <$> runWriterT (runArrayT (roleInstancesFromCouchdb [ indexedRole ] (ContextInstance "")))
  iRoles <- indexedRoles_ roleInstances
  contextInstances <- fst <$> runWriterT (runArrayT (roleInstancesFromCouchdb [ indexedContext ] (ContextInstance "")))
  iContexts <- indexedContexts_ contextInstances
  modify \ps -> ps { indexedRoles = iRoles, indexedContexts = iContexts }

--------------------------------------------------------------------------------------------
-- TOPOLOGICAL SORTING
-- Even though we can sort UninterpretedDomeinFile-s using an instance of Ord where we judge
-- two models to be equal if they don't use each other, the resulting order does not respect
-- the basic requirement that a model should be to the right of its used models.
-- The models form a directed graph.
--------------------------------------------------------------------------------------------
type ToSort = Array UninterpretedDomeinFile
type SortedLabels = Array String
type Skipped = Array UninterpretedDomeinFile

executeInTopologicalOrder
  :: forall m
   . MonadThrow MultiplePerspectivesErrors m
  => ToSort
  -> (UninterpretedDomeinFile -> m UninterpretedDomeinFile)
  -> m Boolean
executeInTopologicalOrder toSort action =
  TOP.executeInTopologicalOrder
    (\(UninterpretedDomeinFile { id }) -> unwrap id)
    (\(UninterpretedDomeinFile { id, referredModels }) -> difference referredModels [ unwrap id ])
    toSort
    action
    >>=
      \sorted -> pure $ null (toSort `difference` sorted)

newtype UninterpretedDomeinFile = UninterpretedDomeinFile
  { _rev :: String
  , _id :: String
  , id :: ModelUri Stable
  , namespace :: String
  , referredModels :: Array String
  , arc :: String
  , _attachments :: Maybe AttachmentInfo
  }

instance readForeignUninterpretedDomeinFile :: ReadForeign UninterpretedDomeinFile where
  readImpl f = UninterpretedDomeinFile <$> (read' f)

derive instance genericUninterpretedDomeinFile :: Generic UninterpretedDomeinFile _
instance showUninterpretedDomeinFiles :: Show UninterpretedDomeinFile where
  show (UninterpretedDomeinFile { namespace, referredModels }) = namespace <> " <- " <> show referredModels

instance Eq UninterpretedDomeinFile where
  eq (UninterpretedDomeinFile { namespace: id1 }) (UninterpretedDomeinFile { namespace: id2 }) = id1 == id2