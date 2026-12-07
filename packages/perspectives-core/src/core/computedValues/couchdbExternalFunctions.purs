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

module Perspectives.Extern.Couchdb where

import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.AvarMonadAsk (modify, gets) as AMA
import Control.Monad.Error.Class (catchError, throwError, try)
import Control.Monad.Except (runExceptT)
import Control.Monad.State (execState, execStateT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Writer (tell)
import Data.Array (catMaybes, concat, cons, filter, filterA, find, head, union)
import Data.Array (union, delete) as ARR
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.MediaType (MediaType(..))
import Data.Newtype (over, unwrap)
import Data.Nullable (toMaybe)
import Data.String (Pattern(..), Replacement(..), replace, stripSuffix)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Decacheable (decache)
import Effect.Aff.AVar (tryRead)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (unsafeToForeign)
import Foreign.Object (empty, fromFoldable, insert, keys, singleton, values)
import IDBKeyVal (idbDel, idbSet)
import JS.Iterable (toArray)
import LRUCache (rvalues)
import Partial.Unsafe (unsafePartial)
import Perspectives.ApiTypes (ContextSerialization(..), PropertySerialization(..), RolSerialization(..))
import Perspectives.Assignment.StateCache (clearModelStates)
import Perspectives.Assignment.Update (setPreferredUserRoleType, setProperty, withAuthoringRole)
import Perspectives.Authenticate (getMyPublicKey, getMyTransportPublicKey)
import Perspectives.ContextAndRole (changeRol_isMe, context_id, rol_binding, rol_context, rol_id, rol_pspType)
import Perspectives.CoreTypes (type (~~>), ArrayWithoutDoubles(..), InformedAssumption(..), MonadPerspectives, MonadPerspectivesTransaction, mkLibEffect1, mkLibEffect2, mkLibEffect3, mkLibFunc2, (##=), (##>), (##>>))
import Perspectives.Couchdb (DatabaseName, SecurityDocument(..))
import Perspectives.Couchdb.Revision (Revision_)
import Perspectives.Deltas (addCreatedContextToTransaction)
import Perspectives.DependencyTracking.Array.Trans (ArrayT(..))
import Perspectives.DomeinCache (AttachmentFiles, addAttachments, fetchTranslations, getPatchAndBuild, getVersionToInstall, saveCachedDomeinFile, storeDomeinFileInCouchdbPreservingAttachments)
import Perspectives.DomeinFile (DomeinFile(..), DomeinFileRecord, ModelDependency, addDownStreamAutomaticEffect, addDownStreamNotification, indexedContexts, indexedRoles, removeDownStreamAutomaticEffect, removeDownStreamNotification)
import Perspectives.Error.Boundaries (handleDomeinFileError, handleExternalFunctionError, handleExternalStatementError)
import Perspectives.External.HiddenFunctionCache (HiddenFunctionDescription)
import Perspectives.Identifiers (Namespace, buitenRol, getFirstMatch, isModelUri, modelUri2ManifestUrl, modelUri2ModelUrl, modelUriVersion, unversionedModelUri, url2Authority)
import Perspectives.Instances.Builders (constructContext, createAndAddRoleInstance, createAndAddRoleInstance_)
import Perspectives.Instances.CreateContext (constructEmptyContext)
import Perspectives.Instances.Me (computeMe_)
import Perspectives.Instances.ObjectGetters (binding, context, getEnumeratedRoleInstances)
import Perspectives.InvertedQuery.Storable (StoredQueries, clearInvertedQueriesDatabase, getInvertedQueriesOfModel, removeInvertedQueriesContributedByModel, saveInvertedQueries)
import Perspectives.Logging (debugInstall, errorInstall, infoInstall, traceInstall, warnInstall)
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (getMySystem, getUserIdentifier, lookupIndexedContext, lookupIndexedRole)
import Perspectives.Persistence.API (DesignDocument(..), Keys(..), MonadPouchdb, addAttachment, addDocument_, createDatabase, databaseInfo, deleteDatabase, getAttachment, getDocument, recoverFromRecoveryPoint, refreshRecoveryPoint, replicateDatabase, retrieveDocumentVersion, splitRepositoryFileUrl, toFile, tryGetDocument_, withDatabase)
import Perspectives.Persistence.API (deleteDocument, documentsInDatabase, excludeDocs) as Persistence
import Perspectives.Persistence.Authentication (addCredentials) as Authentication
import Perspectives.Persistence.CouchdbFunctions (addRoleToUser, concatenatePathSegments, removeRoleFromUser, user2couchdbuser)
import Perspectives.Persistence.CouchdbFunctions as CDB
import Perspectives.Persistence.DeltaStore (storeDeltaFromSignedDelta)
import Perspectives.Persistence.CausalStore (causalDatabaseName, ensureCausalEpoch)
import Perspectives.Persistence.QuarantineStore (quarantineDatabaseName)
import Perspectives.Persistence.State (getSystemIdentifier, getCouchdbBaseURL, getCouchdbCredentials)
import Perspectives.Persistence.Types (Credential(..), UserName, Password)
import Perspectives.Persistent (entitiesDatabaseName, forceSaveDomeinFile, getDomeinFile, getPerspectRol, saveEntiteit, saveEntiteit_, saveMarkedResources, tryGetPerspectContext, tryGetPerspectEntiteit, tryGetPerspectRol)
import Perspectives.Persistent.FromViews (getSafeViewOnDatabase)
import Perspectives.PerspectivesState (clearQueryCache, contextCache, conversationCacheDelete, getCurrentLanguage, getPerspectivesUser, getTranslationTable, isInstalledModel, lookupModelUri, modelsDatabaseName, removeTranslationTable, roleCache, setModelUri)
import Perspectives.Query.UnsafeCompiler (getPropertyValues, getRoleInstances)
import Perspectives.Representation.Class.Cacheable (CalculatedRoleType(..), ContextType(..), EnumeratedRoleType(..), cacheEntity)
import Perspectives.Representation.Class.Identifiable (identifier)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..), PropertyType(..), RoleType(..))
import Perspectives.ResourceIdentifiers (createDefaultIdentifier, isInPublicScheme, resourceIdentifier2DocLocator, resourceIdentifier2WriteDocLocator, takeGuid)
import Perspectives.RoleAssignment (roleIsMe)
import Perspectives.SaveUserData (scheduleLocalContextRemoval, scheduleLocalRoleRemoval, setFirstBinding)
import Perspectives.SetupCouchdb (contextViewFilter, roleViewFilter, setContext2RoleView, setContextView, setCredentialsView, setFiller2FilledView, setFilled2FillerView, setRoleFromContextView, setRoleView, setRole2ContextView)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable, Stable)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.Sync.HandleTransaction (executeTransaction)
import Perspectives.Sync.Transaction (Transaction(..), UninterpretedTransactionForPeer(..))
import Prelude (Unit, bind, const, discard, eq, flip, not, pure, show, unit, unless, void, ($), (&&), (*>), (<$>), (/=), (<<<), (<>), (==), (>>=))
import Simple.JSON (read_, write, writeJSON)
import Unsafe.Coerce (unsafeCoerce)

-- TEMPORARY HACK FOR SYS:THEWORLD AS CONTEXT TYPE
-- As long as we have not fixed the system model so it uses a different identifier for the context type TheWorld, and the indexed context,
-- we use this hack to make sure we refer to the context type here.
-- Sidecar construction relies on an indexed name to be unique in a model. However, in the system model we violate that assumption.

theWorld :: String
theWorld = "model://perspectives.domains#tiodn6tcyc$xzummxis57"

-- | Retrieves all instances of a particular role type from Couchdb. Instances that have the type as aspect are returned as well!
-- | For example: `user: Users = callExternal cdb:RoleInstances(sysUser) returns: model://perspectives.domains#System$PerspectivesSystem$User`
-- | Notice that only the first element of the array argument is actually used.
-- | Notice, too, that the second parameter is ignored. We must provide it, however, as the query compiler
-- | will give us an argument for it.
roleInstancesFromCouchdb :: Array String -> (ContextInstance ~~> RoleInstance)
roleInstancesFromCouchdb roleTypes _ =
  try
    ( ArrayT do
        case head roleTypes of
          Nothing -> pure []
          Just rt -> do
            stableRt :: EnumeratedRoleType <- lift $ toStable (EnumeratedRoleType rt)
            (tell $ ArrayWithoutDoubles [ RoleAssumption (ContextInstance "def:AnyContext") stableRt ])
            lift $ roleInstancesOfType stableRt
    )
    >>= handleExternalFunctionError "model://perspectives.domains#Couchdb$RoleInstances"

roleInstancesOfType :: EnumeratedRoleType -> MonadPerspectives (Array RoleInstance)
roleInstancesOfType rt = do
  db <- entitiesDatabaseName
  instancesInCouchdb <- getSafeViewOnDatabase db "defaultViews/roleView" (Key rt)
  cache <- roleCache
  cachedRoleAvars <- liftAff $ liftEffect (rvalues cache >>= pure <<< toArray)
  cachedRoles <- catMaybes <$> (liftAff $ traverse tryRead cachedRoleAvars)
  pure $ instancesInCouchdb `union` (rol_id <$> filter (roleViewFilter rt) cachedRoles)

warnPrivateFillersForRoleType :: EnumeratedRoleType -> MonadPerspectives Unit
warnPrivateFillersForRoleType rt = do
  instances <- roleInstancesOfType rt
  for_ instances \rid -> do
    role <- getPerspectRol rid
    case rol_binding role of
      Just filler | not (isInPublicScheme $ unwrap filler) ->
        warnInstall
          ( "Role " <> unwrap rid <> " of type " <> unwrap (rol_pspType role)
              <> " requires a public filler, but its existing binding "
              <> unwrap filler
              <> " is private. Remove and refill this binding explicitly."
          )
      _ -> pure unit

contextInstancesFromCouchdb :: Array String -> (RoleInstance ~~> ContextInstance)
contextInstancesFromCouchdb contextTypeArr _ =
  try
    ( ArrayT do
        case head contextTypeArr of
          Nothing -> pure []
          Just ct -> do
            stableCt :: ContextType <- lift $ toStable (ContextType ct)
            -- push assumption!
            instancesInCouchdb <- (lift entitiesDatabaseName) >>= \db -> lift $ getSafeViewOnDatabase db "defaultViews/contextView" (Key stableCt)
            instancesInCache <- lift
              ( do
                  cache <- contextCache
                  cachedContextAvars <- liftAff $ liftEffect (rvalues cache >>= pure <<< toArray)
                  cachedContexts <- catMaybes <$> (liftAff $ traverse tryRead cachedContextAvars)
                  pure $ context_id <$> filter (contextViewFilter stableCt) cachedContexts
              )
            pure $ instancesInCouchdb `union` instancesInCache
    )
    >>= handleExternalFunctionError "model://perspectives.domains#Couchdb$ContextInstances"

pendingInvitations :: ContextInstance ~~> RoleInstance
pendingInvitations _ =
  try
    ( ArrayT $ lift do
        db <- entitiesDatabaseName
        filledRolesInDatabase :: Array RoleInstance <- getSafeViewOnDatabase db "defaultViews/roleView" (Key DEP.invitation)
        filledRolesInCache :: Array RoleInstance <-
          ( do
              cache <- roleCache
              cachedRoleAvars <- liftAff $ liftEffect $ (rvalues cache >>= pure <<< toArray)
              cachedRoles <- catMaybes <$> (liftAff $ traverse tryRead cachedRoleAvars)
              pure $ rol_id <$> filter (roleViewFilter $ EnumeratedRoleType DEP.invitation) cachedRoles
          )
        pure $ filledRolesInDatabase `union` filledRolesInCache
    )
    >>= handleExternalFunctionError "model://perspectives.domains#Couchdb$PendingInvitations"

isUpdate :: Boolean
isUpdate = false

isInitialLoad :: Boolean
isInitialLoad = true

-- | Adds the model to the local models database if it is not yet there. 
-- | Overwrites a model currently residing in the local models database.
-- | Takes care of inverted queries in Couchdb.
-- | Clears the query cache in PerspectivesState.
-- | Clears compiled states from cache.
-- | The first argument should contain the model name ("model://some.domain#Something@<SemVer>"), 
-- | The second argument should contain the string representation of a boolean value.
-- | The third argument is an array with an instance of the role ModelsInuse.
-- | If no SemVer is given, will try to load the unversioned model (if any).
ensureLatestModel_ :: Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
ensureLatestModel_ arrWithModelName arrWithDependencies _ =
  try
    ( case head arrWithModelName of
        -- fail silently
        Nothing -> pure unit
        -- TODO: add a check on the form of the modelName.
        Just modelName ->
          if isModelUri modelName then updateModel' (ModelUri modelName) (maybe false (eq "true") (head arrWithDependencies)) true
          else throwError (error $ "This is not a well-formed domain name: " <> modelName)
    )
    >>= handleExternalStatementError "model://perspectives.domains#EnsureLatestModel"

updateModelForUpgrade :: ModelUri Readable -> MonadPerspectivesTransaction Unit
updateModelForUpgrade modelUri@(ModelUri modelName) = do
  if isModelUri modelName then do
    -- Split the Readable modelName into unversioned and versioned part.
    let unversionedModelName = unversionedModelUri modelName
    let version = modelUriVersion modelName
    -- This lookup is based on the Readable ModelUri (when called from upgrade). However, when called from ARC, it will be a Stable ModelUri.
    mStableModelUri <- lift $ lookupModelUri (ModelUri unversionedModelName)
    case mStableModelUri of
      Just (ModelUri stableModelUri) -> do
        -- Combine with the versioned part to get the full stable modelUri.
        stableModelUriWithVersion <- pure $ case version of
          Nothing -> ModelUri stableModelUri
          Just v -> ModelUri (stableModelUri <> "@" <> v)
        updateModel' stableModelUriWithVersion false false
      Nothing -> lift $ debugInstall ("This model isn't available locally: " <> unversionedModelName <> ". No update performed.")
  else throwError (error $ "This is not a well-formed domain name: " <> modelName)

-- | Takes care of inverted queries in Couchdb.
-- | Clears the query cache in PerspectivesState.
-- | Clears compiled states from cache.
-- | The first argument should contain the Stable model name ("model://some.domain#Something@<SemVer>"), 
-- | The second argument should contain the string representation of a boolean value.
-- | The third argument is an array with an instance of the role ModelsInuse.
-- | If no SemVer is given, will try to load the unversioned model (if any).
-- | Also saves the attachments.
-- | Does NOT install the model if it is not yet present in the local store.
updateModel_ :: Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
updateModel_ arrWithModelName arrWithDependencies _ =
  try
    ( case head arrWithModelName of
        -- fail silently
        Nothing -> pure unit
        Just modelName ->
          if isModelUri modelName then do
            -- Split the Stable modelName into unversioned and versioned part.
            let unversionedModelName = unversionedModelUri modelName
            let version = modelUriVersion modelName
            -- This lookup is based on the Readable ModelUri (when called from upgrade). However, when called from ARC, it will be a Stable ModelUri.
            isInstalled <- lift $ isInstalledModel (ModelUri unversionedModelName)
            if isInstalled then updateModel' (ModelUri modelName) (maybe false (eq "true") (head arrWithDependencies)) false
            else lift $ debugInstall ("This model isn't available locally: " <> unversionedModelName <> ". No update performed.")
          else throwError (error $ "This is not a well-formed domain name: " <> modelName)
    )
    >>= handleExternalStatementError "model://perspectives.domains#UpdateModel"

-- | Also saves the attachments.
-- | ModelUri is the qualified stable identifier in terms of a CUID, extended with @<Version>.
updateModel' :: ModelUri Stable -> Boolean -> Boolean -> MonadPerspectivesTransaction Unit
updateModel' dfid@(ModelUri modelName) withDependencies install = do
  { versionedModelName } <- lift $ computeVersionedAndUnversiondName dfid
  { repositoryUrl, documentName } <- pure $ unsafePartial modelUri2ModelUrl versionedModelName
  storedQueries <- lift $ getInvertedQueriesOfModel repositoryUrl documentName
  domeinFileAndAttachents <- retrieveModelFromRepository versionedModelName
  updateModel withDependencies install (ModelUri modelName) domeinFileAndAttachents storedQueries

-- | Also saves the attachments.
updateModel :: Boolean -> Boolean -> ModelUri Stable -> (Tuple (DomeinFileRecord Stable) AttachmentFiles) -> StoredQueries -> MonadPerspectivesTransaction Unit
updateModel withDependencies install dfid@(ModelUri modelName) domeinFileAndAttachents storedQueries = do
  unversionedModelname <- pure $ unversionedModelUri modelName
  (lift $ tryGetPerspectEntiteit (ModelUri unversionedModelname)) >>= case _ of
    -- Not installed.
    Nothing ->
      if install
      -- Not installed, but want to install: install it.
      then installModelLocally domeinFileAndAttachents isInitialLoad storedQueries *> (lift $ infoInstall ("Installed new model " <> modelName))
      -- Not installed, and do not want to install: do nothing.
      else lift $ debugInstall ("Model " <> modelName <> " is not installed locally, and 'install' flag is false. No action taken.")
    Just (DomeinFile { upstreamStateNotifications, upstreamAutomaticEffects, referredModels, namespace }) -> do
      -- Remove the inverted queries, upstream notifications and automatic effects of the OLD version of the model!
      if withDependencies then for_ referredModels \dependency -> updateModel' dependency withDependencies false
      else pure unit
      -- Remove the inverted queries contributed by this model.
      lift $ removeInvertedQueriesContributedByModel dfid
      forWithIndex_ upstreamStateNotifications
        \domainName notifications -> do
          (lift $ try $ getDomeinFile (ModelUri domainName)) >>=
            handleDomeinFileError "updateModel"
              \(DomeinFile dfr) -> do
                lift (storeDomeinFileInCouchdbPreservingAttachments (DomeinFile $ execState (for_ notifications removeDownStreamNotification) dfr))
      forWithIndex_ upstreamAutomaticEffects
        \domainName automaticEffects -> do
          (lift $ try $ getDomeinFile (ModelUri domainName)) >>=
            handleDomeinFileError "updateModel"
              \(DomeinFile dfr) -> do
                lift (storeDomeinFileInCouchdbPreservingAttachments (DomeinFile $ execState (for_ automaticEffects removeDownStreamAutomaticEffect) dfr))
      -- Clear the caches of compiled states.
      void $ pure $ clearModelStates (ModelUri unversionedModelname)
      -- Install the new model, taking care of outgoing InvertedQueries.
      installModelLocally domeinFileAndAttachents isUpdate storedQueries
      -- As we have the new definitions of invertedQueries in place in the database, we should now clear the cache in PerspectivesState
      -- to prevent old versions of being used.
      lift clearQueryCache
      -- The model is now decached, but the translations table is still in cache.
      -- It will be loaded when a new type lookup is performed.
      lift $ removeTranslationTable unversionedModelname
      lift $ conversationCacheDelete unversionedModelname
      lift $ fetchTranslations dfid
      lift $ infoInstall $ "Model updated: " <> show namespace

-- | Retrieve the model(s) from the modelName(s) and add them to the local couchdb installation.
-- | The modelName(s) may be UNVERSIONED or VERSIONED.
-- | Load the dependencies first.
-- | This function is applied with `callEffect`. Accordingly, it will get the ContextInstance of the Action as second parameter.
-- | Requires the right to write to the Repository database (SERVERADMIN, DATABASEADMIN, WRITINGMEMBER)
addModelToLocalStore_ :: Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
addModelToLocalStore_ modelNames _ = try (for_ modelNames (flip addModelToLocalStore isInitialLoad <<< ModelUri))
  >>= handleExternalStatementError "model://perspectives.domains#AddModelToLocalStore"

-- | Parameter `isUpdate` should be true iff the model has been added to the local installation before.
-- | Attachments are fetched from the repository and stored locally.
-- | Invariant: the model is not in cache when this function returns.
-- | Idempotent: if the model is already in the local store, does nothing.
-- | The modelName may be UNVERSIONED or VERSIONED.
addModelToLocalStore :: ModelUri Stable -> Boolean -> MonadPerspectivesTransaction Unit
addModelToLocalStore dfid isInitialLoad' = do
  lift $ traceInstall ("Entering `addModelToLocalStore` for " <> unwrap dfid)
  mDomeinFile :: Maybe (DomeinFile Stable) <- (lift $ tryGetPerspectEntiteit (ModelUri $ unversionedModelUri (unwrap dfid)))
  case mDomeinFile of
    Just _ -> pure unit
    Nothing -> do
      { versionedModelName } <- lift $ computeVersionedAndUnversiondName dfid
      domeinFileAndAttachments <- retrieveModelFromRepository versionedModelName
      { repositoryUrl, documentName } <- pure $ unsafePartial modelUri2ModelUrl versionedModelName
      storedQueries <- lift $ getInvertedQueriesOfModel repositoryUrl documentName
      installModelLocally domeinFileAndAttachments isInitialLoad' storedQueries

retrieveModelFromRepository :: String -> MonadPerspectivesTransaction (Tuple (DomeinFileRecord Stable) AttachmentFiles)
retrieveModelFromRepository versionedModelName = do
  { repositoryUrl, documentName } <- pure $ unsafePartial modelUri2ModelUrl versionedModelName
  (DomeinFile dfile@{ _attachments }) <- lift $ getDocument repositoryUrl documentName

  attachments <- case _attachments of
    Nothing -> pure empty
    Just atts -> lift $ traverseWithIndex
      (\attName { content_type } -> Tuple (MediaType content_type) <$> getAttachment repositoryUrl documentName attName)
      atts
  pure (Tuple dfile attachments)

retrieveModelFromLocalStore :: ModelUri Stable -> MonadPerspectivesTransaction (Tuple (DomeinFileRecord Stable) AttachmentFiles)
retrieveModelFromLocalStore dfid@(ModelUri modelname) = do
  { database, documentName } <- lift $ resourceIdentifier2DocLocator modelname
  (DomeinFile dfile@{ _attachments }) <- lift $ getDocument database documentName

  attachments <- case _attachments of
    Nothing -> pure empty
    Just atts -> lift $ traverseWithIndex
      (\attName { content_type } -> Tuple (MediaType content_type) <$> getAttachment database documentName attName)
      atts
  pure (Tuple dfile attachments)

type NameAndVersion =
  { patch :: String
  , build :: String
  , versionedModelName :: String
  , unversionedModelname :: String
  , versionedModelManifest :: Maybe RoleInstance
  }

-- TODO: werkt vermoedelijk met Readable en Stable type identifiers.
computeVersionedAndUnversiondName :: ModelUri Stable -> MonadPerspectives NameAndVersion
computeVersionedAndUnversiondName (ModelUri modelname) = do
  unversionedModelname <- pure $ unversionedModelUri modelname
  x :: (Maybe { semver :: String, versionedModelManifest :: RoleInstance }) <- getVersionToInstall (ModelUri unversionedModelname)
  { patch, build } <- case x of
    Nothing -> pure { patch: "0", build: "0" }
    Just { versionedModelManifest } -> getPatchAndBuild versionedModelManifest
  msversion <- toMaybe <$> AMA.gets (_.useSystemVersion <<< _.runtimeOptions)
  version' <- case modelUriVersion modelname of
    Just v -> pure $ Just v
    Nothing -> pure $ _.semver <$> x
  version <-
    if unversionedModelname == DEP.systemModelName then case msversion of
      Nothing -> pure version'
      Just v -> pure $ Just v
    else pure version'
  -- If we can find a version at all, this is it.
  versionedModelName <- pure (unversionedModelname <> (maybe "" ((<>) "@") version))
  pure { patch, build, versionedModelName, unversionedModelname, versionedModelManifest: _.versionedModelManifest <$> x }

-- | Also saves the attachments.
installModelLocally :: (Tuple (DomeinFileRecord Stable) AttachmentFiles) -> Boolean -> StoredQueries -> MonadPerspectivesTransaction Unit
installModelLocally (Tuple dfrecord@{ id, namespace, referredModels, invertedQueriesInOtherDomains, upstreamStateNotifications, upstreamAutomaticEffects, _attachments } attachmentFiles) isInitialLoad' storedQueries = do
  lift $ traceInstall ("Entering `installModelLocally` for " <> unwrap namespace)
  { patch, build, versionedModelName, unversionedModelname, versionedModelManifest } <- catchError
    (lift $ computeVersionedAndUnversiondName id)
    -- Provide reasonable default values. This is a fallback for test situations when we compile a model locally.
    \_ -> pure
      { patch: "0"
      , build: "0"
      , versionedModelName: case (modelUriVersion $ unwrap id) of
          Just v -> unwrap id
          Nothing -> unwrap id <> "@1.0"
      , unversionedModelname: unversionedModelUri $ unwrap id
      , versionedModelManifest: Nothing
      }
  -- When installing model:System for the first time there are no installed models yet, hence no conflicts possible.
  -- Moreover, the check reads ModelsInUse from the system context, which requires the types of model:System. These are
  -- not available before this DomeinFile is cached below, so the check would trigger a nested just-in-time load
  -- (and installation, including initSystem) of this very model.
  unless (isInitialLoad' && unversionedModelname == DEP.systemModelName)
    $ assertNoDependencyConflicts unversionedModelname versionedModelName dfrecord.modelDependencies
  -- Store the model in Couchdb, that is: in the local store of models.
  -- Save it with the revision of the local version that we have, if any (do not use the repository version).
  { documentName: unversionedDocumentName } <- lift $ resourceIdentifier2WriteDocLocator unversionedModelname
  lift $ void $ cacheEntity id (DomeinFile dfrecord { _rev = Nothing, _id = unversionedDocumentName, _attachments = Nothing })
  -- Initial-instance provenance may look up readable types in this cached model.
  lift $ setModelUri namespace id
  -- saveCachedDomeinFile takes care of revisions.
  void $ lift $ saveCachedDomeinFile id

  lift (saveInvertedQueries storedQueries)

  if isInitialLoad' then do
    createInitialInstances unversionedModelname versionedModelName patch build versionedModelManifest
    -- Add new dependencies.
    for_ referredModels \dfid' -> do
      mmodel <- lift $ tryGetPerspectEntiteit dfid'
      case mmodel of
        Nothing -> addModelToLocalStore dfid' isInitialLoad
        Just _ -> pure unit
  else pure unit

  -- Distribute upstream state notifications over the other domains.
  forWithIndex_ upstreamStateNotifications
    \domainName notifications -> do
      (lift $ try $ getDomeinFile (ModelUri domainName)) >>=
        handleDomeinFileError "addModelToLocalStore"
          \(DomeinFile dfr) -> do
            lift (storeDomeinFileInCouchdbPreservingAttachments (DomeinFile $ execState (for_ notifications addDownStreamNotification) dfr))

  -- Distribute upstream automatic effects over the other domains.
  forWithIndex_ upstreamAutomaticEffects
    \domainName automaticEffects -> do
      (lift $ try $ getDomeinFile (ModelUri domainName)) >>=
        handleDomeinFileError "addModelToLocalStore"
          \(DomeinFile dfr) -> do
            lift (storeDomeinFileInCouchdbPreservingAttachments (DomeinFile $ execState (for_ automaticEffects addDownStreamAutomaticEffect) dfr))

  -- Add all attachments.
  dbName <- lift modelsDatabaseName
  -- First make sure the DomeinFile has been saved:
  lift $ forceSaveDomeinFile id
  (DomeinFile { _rev }) <- lift $ getDomeinFile id
  void $ lift $ execStateT (addAttachments dbName unversionedDocumentName attachmentFiles) _rev
  -- Now uncache the DomeinFile, as it no longer holds the right revision, neither has the attachments.
  lift $ decache id
  lift $ for_ (values dfrecord.enumeratedRoles) \(EnumeratedRole role) ->
    if role.publicFiller == Just true then warnPrivateFillersForRoleType role.id
    else pure unit

createInitialInstances :: String -> String -> String -> String -> Maybe RoleInstance -> MonadPerspectivesTransaction Unit
createInitialInstances unversionedModelname versionedModelName patch build versionedModelManifest = do
  lift $ traceInstall ("Entering `createInitialInstances` for " <> versionedModelName)
  -- If and only if the model we load is model:System, create both the system context and the system user.
  -- This is part of the installation routine.
  if unversionedModelname == DEP.systemModelName then initSystem
  else pure unit

  -- Create the model instance
  cid <- pure $ createDefaultIdentifier ((unsafePartial modelUri2ManifestUrl unversionedModelname).manifestName <> "_modelRootContext")
  r <- runExceptT $ constructEmptyContext
    (ContextInstance cid)
    unversionedModelname
    "model root context"
    (PropertySerialization empty)
    Nothing
  case r of
    Left e -> lift $ errorInstall (show e)
    Right { context: ctxt, universeContextDelta, externalUniverseRoleDelta, externalContextDelta } -> do
      lift $ void $ saveEntiteit_ (identifier ctxt) ctxt
      addCreatedContextToTransaction (identifier ctxt)
      lift $ storeDeltaFromSignedDelta externalUniverseRoleDelta
      lift $ storeDeltaFromSignedDelta universeContextDelta
      lift $ storeDeltaFromSignedDelta externalContextDelta
      lift $ traceInstall ("Created model root context for " <> versionedModelName)
  me <- lift $ getPerspectivesUser
  minstallerId <- createAndAddRoleInstance (EnumeratedRoleType DEP.installer) cid
    ( RolSerialization
        { id: Nothing
        , properties: PropertySerialization empty
        , binding: Just $ unwrap me
        }
    )
  -- Make the PDR recognize this role as one played by the user.
  case minstallerId of
    Just installerId -> do
      installer <- lift $ getPerspectRol installerId
      void $ lift $ cacheEntity installerId (changeRol_isMe installer true)
    _ -> pure unit

  if unversionedModelname == DEP.systemModelName then pure unit
  else withAuthoringRole (ENR $ EnumeratedRoleType DEP.installer) do
    mySystem <- lift getMySystem
    -- When we update a model M, we search all ModelsInUse for inverted queries that apply to M, and reapply them.
    -- Therefore, the model we load here on demand should be in ModelsInUse.
    -- Create a role instance filled with the VersionedModelManifest.
    -- Add the versionedModelName as the value of the property ModelToRemove.
    -- Set the property InstalledPatch.
    mModelInUse <- createAndAddRoleInstance (EnumeratedRoleType DEP.modelsInUse) mySystem
      ( RolSerialization
          { id: Nothing
          , properties: PropertySerialization
              ( fromFoldable
                  [ Tuple DEP.installedPatch [ patch ]
                  , Tuple DEP.installedBuild [ build ]
                  ]
              )
          , binding: unwrap <$> versionedModelManifest
          }
      )
    for_ mModelInUse \modelInUse ->
      setProperty [ modelInUse ] (EnumeratedPropertyType DEP.modelToRemove) Nothing [ Value versionedModelName ]

createVersionedModelManifestDependency :: ContextInstance -> ModelDependency -> MonadPerspectivesTransaction Unit
createVersionedModelManifestDependency manifestContext dependency =
  void $ createAndAddRoleInstance (EnumeratedRoleType DEP.modelDependency) (unwrap manifestContext)
    ( RolSerialization
        { id: Nothing
        , properties: PropertySerialization (fromFoldable $ modelDependencyPropertiesForManifest dependency)
        , binding: Nothing
        }
    )

modelDependencyPropertiesForManifest :: ModelDependency -> Array (Tuple String (Array String))
modelDependencyPropertiesForManifest dependency =
  [ Tuple DEP.modelDependencyModelId [ unwrap (dependency.modelId) ]
  ]
    <> maybe [] (\requirement -> [ Tuple DEP.modelDependencyDeclaredRequirement [ requirement ] ]) dependency.declaredRequirement
    <> maybe [] (\version -> [ Tuple DEP.modelDependencyResolvedVersion [ version ] ]) dependency.resolvedVersion

type InstalledModelVersion =
  { modelId :: String
  , versionedModelUri :: String
  }

type InstalledDependencyRequirement =
  { dependentVersionedModelUri :: String
  , dependency :: ModelDependency
  }

type DirectDependencyConflict =
  { dependencyModelId :: String
  , expectedVersionedModel :: String
  , installedVersionedModel :: String
  }

type DependentModelConflict =
  { dependentVersionedModelUri :: String
  , requiredVersionedModel :: String
  }

type DirectDependencyResolution =
  { dependencyModelId :: String
  , requestedVersionedModel :: String
  , installedVersionedModel :: Maybe String
  , disposition :: String
  }

type DependencyResolutionPlan =
  { targetVersionedModel :: String
  , directDependencies :: Array DirectDependencyResolution
  , directConflicts :: Array DirectDependencyConflict
  , dependentConflicts :: Array DependentModelConflict
  }

resolvedDependencyVersionedModelUri :: ModelDependency -> Maybe String
resolvedDependencyVersionedModelUri dependency =
  (\version -> unwrap dependency.modelId <> "@" <> version) <$> dependency.resolvedVersion

planDirectDependencyResolutions :: Array InstalledModelVersion -> Array ModelDependency -> Array DirectDependencyResolution
planDirectDependencyResolutions installed dependencies =
  catMaybes $
    ( \dependency -> do
        requestedVersionedModel <- resolvedDependencyVersionedModelUri dependency
        let matchingInstalled = find (\installedModel -> installedModel.modelId == unwrap dependency.modelId) installed
        pure
          { dependencyModelId: unwrap dependency.modelId
          , requestedVersionedModel
          , installedVersionedModel: _.versionedModelUri <$> matchingInstalled
          , disposition: case matchingInstalled of
              Nothing -> "install"
              Just installedModel | installedModel.versionedModelUri == requestedVersionedModel -> "keep"
              Just _ -> "update"
          }
    ) <$> dependencies

planDependencyResolution :: String -> Array InstalledModelVersion -> Array InstalledDependencyRequirement -> Array ModelDependency -> DependencyResolutionPlan
planDependencyResolution targetVersionedModel installedModels installedRequirements modelDependencies =
  { targetVersionedModel
  , directDependencies
  , directConflicts
  , dependentConflicts
  }
  where
  directDependencies = planDirectDependencyResolutions installedModels modelDependencies
  directConflicts = findDirectDependencyVersionConflicts installedModels modelDependencies
  dependentConflicts = findDependentModelConflicts (unversionedModelUri targetVersionedModel) targetVersionedModel installedRequirements

findDirectDependencyVersionConflicts :: Array InstalledModelVersion -> Array ModelDependency -> Array DirectDependencyConflict
findDirectDependencyVersionConflicts installed dependencies =
  catMaybes $
    ( \dependency -> do
        expectedVersionedModel <- resolvedDependencyVersionedModelUri dependency
        conflictingInstalled <- find
          (\installedModel -> installedModel.modelId == unwrap dependency.modelId && installedModel.versionedModelUri /= expectedVersionedModel)
          installed
        pure
          { dependencyModelId: unwrap dependency.modelId
          , expectedVersionedModel
          , installedVersionedModel: conflictingInstalled.versionedModelUri
          }
    ) <$> dependencies

findDependentModelConflicts :: String -> String -> Array InstalledDependencyRequirement -> Array DependentModelConflict
findDependentModelConflicts targetModelId targetVersionedModelUri installedRequirements =
  catMaybes $
    ( \{ dependentVersionedModelUri, dependency } -> do
        requiredVersionedModel <- resolvedDependencyVersionedModelUri dependency
        if unwrap dependency.modelId == targetModelId && requiredVersionedModel /= targetVersionedModelUri then
          pure { dependentVersionedModelUri, requiredVersionedModel }
        else
          Nothing
    ) <$> installedRequirements

assertNoDependencyConflicts :: String -> String -> Maybe (Array ModelDependency) -> MonadPerspectivesTransaction Unit
assertNoDependencyConflicts _ _ Nothing =
  pure unit
assertNoDependencyConflicts _ versionedModelName (Just modelDependencies) = do
  installedModels <- lift readInstalledModelVersions
  installedRequirements <- lift readInstalledDependencyRequirements
  let plan = planDependencyResolution versionedModelName installedModels installedRequirements modelDependencies
  case plan.directConflicts, plan.dependentConflicts of
    [], [] -> pure unit
    _, _ ->
      throwError $ error $ renderDependencyResolutionPlan plan

renderDependencyResolutionPlan :: DependencyResolutionPlan -> String
renderDependencyResolutionPlan { targetVersionedModel, directDependencies, directConflicts, dependentConflicts } =
  "Dependency conflict while activating "
    <> targetVersionedModel
    <> ". "
    <> renderDirectDependencyPlan directDependencies
    <> renderDirectConflicts directConflicts
    <> renderDependentConflicts dependentConflicts
  where
  renderDirectDependencyPlan [] = ""
  renderDirectDependencyPlan plannedDependencies =
    "Requested direct dependency plan: "
      <> show
        ( ( \plannedDependency ->
              plannedDependency.dependencyModelId
                <> " -> "
                <> plannedDependency.requestedVersionedModel
                <> " ("
                <> plannedDependency.disposition
                <> maybe "" (\installedVersionedModel -> ", installed " <> installedVersionedModel) plannedDependency.installedVersionedModel
                <> ")"
          ) <$> plannedDependencies
        )
      <> ". "

  renderDirectConflicts [] = ""
  renderDirectConflicts conflicts =
    "Installed dependency versions conflict with the requested release: "
      <> show
        ( ( \conflict ->
              conflict.dependencyModelId
                <> " requires "
                <> conflict.expectedVersionedModel
                <> " but "
                <> conflict.installedVersionedModel
                <> " is installed"
          ) <$> conflicts
        )
      <> ". "

  renderDependentConflicts [] = ""
  renderDependentConflicts conflicts =
    "Installed dependents require another release: "
      <> show
        ( ( \conflict ->
              conflict.dependentVersionedModelUri
                <> " requires "
                <> conflict.requiredVersionedModel
          ) <$> conflicts
        )
      <> "."

readInstalledModelVersions :: MonadPerspectives (Array InstalledModelVersion)
readInstalledModelVersions = catchError
  do
    system <- getMySystem
    modelRoles <- (ContextInstance system) ##= getRoleInstances (ENR $ EnumeratedRoleType DEP.modelsInUse)
    catMaybes <$> traverse installedVersion modelRoles
  \_ -> pure []
  where
  -- Installation records are local and describe the release actually installed.
  -- Evaluating VersionedModelURI on a remote manifest can traverse missing resources
  -- and wait for the integrity fixer while this installation holds the transaction lock.
  installedVersion :: RoleInstance -> MonadPerspectives (Maybe InstalledModelVersion)
  installedVersion modelRole = catchError
    do
      mversionedModelUri <- modelRole ##> getPropertyValues (ENP $ EnumeratedPropertyType DEP.modelToRemove)
      pure case mversionedModelUri of
        Just (Value versionedModelUri) ->
          Just
            { modelId: unversionedModelUri versionedModelUri
            , versionedModelUri
            }
        _ -> Nothing
    \_ -> pure Nothing

readInstalledDependencyRequirements :: MonadPerspectives (Array InstalledDependencyRequirement)
readInstalledDependencyRequirements = catchError
  do
    installedModels <- readInstalledModelVersions
    concat <$> traverse dependenciesForModel installedModels
  \_ -> pure []
  where
  -- Read the dependency metadata of the installed compilation, not its remote manifest.
  -- Legacy DomeinFiles without dependency metadata contribute no requirements.
  dependenciesForModel :: InstalledModelVersion -> MonadPerspectives (Array InstalledDependencyRequirement)
  dependenciesForModel { modelId, versionedModelUri } = catchError
    do
      mmodel <- tryGetPerspectEntiteit (ModelUri modelId :: ModelUri Stable)
      pure case mmodel of
        Just (DomeinFile { modelDependencies: Just dependencies }) ->
          ( \dependency ->
              { dependentVersionedModelUri: versionedModelUri
              , dependency
              }
          ) <$> dependencies
        _ -> []
    \_ -> pure []

getInstalledManifestExternals :: MonadPerspectives (Array RoleInstance)
getInstalledManifestExternals = do
  system <- getMySystem
  modelRoles <- (ContextInstance system) ##= getRoleInstances (ENR $ EnumeratedRoleType DEP.modelsInUse)
  manifestExternals <- catMaybes <$> traverse (\modelRole -> modelRole ##> binding) modelRoles
  filterA isAvailable manifestExternals
  where
  -- Checked without the broken-link fixer, so absent manifests are skipped silently.
  isAvailable :: RoleInstance -> MonadPerspectives Boolean
  isAvailable manifestExternal = tryGetPerspectRol manifestExternal >>= case _ of
    Nothing -> pure false
    Just rol -> isJust <$> tryGetPerspectContext (rol_context rol)

readManifestDependencies :: RoleInstance -> MonadPerspectives (Array ModelDependency)
readManifestDependencies manifestExternal = do
  manifestContext <- manifestExternal ##>> context
  dependencyRoles <- manifestContext ##= getEnumeratedRoleInstances (EnumeratedRoleType DEP.modelDependency)
  catMaybes <$> traverse dependencyFromRole dependencyRoles
  where
  dependencyFromRole :: RoleInstance -> MonadPerspectives (Maybe ModelDependency)
  dependencyFromRole dependencyRole = do
    mmodelId <- dependencyRole ##> getPropertyValues (ENP $ EnumeratedPropertyType DEP.modelDependencyModelId)
    mdeclaredRequirement <- dependencyRole ##> getPropertyValues (ENP $ EnumeratedPropertyType DEP.modelDependencyDeclaredRequirement)
    mresolvedVersion <- dependencyRole ##> getPropertyValues (ENP $ EnumeratedPropertyType DEP.modelDependencyResolvedVersion)
    pure case mmodelId of
      Just (Value modelId) ->
        Just
          { modelId: ModelUri modelId
          , declaredRequirement: unwrapValue <$> mdeclaredRequirement
          , resolvedVersion: unwrapValue <$> mresolvedVersion
          }
      _ -> Nothing

  unwrapValue :: Value -> String
  unwrapValue (Value value) = value

-- | Creates instances in a transaction where the authoring role is PerspectivesSystem$User (the 'subject' of the delta: the role that must have the right perspective), of:
-- |    * PerspectivesSystem
-- |    * PerspectivesSystem$User
-- |    * TheWorld
-- |    * PerspectivesUsers (with author TheWorld$Initializer) for the new user and for authoring role "serializationuser", where
-- |      - the new user gets a PublicKey
-- |      - the serializationuser gets a LastName ("serializationuser").
-- |    * BaseRepository, filled with the Perspectives Repository.
initSystem :: MonadPerspectivesTransaction Unit
initSystem = do
  lift $ saveMarkedResources

  -- Create the system instance. We let the PerspectivesSystem$Installer do this, as this role creates all the apps. 
  -- It has no sufficient perspective but that seems to be no problem. Systems should not be shared between users anyway.
  withAuthoringRole (ENR $ EnumeratedRoleType DEP.installer) createSystem

  -- Identity exports omit these containers: every installation bootstraps them locally.
  Tuple world socialEnv <- withAuthoringRole (CR $ CalculatedRoleType DEP.theWorldInitializer) createPredefinedContexts
  isFirstInstallation <- lift $ AMA.gets (_.isFirstInstallation <<< _.runtimeOptions)
  if isFirstInstallation then withAuthoringRole (CR $ CalculatedRoleType DEP.theWorldInitializer) (createTheWorld world socialEnv)
  else do
    mIdoc <- gets \(Transaction { identityDocument }) -> identityDocument
    case mIdoc of
      Just (UninterpretedTransactionForPeer i) ->
        case read_ i of
          Just identityDocument -> do
            executeTransaction identityDocument
            -- TODO. Controleer de structuur van het identityDocument.
            -- now set isMe of the PerspectivesUser that fills sys:SocialMe.
            pUser <- perspectivesUser2RoleInstance <$> lift getPerspectivesUser
            pUserRole <- lift (getPerspectRol pUser)
            lift $ void $ cacheEntity pUser $ changeRol_isMe pUserRole true
            lift $ void $ saveEntiteit pUser
          Nothing -> pure unit
      Nothing -> pure unit

  sysId <- lift getMySystem
  author <- lift getPerspectivesUser
  -- Model-root Installers trigger entry actions; this one witnesses their System perspectives.
  withAuthoringRole (ENR $ EnumeratedRoleType DEP.installer)
    $ void
    $ createAndAddRoleInstance (EnumeratedRoleType DEP.installer) sysId
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization empty
            , binding: Just $ unwrap author
            }
        )

  -- Now add the System User and WWWUser role instances.
  withAuthoringRole (ENR $ EnumeratedRoleType DEP.sysUser) createSystemUser

  -- Finally add the base repository to system:
  void $ createAndAddRoleInstance (EnumeratedRoleType DEP.baseRepository) sysId
    ( RolSerialization
        { id: Nothing
        , properties: PropertySerialization empty
        , binding: Just "pub:https://perspectives.domains/cw_servers_and_repositories/#perspectives_domains$External"
        }
    )

  where

  createTheWorld :: ContextInstance -> ContextInstance -> MonadPerspectivesTransaction Unit
  createTheWorld world@(ContextInstance worldId) (ContextInstance socialEnvId) = do
    mpublicKey <- lift getMyPublicKey
    mtransportPublicKey <- lift getMyTransportPublicKey
    case mpublicKey, mtransportPublicKey of
      Just publicKey, Just transportPublicKey -> do
        PerspectivesUser perspectivesUser <- lift getPerspectivesUser
        puser <- createAndAddRoleInstance_ (EnumeratedRoleType DEP.perspectivesUsers) worldId
          ( RolSerialization
              { id: Just perspectivesUser
              , properties: PropertySerialization empty
              , binding: Nothing
              }
          )
          true
        roleIsMe puser world
        void $ withAuthoringRole (CR $ CalculatedRoleType DEP.socialEnvironmentSystemUser) do
          createAndAddRoleInstance_ (EnumeratedRoleType DEP.socialEnvironmentPersons) socialEnvId
            ( RolSerialization
                { id: Nothing
                , properties: PropertySerialization empty
                , binding: Just perspectivesUser
                }
            )
            true
        -- Initializer = me needs the author's Persons instance to witness these writes.
        setProperty [ puser ] (EnumeratedPropertyType DEP.perspectivesUsersPublicKey) Nothing [ Value publicKey ]
        setProperty [ puser ] (EnumeratedPropertyType DEP.perspectivesUsersTransportPublicKey) Nothing [ Value transportPublicKey ]
        void $ createAndAddRoleInstance_ (EnumeratedRoleType DEP.perspectivesUsers) worldId
          ( RolSerialization
              { id: Just "def:#serializationuser"
              , properties: PropertySerialization (singleton DEP.identifiableLastName [ "Serialisation persona" ])
              , binding: Nothing
              }
          )
          false
      _, _ -> lift $ errorInstall "No installation key pair found on setting up!"

  createSystem :: MonadPerspectivesTransaction Unit
  createSystem = do
    sysId <- lift getSystemIdentifier
    -- Create the system instance (the instance of sys:PerspectivesSystem for this installation).
    -- This will also create an instance of IndexedContext in the new system instance, filled with itself.
    language <- lift $ getCurrentLanguage
    sysresult <- runExceptT $ constructContext Nothing
      ( ContextSerialization
          { id: Just sysId
          , prototype: Nothing
          , ctype: DEP.theSystem
          , rollen: empty
          , externeProperties: (PropertySerialization $ fromFoldable [ Tuple DEP.currentLanguage [ language ], Tuple DEP.previousLanguage [ language ] ])
          }
      )
    case sysresult of
      Left se -> lift $ errorInstall (show se)
      _ -> pure unit

createSystemUser :: MonadPerspectivesTransaction Unit
createSystemUser = do
  -- Creating User also creates its IndexedRole in the System instance.
  sysId <- lift getMySystem
  userId <- lift getUserIdentifier
  sysUser <- createAndAddRoleInstance_ (EnumeratedRoleType DEP.sysUser) sysId
    ( RolSerialization
        { id: Just userId
        , properties: PropertySerialization empty
        , binding: Nothing
        }
    )
    true
  setPreferredUserRoleType (ContextInstance sysId) [ ENR $ EnumeratedRoleType DEP.sysUser ]
  roleIsMe sysUser (ContextInstance sysId)
  me <- lift $ computeMe_
  void $ setFirstBinding sysUser me Nothing
  void $ createAndAddRoleInstance (EnumeratedRoleType DEP.wwwUser) sysId
    ( RolSerialization
        { id: Nothing
        , properties: PropertySerialization empty
        , binding: Just $ unwrap me
        }
    )
  -- Binding another local user role updates context_me; User remains the primary instance.
  roleIsMe sysUser (ContextInstance sysId)

createPredefinedContexts :: MonadPerspectivesTransaction (Tuple ContextInstance ContextInstance)
createPredefinedContexts = do
  world <- create "TheWorld" theWorld
  socialEnv <- create "TheSocialEnvironment" DEP.socialEnvironment
  pure $ Tuple world socialEnv
  where
  create id ctype = do
    result <- runExceptT $ constructContext Nothing
      ( ContextSerialization
          { id: Just id
          , prototype: Nothing
          , ctype
          , rollen: empty
          , externeProperties: PropertySerialization empty
          }
      )
    case result of
      Left e -> throwError $ error $ "Cannot bootstrap " <> id <> ": " <> show e
      Right context -> pure context

-- Returns string ending on forward slash (/).
repository :: String -> MonadPerspectivesTransaction String
repository url' = case getFirstMatch (unsafeRegex "^(.*/).+$" noFlags) url' of
  Nothing -> throwError (error ("Cannot get repository from " <> url'))
  Just s -> pure s

-- | The argument may be a versioned or unversioned modelURI, e.g. model://perspectives.domains#System@1.1.0
-- | Schedules removal of the model root context, of the model's indexed contexts and roles
-- | (and of the instances of sys:PerspectivesSystem$IndexedContexts, $IndexedRoles and $StartContexts they fill),
-- | and finally of the DomeinFile itself. The latter happens at the very end of the transaction.
-- | Removing a model concerns this installation only: none of these removals is shared with peers,
-- | and neither are removals scheduled by the exit actions of the removed contexts and roles.
removeModelFromLocalStore :: Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
removeModelFromLocalStore versionedModelURIA rid =
  try
    ( case head versionedModelURIA of
        Just versionedModelURI -> do
          let unversionedURI = unversionedModelUri versionedModelURI
          let cid = createDefaultIdentifier ((unsafePartial modelUri2ManifestUrl unversionedURI).manifestName <> "_modelRootContext")
          -- Schedule the model root context first, so its on exit runs while the indexed resources are still intact.
          scheduleLocalContextRemoval Nothing (ContextInstance cid)
          scheduleIndexedResourcesRemoval (ModelUri unversionedURI)
          scheduleDomeinFileRemoval (ModelUri unversionedURI)
          lift $ conversationCacheDelete unversionedURI
        _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#RemoveModelFromLocalStore"

-- | Indexed contexts and indexed roles belong to the installation of a model. On removing the model, remove:
-- |  * each indexed context instance, together with the IndexedContexts and StartContexts role instances in MySystem it fills;
-- |  * each indexed role instance, together with the IndexedRoles role instances in MySystem it fills.
-- | This does not retrieve the model from a repository if it is not available locally.
-- | Never removes the indexed resources of model:System.
scheduleIndexedResourcesRemoval :: ModelUri Stable -> MonadPerspectivesTransaction Unit
scheduleIndexedResourcesRemoval modelUri | unwrap modelUri == DEP.systemModelName = pure unit
scheduleIndexedResourcesRemoval modelUri = (lift $ tryGetPerspectEntiteit modelUri) >>= case _ of
  Nothing -> pure unit
  Just (df :: DomeinFile Stable) -> do
    mysystem <- lift $ ContextInstance <$> getMySystem
    for_ (keys $ indexedContexts df) \indexedName -> (lift $ lookupIndexedContext indexedName) >>= case _ of
      Nothing -> pure unit
      Just indexedContext -> do
        let external = RoleInstance $ buitenRol (unwrap indexedContext)
        indexedContextRoles <- lift $ rolesFilledBy mysystem DEP.indexedContext external
        startContextRoles <- lift $ rolesFilledBy mysystem DEP.startContexts external
        for_ (indexedContextRoles <> startContextRoles) scheduleLocalRoleRemoval
        scheduleLocalContextRemoval
          (maybe Nothing (const $ Just $ ENR $ EnumeratedRoleType DEP.indexedContext) (head indexedContextRoles))
          indexedContext
    for_ (keys $ indexedRoles df) \indexedName -> (lift $ lookupIndexedRole indexedName) >>= case _ of
      Nothing -> pure unit
      Just indexedRole -> do
        indexedRoleRoles <- lift $ rolesFilledBy mysystem DEP.indexedRole indexedRole
        for_ indexedRoleRoles scheduleLocalRoleRemoval
        scheduleLocalRoleRemoval indexedRole
  where
  rolesFilledBy :: ContextInstance -> String -> RoleInstance -> MonadPerspectives (Array RoleInstance)
  rolesFilledBy ctxt roleType filler = do
    instances <- ctxt ##= getRoleInstances (ENR $ EnumeratedRoleType roleType)
    filterA (\r -> (r ##> binding) >>= pure <<< eq (Just filler)) instances

scheduleDomeinFileRemoval :: ModelUri Stable -> MonadPerspectivesTransaction Unit
scheduleDomeinFileRemoval id = AMA.modify (over Transaction \t@{ modelsToBeRemoved } -> t { modelsToBeRemoved = cons id modelsToBeRemoved })

type Url = String

-- | The RoleInstance is an instance of CouchdbServer$Repositories.
-- | Fails silently if either the url or the name is missing.
-- | RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Repositories.
-- | Execution of this function requires the user to have a SERVERADMIN account.
createCouchdbDatabase :: Array Url -> Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
createCouchdbDatabase databaseUrls databaseNames _ =
  try
    ( case head databaseUrls, head databaseNames of
        -- NOTE: misschien moet er een slash tussen
        Just databaseUrl, Just databaseName -> lift $ withDatabase (databaseUrl <> databaseName) (pure <<< const unit)
        _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#CreateCouchdbDatabase"

-- | Read-only check of a physical database, rather than its modelled registration.
databaseExists :: Array Url -> Array DatabaseName -> (RoleInstance ~~> Value)
databaseExists databaseUrls databaseNames _ =
  try
    ( ArrayT do
        case head databaseUrls, head databaseNames of
          Just databaseUrl, Just databaseName -> do
            exists <- lift $ CDB.databaseExists (databaseUrl <> databaseName)
            pure [ Value $ if exists then "true" else "false" ]
          _, _ -> lift $ throwError $ error "DatabaseExists: database URL and name are required"
    )
    >>= handleExternalFunctionError "model://perspectives.domains#Couchdb$DatabaseExists"

-- | Create a database with all views that are useful for retrieving role- and context instances
createEntitiesDatabase :: Array Url -> Array DatabaseName -> Array Namespace -> RoleInstance -> MonadPerspectivesTransaction Unit
createEntitiesDatabase databaseUrls databaseNames namespaces _ =
  try
    ( case head databaseUrls, head databaseNames of
        Just databaseUrl, Just databaseName -> do
          dbName <- pure (databaseUrl <> databaseName)
          lift $ withDatabase (databaseUrl <> databaseName)
            ( \_ -> do
                setRoleView dbName
                setRoleFromContextView dbName
                setContextView dbName
                setCredentialsView dbName
                setFiller2FilledView dbName
                setFilled2FillerView dbName
                setContext2RoleView dbName
                setRole2ContextView dbName
            )
          -- If databaseUrl is empty, we target a local (in-memory) PouchDB database.
          -- Otherwise we construct the public endpoint from namespace and database name.
          publicationTarget <- case databaseUrl, head namespaces of
            "", _ -> pure databaseName
            _, Just namespace -> pure ("https://" <> ensureSlash namespace <> ensureSlash databaseName)
            _, Nothing -> throwError (error "CreateEntitiesDatabase: namespace is required for non-empty databaseUrl")
          theworldid <- pure (ContextInstance $ "pub:" <> publicationTarget <> "#TheWorld")
          mtheWorld <- lift $ tryGetPerspectContext theworldid
          case mtheWorld of
            Nothing -> do
              -- We must take care to create TheWorld with PerspectivesUser being the public version of the system user,
              -- otherwise we'll end up with deltas that refer to the local instance of the system user.
              sysUser <- lift getPerspectivesUser
              void
                $ withPerspectivesUser (PerspectivesUser $ "pub:" <> publicationTarget <> "#" <> takeGuid (unwrap sysUser))
                    -- Notice that the deltas in the result of constructEmptyContext are not added to the Transaction yet.
                    -- This is what we want; we take a short route to creating a public instance of TheWorld here.
                    (void $ runExceptT $ constructEmptyContext theworldid theWorld "TheWorld" (PropertySerialization empty) Nothing)
              lift $ void $ saveEntiteit theworldid
            _ -> pure unit
        _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#CreateEntitiesDatabase"

  where
  -- An empty string is mapped to an empty string.
  -- All other strings are ensured to end with a slash.
  ensureSlash :: String -> String
  ensureSlash ns =
    if ns == "" then ns
    else case stripSuffix (Pattern "/") ns of
      Just _ -> ns
      Nothing -> ns <> "/"

  withPerspectivesUser :: forall a. PerspectivesUser -> MonadPerspectivesTransaction a -> MonadPerspectivesTransaction a
  withPerspectivesUser pu computation = do
    oldPu <- lift $ getPerspectivesUser
    void $ lift $ modify \s -> s { perspectivesUser = pu }
    r <- computation
    void $ lift $ modify \s -> s { perspectivesUser = oldPu }
    pure r

-- | RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Repositories.
-- | Execution of this function requires the user to have a SERVERADMIN account.
deleteCouchdbDatabase :: Array Url -> Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
deleteCouchdbDatabase databaseUrls databaseNames _ =
  try
    ( case head databaseUrls, head databaseNames of
        -- NOTE: misschien moet er een slash tussen
        Just databaseUrl, Just databaseName -> lift $ deleteDatabase (databaseUrl <> databaseName)
        _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#DeleteCouchdbDatabase"

-- | RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Repositories.
replicateContinuously :: Array Url -> Array Url -> Array DatabaseName -> Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
replicateContinuously databaseUrls couchdbUrls sources targets _ =
  try
    ( case head databaseUrls, head couchdbUrls, head sources, head targets of
        Just databaseUrl, Just couchdbUrl, Just source, Just target -> do
          -- The replication may have been configured before. Overwriting the document will lead to unexpected results.
          -- Stop replication first, then reconfigure.
          void $ lift $ CDB.endReplication databaseUrl source target
          usr <- lift $ getPerspectivesUser
          lift $ CDB.replicateContinuously
            usr
            databaseUrl
            (source <> "_" <> target)
            (couchdbUrl <> source)
            (couchdbUrl <> target)
            Nothing
        _, _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#ReplicateContinuously"

-- | RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Repositories.
endReplication :: Array Url -> Array DatabaseName -> Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
endReplication databaseUrls sources targets _ =
  try
    ( case head databaseUrls, head sources, head targets of
        Just databaseUrl, Just source, Just target -> void $ lift $ CDB.endReplication databaseUrl source target
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$EndReplication"

deleteDocument :: Array Url -> RoleInstance -> MonadPerspectivesTransaction Unit
deleteDocument url_ _ =
  try
    ( case head url_ of
        Just url -> case splitRepositoryFileUrl url of
          Nothing -> pure unit
          Just { database, document } -> lift $ void $ Persistence.deleteDocument database document Nothing
        _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$DeleteDocument"

-- | RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Accounts.
-- | Execution of this function requires the user to have a SERVERADMIN account.
createUser :: Array Url -> Array UserName -> Array Password -> RoleInstance -> MonadPerspectivesTransaction Unit
createUser databaseUrls userNames passwords _ =
  try
    ( case head databaseUrls, head userNames, head passwords of
        Just databaseurl, Just userName, Just password -> lift $ CDB.createUser databaseurl (user2couchdbuser userName) password []
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$CreateUser"

-- | RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Accounts.
-- | Execution of this function requires the user to have a SERVERADMIN account.
deleteUser :: Array Url -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
deleteUser databaseUrls userNames _ =
  try
    ( case head databaseUrls, head userNames of
        Just databaseurl, Just userName -> lift $ void $ CDB.deleteUser databaseurl (user2couchdbuser userName)
        _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$DeleteUser"

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a DATABASEADMIN or SERVERADMIN account.
updateSecurityDocument :: String -> (String -> SecurityDocument -> SecurityDocument) -> Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
updateSecurityDocument fname updater databaseUrls databaseNames userNames _ =
  try
    ( case head databaseUrls, head databaseNames, head userNames of
        Just databaseUrl, Just databaseName, Just userName -> lift $ do
          sdoc <- CDB.ensureSecurityDocument databaseUrl databaseName
          CDB.setSecurityDocument databaseUrl databaseName (updater userName sdoc)
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError ("model://perspectives.domains#Couchdb$" <> fname)

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a DATABASEADMIN or SERVERADMIN account.
makeAdminOfDb :: Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
makeAdminOfDb = updateSecurityDocument "MakeAdminOfDb" \userName (SecurityDocument r) -> SecurityDocument r { admins = { names: Just $ maybe [ unwrap $ user2couchdbuser userName ] (ARR.union [ unwrap $ user2couchdbuser userName ]) r.admins.names, roles: r.admins.roles } }

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a DATABASEADMIN or SERVERADMIN account.
removeAsAdminFromDb :: Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
removeAsAdminFromDb = updateSecurityDocument "RemoveAsAdminFromDb" \userName (SecurityDocument r) -> SecurityDocument r { admins = { names: ARR.delete (unwrap $ user2couchdbuser userName) <$> r.admins.names, roles: r.admins.roles } }

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a DATABASEADMIN or SERVERADMIN account.
makeMemberOf :: Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
makeMemberOf = updateSecurityDocument "MakeMemberOf" \userName (SecurityDocument r) -> SecurityDocument r { members = { names: Just (maybe [ unwrap $ user2couchdbuser userName ] (ARR.union [ unwrap $ user2couchdbuser userName ]) r.members.names), roles: r.members.roles } }

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a DATABASEADMIN or SERVERADMIN account.
removeAsMemberOf :: Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
removeAsMemberOf = updateSecurityDocument "RemoveAsMemberOf"
  \userName (SecurityDocument r) ->
    SecurityDocument r
      { members =
          { names: ARR.delete (unwrap $ user2couchdbuser userName) <$> r.members.names
          , roles: r.members.roles
          }
      }

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a SERVERADMIN account.
-- | Adds the database name as role name to the user document.
makeWritingMemberOf :: Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
makeWritingMemberOf databaseUrls databaseNames userNames _ =
  try
    ( case head databaseUrls, head databaseNames, head userNames of
        Just databaseUrl, Just databaseName, Just userName -> lift $ addRoleToUser databaseUrl (user2couchdbuser userName) databaseName
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$MakeWritingMemberOf"

-- | The RoleInstance is an instance of model:CouchdbManagement$Repository$Admin
-- | Execution of this function requires the user to have a SERVERADMIN account.
-- | Removes the database name as role name from the user document.
removeAsWritingMemberOf :: Array Url -> Array DatabaseName -> Array UserName -> RoleInstance -> MonadPerspectivesTransaction Unit
removeAsWritingMemberOf databaseUrls databaseNames userNames _ =
  try
    ( case head databaseUrls, head databaseNames, head userNames of
        Just databaseUrl, Just databaseName, Just userName -> lift $ removeRoleFromUser databaseUrl (user2couchdbuser userName) databaseName
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$RemoveAsWritingMemberOf"

-- | Any user can read the documents (and write them too, though we can restrict this by applying makeDatabaseWriteProtected).
-- | This involves removing both the `names` and the `roles` field from the members section (the admin section need not be changed).
-- | First execution of this function requires the user to have SERVERADMIN account.
-- | After that, a DATABASEADMIN may change it.
makeDatabasePublic :: Array Url -> Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
makeDatabasePublic databaseUrls databaseNames roleId =
  try
    ( lift $
        case head databaseUrls, head databaseNames of
          Just databaseUrl, Just databaseName -> do
            SecurityDocument sdoc <- CDB.ensureSecurityDocument databaseUrl databaseName
            CDB.setSecurityDocument
              databaseUrl
              databaseName
              ( SecurityDocument $ sdoc
                  { members =
                      { names: Just []
                      , roles: []
                      }
                  }
              )
          _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#MakeDatabasePublic"

-- | Only users who have a role that equals the name of the database can create, update or delete documents in it.
-- | This involves adding a validate_doc_update function.
-- | Execution of this function requires the user to have a DATABASEADMIN or SERVERADMIN account.
makeDatabaseWriteProtected :: Array Url -> Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
makeDatabaseWriteProtected databaseUrls databaseNames roleId =
  try
    ( lift $
        case head databaseUrls, head databaseNames of
          Just databaseUrl, Just databaseName -> void $ ensureDesignDoc (databaseUrl `concatenatePathSegments` databaseName) "writeprotection" (replace (Pattern "$$DATABASENAME$$") (Replacement databaseName) validate_doc_update)
          _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#MakeDatabaseWriteProtected"

  where
  -- This is a special version of ensureDesignDoc, created to add a validate_doc_update function.
  ensureDesignDoc :: forall f. DatabaseName -> DocumentName -> String -> MonadPouchdb f Revision_
  ensureDesignDoc dbName docname functionText = do
    (mddoc :: Maybe DesignDocument) <- tryGetDocument_ dbName ("_design/" <> docname)
    case mddoc of
      Nothing -> addDocument_ dbName
        ( DesignDocument
            { _id: "_design/" <> docname
            , _rev: Nothing
            , views: empty
            , validate_doc_update: Just functionText
            }
        )
        ("_design/" <> docname)
      Just (DesignDocument ddoc) -> addDocument_
        dbName
        (DesignDocument ddoc { validate_doc_update = Just functionText })
        ("_design/" <> docname)

type DocumentName = String

-- | Import the update function as a String.
-- | Customize for a given database by replacing the string $$DATABASENAME$$ with the actual database name.
foreign import validate_doc_update :: String

-- | The RoleInstance is an instance of model:CouchdbManagement$CouchdbServer$Accounts
resetPassword :: Array Url -> Array UserName -> Array Password -> RoleInstance -> MonadPerspectivesTransaction Unit
resetPassword databaseUrls userNames passwords _ =
  try
    ( case head databaseUrls, head userNames, head passwords of
        Just databaseUrl, Just userName, Just password -> lift $ CDB.setPassword databaseUrl (user2couchdbuser userName) password
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#ResetPassword"

-- | Add credentials to the current session. Once persisted in the User's local storage, they will be retrieved on each session.
-- | Notice that this function causes a change in PerspectivesState but not in the Perspectives Universe.
-- | The username MAY be with a storage scheme; we discard it.
addCredentials :: Array Url -> Array UserName -> Array Password -> RoleInstance -> MonadPerspectivesTransaction Unit
addCredentials urls usernames passwords _ =
  try
    ( case head urls, head usernames, head passwords of
        Just url, Just username, Just password -> lift $ Authentication.addCredentials url (takeGuid username) password
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#AddCredentials"

clearAndFillInvertedQueriesDatabase :: RoleInstance -> MonadPerspectivesTransaction Unit
clearAndFillInvertedQueriesDatabase _ = do
  modelsDb <- lift $ modelsDatabaseName
  lift $ clearInvertedQueriesDatabase
  { rows: allModels } <- lift $ Persistence.documentsInDatabase modelsDb Persistence.excludeDocs
  for_ allModels \{ id } -> reloadQueries modelsDb id
  where
  reloadQueries :: String -> String -> MonadPerspectivesTransaction Unit
  reloadQueries db modelFileName = do
    lift (getInvertedQueriesOfModel db modelFileName >>= saveInvertedQueries)

refreshRecoveryPoint_ :: Array DatabaseName -> Array String -> (RoleInstance ~~> Value)
refreshRecoveryPoint_ databaseNames lastSeqs _ =
  try
    ( case head databaseNames, head lastSeqs of
        Just databaseName, Just lastSeq -> lift $ lift $ Value <$> refreshRecoveryPoint databaseName lastSeq
        Just databaseName, Nothing -> lift $ lift $ Value <$> refreshRecoveryPoint databaseName ""
        _, _ -> pure $ Value ""
    )
    >>= handleExternalFunctionError "model://perspectives.domains#Couchdb$RefreshRecoveryPoint"

recoverFromRecoveryPoint_ :: Array DatabaseName -> RoleInstance -> MonadPerspectivesTransaction Unit
recoverFromRecoveryPoint_ databaseNames _ =
  try
    ( case head databaseNames of
        Just databaseName -> lift $ void $ recoverFromRecoveryPoint databaseName
        Nothing -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$RecoverFromRecoveryPoint"

-- | Moves all user data from local IndexedDB databases to a remote CouchDB server.
-- | Arguments: an array with the CouchDB base URL, an array with the admin user name,
-- | an array with the admin password.
-- | After a successful migration the state is updated so that subsequent database access goes
-- | to the remote server, and the URL and credentials are persisted in the key-value store so
-- | that the next startup of the PDR connects to the remote server.
-- | The key-value store (IndexedDB) itself – which holds the private cryptographic key – is
-- | never migrated; it always stays local.
moveDataToRemote :: Array String -> Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
moveDataToRemote urls userNames passwords _ =
  try
    ( case head urls, head userNames, head passwords of
        Just url, Just userName, Just password -> lift do
          saveMarkedResources
          systemId <- getSystemIdentifier
          authority <- case url2Authority url of
            Just value -> pure value
            Nothing -> throwError (error $ "MoveDataToRemote: invalid CouchDB URL " <> url)
          let credential = Credential userName password
          modify \s -> s { couchdbCredentials = insert authority credential (insert url credential s.couchdbCredentials) }
          let remoteEntities = url <> systemId <> "_entities"
          let remotePost = url <> systemId <> "_post"
          let remoteModels = url <> systemId <> "_models"
          let remoteInvertedQueries = url <> systemId <> "_invertedqueries"
          let deltastore = url <> systemId <> "_deltastore"
          let resourceversions = url <> systemId <> "_resourceversions"
          void ensureCausalEpoch
          causal <- causalDatabaseName
          quarantine <- quarantineDatabaseName
          void $ databaseInfo quarantine
          createDatabase remoteEntities
          createDatabase remotePost
          createDatabase remoteModels
          createDatabase remoteInvertedQueries
          createDatabase deltastore
          createDatabase (url <> causal)
          createDatabase (url <> quarantine)
          replicateDatabase (systemId <> "_entities") remoteEntities
          replicateDatabase (systemId <> "_post") remotePost
          replicateDatabase (systemId <> "_models") remoteModels
          replicateDatabase (systemId <> "_invertedqueries") remoteInvertedQueries
          replicateDatabase (systemId <> "_deltastore") deltastore
          replicateDatabase (systemId <> "_resourceversions") resourceversions
          replicateDatabase causal (url <> causal)
          replicateDatabase quarantine (url <> quarantine)
          modify \s -> s { couchdbUrl = Just url, databases = empty }
          liftAff $ idbSet "couchdbUrl" (write url)
          liftAff $ idbSet "userName" (write userName)
          liftAff $ idbSet "password" (write password)
        _, _, _ -> pure unit
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$MoveDataToRemote"

-- | Moves all user data from a remote CouchDB server back to local IndexedDB databases.
-- | The remote CouchDB URL and credentials are read from the current runtime state.
-- | After a successful migration the state is updated so that subsequent database access goes
-- | to local IndexedDB, and the URL and credentials are removed from the key-value store so
-- | that the next startup of the PDR uses local storage.
-- | The key-value store (IndexedDB) itself – which holds the private cryptographic key – is
-- | always local and is not affected.
moveDataToLocal :: RoleInstance -> MonadPerspectivesTransaction Unit
moveDataToLocal _ =
  try
    ( lift do
        mUrl <- getCouchdbBaseURL
        case mUrl of
          Nothing -> pure unit
          Just url -> do
            saveMarkedResources
            systemId <- getSystemIdentifier
            mcred <- getCouchdbCredentials
            case mcred of
              Nothing -> pure unit
              Just (Credential userName password) -> do
                void ensureCausalEpoch
                causal <- causalDatabaseName
                quarantine <- quarantineDatabaseName
                void $ databaseInfo quarantine
                replicateDatabase (url <> systemId <> "_entities") (systemId <> "_entities")
                replicateDatabase (url <> systemId <> "_post") (systemId <> "_post")
                replicateDatabase (url <> systemId <> "_models") (systemId <> "_models")
                replicateDatabase (url <> systemId <> "_invertedqueries") (systemId <> "_invertedqueries")
                replicateDatabase (url <> systemId <> "_deltastore") (systemId <> "_deltastore")
                replicateDatabase (url <> systemId <> "_resourceversions") (systemId <> "_resourceversions")
                replicateDatabase (url <> causal) causal
                replicateDatabase (url <> quarantine) quarantine
                modify \s -> s { couchdbUrl = Nothing, databases = empty }
                liftAff $ idbDel "couchdbUrl"
                liftAff $ idbDel "userName"
                liftAff $ idbDel "password"
    )
    >>= handleExternalStatementError "model://perspectives.domains#Couchdb$MoveDataToLocal"

-- uploadOldTranslation
-- Retrieve from the local DomeinFile the translation table.
-- Upload it to the repository DomeinFile of the corresponding model version.
-- Try to work from the versioned model uri: this shoulde be an argument to the function.
-- Make it an effect, using mkLibEffect1.
uploadOldTranslation :: Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
uploadOldTranslation modelUris _ = do
  case head modelUris of
    Nothing -> handleExternalStatementError "model://perspectives.domains#Couchdb$UploadOldTranslation"
      (Left (error "No model URI provided."))
    Just modelUri -> do
      -- Get the attachment "translation.json" from the local DomeinFile. It is just a resource.
      let unversionedModelName = unversionedModelUri modelUri
      moldTranslationTable <- lift $ getTranslationTable unversionedModelName
      case moldTranslationTable of
        Nothing -> warnInstall ("No translation table found for model URI: " <> modelUri)
        Just oldTranslationTable -> case (unsafePartial modelUri2ModelUrl modelUri) of
          { repositoryUrl, documentName } -> catchError
            do
              traceInstall ("Starting to upload old translation table for model URI: " <> modelUri)
              theFile <- liftEffect $ toFile "translationtable.json" "application/json" (unsafeToForeign $ writeJSON oldTranslationTable)
              mRev <- lift $ retrieveDocumentVersion repositoryUrl documentName
              void $ lift $ addAttachment
                repositoryUrl
                documentName
                mRev
                "translationtable.json"
                theFile
                (MediaType "application/json")
              infoInstall ("Successfully uploaded old translation table for model URI: " <> modelUri)
            \err -> warnInstall ("Failed to upload old translation table for model URI: " <> modelUri <> " with error: " <> show err)

-- | An Array of External functions. Each External function is inserted into the ExternalFunctionCache and can be retrieved
-- | with `Perspectives.External.HiddenFunctionCache.lookupHiddenFunction`.
externalFunctions :: Array (Tuple String HiddenFunctionDescription)
externalFunctions =
  [
    -- SERVERADMIN
    mkLibEffect2 "model://perspectives.domains#Couchdb$CreateCouchdbDatabase" True createCouchdbDatabase
  , mkLibFunc2 "model://perspectives.domains#Couchdb$DatabaseExists" True databaseExists
  , mkLibEffect3 "model://perspectives.domains#Couchdb$CreateEntitiesDatabase" True createEntitiesDatabase
  , mkLibEffect2 "model://perspectives.domains#Couchdb$DeleteCouchdbDatabase" True deleteCouchdbDatabase
  , mkLibEffect3 "model://perspectives.domains#Couchdb$CreateUser" True createUser
  , mkLibEffect2 "model://perspectives.domains#Couchdb$DeleteUser" True deleteUser
  , mkLibEffect3 "model://perspectives.domains#Couchdb$ResetPassword" True resetPassword
  , mkLibEffect3 "model://perspectives.domains#Couchdb$MakeWritingMemberOf" True makeWritingMemberOf
  , mkLibEffect3 "model://perspectives.domains#Couchdb$RemoveAsWritingMemberOf" True removeAsWritingMemberOf
  , mkLibFunc2 "model://perspectives.domains#Couchdb$RefreshRecoveryPoint" True refreshRecoveryPoint_
  , mkLibEffect1 "model://perspectives.domains#Couchdb$RecoverFromRecoveryPoint" True recoverFromRecoveryPoint_
  -- DATABASEADMIN
  , Tuple "model://perspectives.domains#Couchdb$MakeDatabasePublic" { func: unsafeCoerce makeDatabasePublic, nArgs: 2, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$MakeDatabaseWriteProtected" { func: unsafeCoerce makeDatabaseWriteProtected, nArgs: 2, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$MakeAdminOfDb" { func: unsafeCoerce makeAdminOfDb, nArgs: 3, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$RemoveAsAdminFromDb" { func: unsafeCoerce removeAsAdminFromDb, nArgs: 3, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$MakeMemberOf" { func: unsafeCoerce makeMemberOf, nArgs: 3, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$RemoveAsMemberOf" { func: unsafeCoerce removeAsMemberOf, nArgs: 3, isFunctional: True, isEffect: true }
  -- WRITINGMEMBER
  , Tuple "model://perspectives.domains#Couchdb$DeleteDocument" { func: unsafeCoerce deleteDocument, nArgs: 1, isFunctional: True, isEffect: true }
  -- Requires writing to the _replicator database
  , Tuple "model://perspectives.domains#Couchdb$ReplicateContinuously" { func: unsafeCoerce replicateContinuously, nArgs: 4, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$EndReplication" { func: unsafeCoerce endReplication, nArgs: 3, isFunctional: True, isEffect: true }
  -- Requires writing to the users model database.
  , Tuple "model://perspectives.domains#Couchdb$AddModelToLocalStore" { func: unsafeCoerce addModelToLocalStore_, nArgs: 1, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$RemoveModelFromLocalStore" { func: unsafeCoerce removeModelFromLocalStore, nArgs: 1, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$UpdateModel" { func: unsafeCoerce updateModel_, nArgs: 2, isFunctional: True, isEffect: true }

  -- These functions require read access to the users instances databases.
  , Tuple "model://perspectives.domains#Couchdb$RoleInstances" { func: unsafeCoerce roleInstancesFromCouchdb, nArgs: 1, isFunctional: Unknown, isEffect: false }
  , Tuple "model://perspectives.domains#Couchdb$ContextInstances" { func: unsafeCoerce contextInstancesFromCouchdb, nArgs: 1, isFunctional: Unknown, isEffect: false }
  , Tuple "model://perspectives.domains#Couchdb$PendingInvitations" { func: unsafeCoerce pendingInvitations, nArgs: 0, isFunctional: Unknown, isEffect: false }
  -- This requires no access to Couchdb.
  , Tuple "model://perspectives.domains#Couchdb$AddCredentials" { func: unsafeCoerce addCredentials, nArgs: 3, isFunctional: True, isEffect: true }
  , Tuple "model://perspectives.domains#Couchdb$ClearAndFillInvertedQueriesDatabase" { func: unsafeCoerce clearAndFillInvertedQueriesDatabase, nArgs: 0, isFunctional: True, isEffect: true }
  , mkLibEffect3 "model://perspectives.domains#Couchdb$MoveDataToRemote" True moveDataToRemote
  , Tuple "model://perspectives.domains#Couchdb$MoveDataToLocal" { func: unsafeCoerce moveDataToLocal, nArgs: 0, isFunctional: True, isEffect: true }
  , mkLibEffect1 "model://perspectives.domains#Couchdb$UploadOldTranslation" True uploadOldTranslation

  ]
