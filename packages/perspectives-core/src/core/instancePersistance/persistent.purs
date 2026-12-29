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

-- | Instances of contexts and roles (represented as PerspectContext and PerspectRol respectively) are stored in
-- | Couchdb. Before they are stored, and when they are retrieved, they are cached.
-- | On saving a document to Couchdb, it receives a Couchdb version parameter `_rev`.
-- | However, because of the way we serialise our data, we do not 'see' that parameter in our types when they are
-- | fetched and deserialized (Couchdb adds them to the outer JSON value, which is thrown away by generic
-- | deserialisation).
-- |
-- | Therefore we have added a `_rev` parameter to our types and on receiving a JSON document from Couchdb, we set
-- | the actual revision value (sent in the HTTP headers as well) in our data.
-- |
-- | Warning to implementers: in Couchdb you will therefore see **two** _rev parameters: an outer one with the
-- | correct version, and an inner one that is always one step behind.

module Perspectives.Persistent
  ( addAttachment
  , entitiesDatabaseName
  , entityExists
  , fetchEntiteit
  , getDomeinFile
  , getPerspectContext
  , getPerspectEntiteit
  , getPerspectRol
  , invertedQueryDatabaseName
  , modelDatabaseName
  , postDatabaseName
  , removeEntiteit
  , saveCachedEntiteit
  , saveEntiteit
  , saveEntiteit_
  , saveMarkedResources
  , saveMarkedResourcesOrFail
  , saveMarkedResourcesStrict
  , saveMarkedPublicResources
  , forceSaveRole
  , forceSaveDomeinFile
  , forceSaveContext
  , tryGetPerspectContext
  , tryGetPerspectEntiteit
  , tryGetPerspectRol
  , tryRemoveEntiteit
  , updateRevision
  ) where

import Prelude

import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Error.Class (try)
import Control.Monad.Except (catchError, throwError)
import Data.Array (catMaybes, cons, delete, elemIndex, filter, head, length, null)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.MediaType (MediaType)
import Data.Newtype (unwrap)
import Data.String.Regex (Regex, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Aff.AVar (AVar, empty, put, read, take)
import Effect.Aff.Class (liftAff)
import Effect.Exception (error, message)
import Persistence.Attachment (class Attachment)
import Perspectives.CoreTypes (class Persistent, IntegrityFix(..), IntegrityFixResult(..), MP, MonadPerspectives, ResourceToBeStored(..), addPublicResource, removeInternally, representInternally, resourceToBeStored, retrieveInternally, typeOfInstance)
import Perspectives.Couchdb (DeleteCouchdbDocument(..))
import Perspectives.DomeinFile (DomeinFile)
import Perspectives.InstanceRepresentation (PerspectContext, PerspectRol)
import Perspectives.Logging (errorPersistence, warnPersistence, warnResource)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (AttachmentName, AuthoritySource(..), MonadPouchdb, addDocument, deleteDocument, ensureAuthentication, getDocument, isOffLine, retrieveDocumentVersion, startsWithDatabaseEndpoint)
import Perspectives.Persistence.API (addAttachment) as P
import Perspectives.Persistence.State (getSystemIdentifier)
import Perspectives.Persistence.Types (resourceRepairAllowed, withFreshVariableBindings)
import Perspectives.PerspectivesState (getMissingResource)
import Perspectives.Representation.Class.Cacheable (Revision_, cacheEntity, changeRevision, readEntiteitFromCache, rev, setRevision, takeEntiteitFromCache, tryReadEntiteitFromCache)
import Perspectives.Representation.Class.Identifiable (identifier, identifier_)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, RoleInstance)
import Perspectives.ResourceIdentifiers (isInPublicScheme, isInRemoteScheme, resourceIdentifier2DocLocator, resourceIdentifier2WriteDocLocator)
import Perspectives.ResourceIdentifiers.Parser (ResourceIdentifier)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri, Stable)
import Simple.JSON (class WriteForeign)

fix :: Boolean
fix = true

doNotFix :: Boolean
doNotFix = false

getPerspectEntiteit :: forall a i. Attachment a => Persistent a i => Boolean -> i -> MonadPerspectives a
getPerspectEntiteit tryToFix id =
  do
    (av :: Maybe (AVar a)) <- retrieveInternally id
    case av of
      (Just avar) -> do
        pe <- liftAff $ read avar
        pure pe
      Nothing -> do
        if isInPublicScheme (unwrap id) then addPublicResource id
        else pure unit
        fetchEntiteit tryToFix id

entitiesDatabaseName :: forall f. MonadPouchdb f String
entitiesDatabaseName = getSystemIdentifier >>= pure <<< (_ <> "_entities")

postDatabaseName :: forall f. MonadPouchdb f String
postDatabaseName = getSystemIdentifier >>= pure <<< (_ <> "_post")

modelDatabaseName :: MonadPerspectives String
modelDatabaseName = getSystemIdentifier >>= pure <<< (_ <> "_models")

invertedQueryDatabaseName :: MonadPerspectives String
invertedQueryDatabaseName = getSystemIdentifier >>= pure <<< (_ <> "_invertedqueries")

getPerspectContext :: ContextInstance -> MP PerspectContext
getPerspectContext = getPerspectEntiteit fix

tryGetPerspectContext :: ContextInstance -> MonadPerspectives (Maybe PerspectContext)
tryGetPerspectContext id = tryGetPerspectEntiteit id

tryGetPerspectRol :: RoleInstance -> MonadPerspectives (Maybe PerspectRol)
tryGetPerspectRol id = tryGetPerspectEntiteit id

getPerspectRol :: RoleInstance -> MP PerspectRol
getPerspectRol = getPerspectEntiteit fix

-- | Argument should have form model:ModelName (not the new model:some.domain/ModelName form).
getDomeinFile :: ModelUri Stable -> MP (DomeinFile Stable)
getDomeinFile = getPerspectEntiteit doNotFix

tryGetPerspectEntiteit :: forall a i. Attachment a => Persistent a i => i -> MonadPerspectives (Maybe a)
tryGetPerspectEntiteit id = catchError ((getPerspectEntiteit doNotFix id) >>= (pure <<< Just))
  \e -> do
    -- logPerspectivesError (Custom $ show e)
    pure Nothing

entityExists :: forall a i. Attachment a => Persistent a i => i -> MonadPerspectives Boolean
entityExists id = catchError ((getPerspectEntiteit doNotFix id) >>= (pure <<< const true))
  \e -> do
    -- logPerspectivesError (Custom $ show e)
    pure false

-- | Remove from Couchdb if possible and remove from the cache, too.
removeEntiteit :: forall a i. Attachment a => Persistent a i => i -> MonadPerspectives a
removeEntiteit entId = do
  entiteit <- getPerspectEntiteit fix entId
  removeEntiteit_ entId entiteit

removeEntiteit_ :: forall a i. Persistent a i => i -> a -> MonadPerspectives a
removeEntiteit_ entId entiteit =
  ensureAuthentication (Resource $ unwrap entId) \_ -> do
    -- If on the list of items to be saved, remove!
    modify \s@{ entitiesToBeStored } -> s { entitiesToBeStored = delete (resourceToBeStored entiteit) entitiesToBeStored }
    case (rev entiteit) of
      Nothing -> removeInternally entId *> pure entiteit
      (Just rev) -> do
        void $ removeInternally entId
        { database, documentName } <- resourceIdentifier2WriteDocLocator (unwrap entId)
        void $ deleteDocument database documentName (Just rev)
        pure entiteit

tryRemoveEntiteit :: forall a i. Attachment a => Persistent a i => i -> MonadPerspectives Unit
tryRemoveEntiteit entId = do
  mentiteit <- tryGetPerspectEntiteit entId
  case mentiteit of
    Nothing -> pure unit
    Just entiteit -> void $ removeEntiteit_ entId entiteit

-- | Fetch the definition of a resource asynchronously. It will have the same version in cache as in Couchdb.
-- | This function must only be called when there is no AVar in cache to represent the resource.
-- | As an invariant side effect: there is either an AVar that holds the resource, or there is no AVar.
fetchEntiteit :: forall a i. Attachment a => Persistent a i => Boolean -> i -> MonadPerspectives a
fetchEntiteit tryToFix id = ensureAuthentication (Resource $ unwrap id) \_ ->
  catchError
    do
      { database, documentName } <- resourceIdentifier2DocLocator (unwrap id)
      doc <- getDocument database documentName
      -- Returns either the local database name or a URL.
      v <- representInternally id
      liftAff $ put doc v
      pure doc

    \e -> do
      if test decodingErrorRegex (show e) then do
        errorPersistence (show $ Custom ("fetchEntiteit: failed to decode resource " <> unwrap id <> ". Parser message: " <> show e))
        throwError $ error ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> " from couchdb.")
      -- A public resource is hosted elsewhere and may just not have been published yet, or be unreachable.
      -- Its absence says nothing about the integrity of local data, so we never try to fix references to it.
      else if isInPublicScheme (unwrap id) then do
        when tryToFix $ warnPersistence ("fetchEntiteit: failed to retrieve public resource " <> unwrap id <> ": " <> show e)
        throwError $ error ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> " from couchdb.")
      -- Try to fix by restoring the resource
      else if tryToFix then do
        repairAllowed <- resourceRepairAllowed
        unless repairAllowed
          $ throwError
          $ error ("fetchEntiteit: resource " <> unwrap id <> " is unavailable during restoration; references are retained.")
        offLine <- internetRequiredButMissing (unwrap id)
        if offLine then do
          errorPersistence (show $ Custom ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> ", but there is no internet. Will not try to fix."))
          throwError $ error ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> " from couchdb.")
        else do
          warnPersistence
            ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> " from couchdb: " <> show e)
          missingResourceAVar <- getMissingResource
          response <- liftAff empty
          liftAff $ put (Missing (typeOfInstance id) response) missingResourceAVar
          repair <- liftAff $ take response
          result <- withFreshVariableBindings repair
          case result of
            FixRestored -> do
              warnResource ("fetchEntiteit: resource " <> unwrap id <> " restored successfully, retrying fetch.")
              fetchEntiteit doNotFix id
            FixUnavailable -> do
              warnResource ("fetchEntiteit: resource " <> unwrap id <> " could not be restored; references are retained for later synchronization.")
              throwError $ error ("fetchEntiteit: resource " <> unwrap id <> " is not available yet; references are retained.")
            FixFailed s -> do
              errorPersistence (show $ Custom ("fetchEntiteit: cannot fix resource " <> unwrap id <> ": " <> s))
              throwError $ error ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> " from couchdb.")
      else
        throwError $ error ("fetchEntiteit: failed to retrieve resource " <> unwrap id <> " from couchdb.")
  where
  decodingErrorRegex :: Regex
  decodingErrorRegex = unsafeRegex "error in decoding result" noFlags

-- If the resource is in a scheme that requires an internet connection, 
-- and the connection is not available, we cannot fix the references.
-- We do not want to throw an exception, as this is a normal situation.
-- Instead, we want to notify the user that, being offline, some resources cannot be accessed.
internetRequiredButMissing :: ResourceIdentifier -> MonadPerspectives Boolean
internetRequiredButMissing s =
  if isInRemoteScheme s then liftAff isOffLine
  else if isInPublicScheme s then do
    { database } <- resourceIdentifier2DocLocator s
    if startsWithDatabaseEndpoint database then liftAff isOffLine
    else pure false
  else pure false

-- | Saves a previously cached entity.
-- | NOTE: the entity may not be saved immediately, due to the scheme of periodic saving.
saveEntiteit :: forall a i. Attachment a => WriteForeign a => Persistent a i => i -> MonadPerspectives a
saveEntiteit id = saveEntiteit__ id Nothing

-- | Saves the given entity to the database and puts it, with a correct (new) revision,
-- | in the cache, assuming the current revision of the entiteit equals that in the database.
-- | NOTE: the entity may not be saved immediately, due to the scheme of periodic saving.
saveEntiteit_ :: forall a i. Attachment a => WriteForeign a => Persistent a i => i -> a -> MonadPerspectives a
saveEntiteit_ entId entiteit = saveEntiteit__ entId (Just entiteit)

-- | Ensures that the entity is in cache and schedules it for saving to the database.
-- | This is the only function that adds to `entitiesToBeStored`.
saveEntiteit__ :: forall a i. Attachment a => WriteForeign a => Persistent a i => i -> Maybe a -> MonadPerspectives a
saveEntiteit__ entId mentiteit = do
  case mentiteit of
    -- In this case, we might have an entity in cache. As we want to return the entity,
    -- try to retrieve it. If not present, fails with an error.
    Nothing -> do
      a <- readEntiteitFromCache entId
      modify \s@{ entitiesToBeStored } ->
        if isJust $ elemIndex (resourceToBeStored a) entitiesToBeStored then s
        else s { entitiesToBeStored = cons (resourceToBeStored a) entitiesToBeStored }
      -- The version might be updated in the caching process.
      pure a
    Just a -> do
      -- In this case, we want to replace the entity in cache with the one passed in as the second argument
      -- and schedule it to be saved to the database.
      a' <- cacheEntity entId a
      -- Now add to the items to be saved.
      modify \s@{ entitiesToBeStored } ->
        if isJust $ elemIndex (resourceToBeStored a) entitiesToBeStored then s
        else s { entitiesToBeStored = cons (resourceToBeStored a) entitiesToBeStored }
      -- The version might be updated in the caching process.
      liftAff $ read a'

forceSaveRole :: RoleInstance -> MonadPerspectives Unit
forceSaveRole rid = forceSaveEntiteit (Rle rid) rid

forceSaveContext :: ContextInstance -> MonadPerspectives Unit
forceSaveContext cid = forceSaveEntiteit (Ctxt cid) cid

forceSaveDomeinFile :: ModelUri Stable -> MonadPerspectives Unit
forceSaveDomeinFile dfid = forceSaveEntiteit (Dfile dfid) dfid

-- | Guarantees that
-- | There is no entity in cache or if it is, it is equal to the entity in the database, and
-- | The entity is not waiting to be saved.
forceSaveEntiteit :: forall a i. Attachment a => WriteForeign a => Persistent a i => ResourceToBeStored -> i -> MonadPerspectives Unit
forceSaveEntiteit r entId = do
  mentiteit <- tryReadEntiteitFromCache entId
  case mentiteit of
    Nothing -> modify \s -> s { entitiesToBeStored = delete r s.entitiesToBeStored }
    Just entiteit -> void $ saveCachedEntiteit r entId

-- | Failed saves remain queued for a later persistence pass.
saveMarkedResources :: MonadPerspectives Unit
saveMarkedResources = gets _.entitiesToBeStored >>= saveResources

-- | Flush marked resources without hiding failures; this does not quiesce concurrent writers.
saveMarkedResourcesStrict :: MonadPerspectives Unit
saveMarkedResourcesStrict = do
  saveMarkedResourcesOrFail
  remaining <- gets _.entitiesToBeStored
  unless (null remaining)
    $ throwError
    $ error "Cannot complete the persistence flush: resources remain marked for saving"

-- | Tries to save every resource that is marked at this moment, then fails if any of them could not be saved.
saveMarkedResourcesOrFail :: MonadPerspectives Unit
saveMarkedResourcesOrFail = do
  results <- gets _.entitiesToBeStored >>= traverse \rs -> try (saveResource rs) <#> either (Just <<< Tuple rs) (const Nothing)
  let failures = catMaybes results
  for_ failures \(Tuple rs e) -> warnPersistence ("Could not save resource " <> show rs <> " because: " <> show e)
  case head failures of
    Nothing -> pure unit
    Just (Tuple _ e) -> throwError $ error $ show (length failures) <> " changed items could not be saved: " <> message e

-- | Saves only the marked resources in the public scheme. Peers learn about public resources through
-- | transactions; these resources should be retrievable by the time such a transaction arrives.
-- | Failed saves remain queued for a later persistence pass.
saveMarkedPublicResources :: MonadPerspectives Unit
saveMarkedPublicResources = gets _.entitiesToBeStored >>= saveResources <<< filter isPublic
  where
  isPublic :: ResourceToBeStored -> Boolean
  isPublic (Ctxt c) = isInPublicScheme (unwrap c)
  isPublic (Rle r) = isInPublicScheme (unwrap r)
  isPublic (Dfile _) = false

saveResources :: Array ResourceToBeStored -> MonadPerspectives Unit
saveResources toBeSaved =
  for_ toBeSaved \(rs :: ResourceToBeStored) ->
    try (saveResource rs) >>= case _ of
      Left e -> do
        warnPersistence ("Could not save resource " <> show rs <> " because: " <> show e)
      _ -> pure unit

saveResource :: ResourceToBeStored -> MonadPerspectives Unit
saveResource rs = case rs of
  Ctxt c -> void $ saveCachedEntiteit rs (c :: ContextInstance)
  Rle r -> void $ saveCachedEntiteit rs (r :: RoleInstance)
  Dfile d -> void $ saveCachedEntiteit rs (d :: ModelUri Stable)

-- | Assumes the entity a has been cached. 
-- | In case saving the resource fails, the (entity) cache is restored.
-- | If the entity is not in cache, it remains in the queue waiting to be saved (it may arrive from a peer).
-- | This is the only function that removes items from `entitiesToBeStored`.
saveCachedEntiteit :: forall a i. Attachment a => WriteForeign a => Persistent a i => ResourceToBeStored -> i -> MonadPerspectives a
saveCachedEntiteit r entId = do
  entiteit <- takeEntiteitFromCache entId
  mresult <- catchError
    ( do
        -- The cache is now blocked, so there is no way to modify the entity. It may be decached; but we have the modified entity in our hands, here.
        { database, documentName } <- resourceIdentifier2WriteDocLocator (unwrap $ identifier entiteit)
        try $ addDocument database entiteit documentName
    )
    ( \e -> do
        void $ cacheEntity (identifier entiteit) entiteit
        throwError e
    )
  case mresult of
    Left e -> do
      void $ cacheEntity (identifier entiteit) entiteit
      throwError e
    Right (rev :: Revision_) -> do
      entiteit' <- pure (changeRevision rev entiteit)
      void $ cacheEntity (identifier entiteit) entiteit'
      modify \s -> s { entitiesToBeStored = delete r s.entitiesToBeStored }
      pure entiteit'

-- | Updates the revision in cache (no change to the version in database).
-- | Version is taken from the local models database, not from the repository!
updateRevision :: forall a i. Persistent a i => i -> MonadPerspectives Unit
updateRevision entId = do
  { database, documentName } <- resourceIdentifier2WriteDocLocator (unwrap entId)
  revision <- retrieveDocumentVersion database documentName
  setRevision entId revision

-----------------------------------------------------------
-- ADDATTACHMENT
-----------------------------------------------------------
-- | Requires a revision if the document exists prior to adding the attachment.
-- | Side effects:
-- |    * all cached resources that are marked for storing in the database are actually stored;
-- |    * the resource is removed from its cache.
-- | The revision of the document changes if an attachment is added succesfully. By removing it from the cache,
-- | we make sure to take that into account.
addAttachment :: forall a i attachmentType. Attachment a => Persistent a i => i -> AttachmentName -> attachmentType -> MediaType -> MonadPerspectives Boolean
addAttachment i attachmentName attachment mimetype = do
  saveMarkedResources
  -- The resource identified by i is now in Couchdb and the revision number in cache equals that in couchdb.
  a :: a <- getPerspectEntiteit fix i
  { database, documentName } <- resourceIdentifier2DocLocator (identifier_ a)
  DeleteCouchdbDocument { ok } <- P.addAttachment database documentName (rev a) attachmentName attachment mimetype
  -- The document in Couchdb now has a higher revision (unless the operation failed, which throws an exception not caught here).
  -- Remove the document from the cache, so it will be retrieved again before it can be used - including the new revision and attachments.
  void $ removeInternally i
  pure $ maybe false identity ok
