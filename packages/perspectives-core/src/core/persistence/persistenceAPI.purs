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

module Perspectives.Persistence.API
  ( Keys(..)
  , addDocuments
  , getViewWithDocs
  , module Perspectives.Persistence.API
  , module Perspectives.Persistence.Authentication
  , module Perspectives.Persistence.Types
  ) where

import Prelude

import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as AJ
import Control.Alt ((<|>))
import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Except (runExcept)
import Control.Promise (Promise, toAffE)
import Control.Promise as Promise
import Data.Array.NonEmpty (index)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..), fromJust)
import Data.MediaType (MediaType)
import Data.Nullable (Nullable, toNullable)
import Data.String.Regex (Regex, match, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, catchError, error, throwError)
import Effect.Aff.Class (liftAff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, EffectFn6, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4)
import Foreign (F, Foreign, unsafeToForeign)
import Foreign.Object (Object, delete, empty, insert, lookup, toUnfoldable)
import Partial.Unsafe (unsafePartial)
import Persistence.Attachment (class Attachment)
import Perspectives.Couchdb (DeleteCouchdbDocument(..), PutCouchdbDocument(..), ViewDocResult(..), ViewDocResultRow(..), ViewResult(..), ViewResultRow(..), onAccepted, onAccepted_)
import Perspectives.Couchdb.Revision (class Revision, Revision_, changeRevision)
import Perspectives.Identifiers (url2Authority)
import Perspectives.Persistence.Authentication (AuthoritySource(..), authenticatedUrlRequest, ensureAuthentication, getCredentials)
import Perspectives.Persistence.DatabaseInfo (databaseInfoImpl)
import Perspectives.Persistence.Errors (handleNotFound, handlePouchError, parsePouchError)
import Perspectives.Persistence.RunEffectAff (runEffectFnAff1, runEffectFnAff2, runEffectFnAff3, runEffectFnAff4, runEffectFnAff6)
import Perspectives.Persistence.State (getCouchdbBaseURL)
import Perspectives.Persistence.Types (AttachmentName, CouchdbUrl, Credential(..), DatabaseName, DocumentName, DocumentWithRevision, MonadPouchdb, Password, PouchError, PouchdbDatabase, PouchdbExtraState, PouchdbState, PouchdbUser, SystemIdentifier, Url, UserName, ViewName, decodePouchdbUser', encodePouchdbUser', readPouchError)
import Simple.JSON (class ReadForeign, class WriteForeign, read, read', write)

-----------------------------------------------------------
-- CREATE DATABASE
-----------------------------------------------------------
-- | Creates a new Pouchdb db object and adds it to PouchdbState with the given name as key.
-- | If PouchdbState contains a couchdbUrl, creates a database on that endpoint.
-- | If dbname is a full url, creates a database on that endpoint.
-- | Ensures authentication for non-pouchdb databases.
-- | Database names must comply to rules given in https://docs.couchdb.org/en/stable/api/database/common.html#db
createDatabase :: forall f. DatabaseName -> MonadPouchdb f Unit
createDatabase dbname = withDatabase dbname (pure <<< const unit)

-- | Create a PouchDB connector and store it in state under the given name. No auth, no existence guarantee.
createDatabaseConnector :: forall f. DatabaseName -> MonadPouchdb f Unit
createDatabaseConnector dbname =
  if startsWithDatabaseEndpoint dbname then do
    credentials <- connectorCredentials dbname
    pdb <- liftEffect $ runEffectFn3 createDatabaseImpl dbname credentials.username credentials.password
    modify \(s@{ databases }) -> s { databases = insert dbname pdb databases }
  else do
    mprefix <- getCouchdbBaseURL
    case mprefix of
      Nothing -> do
        pdb <- liftEffect $ runEffectFn3 createDatabaseImpl dbname nullConnectorCredentials.username nullConnectorCredentials.password
        modify \(s@{ databases }) -> s { databases = insert dbname pdb databases }
      Just prefix -> do
        credentials <- connectorCredentials prefix
        pdb <- liftEffect $ runEffectFn4 createRemoteDatabaseImpl dbname prefix credentials.username credentials.password
        modify \(s@{ databases }) -> s { databases = insert dbname pdb databases }

  where
  connectorCredentials :: String -> MonadPouchdb f { username :: Nullable UserName, password :: Nullable Password }
  connectorCredentials url = case url2Authority url of
    Nothing -> pure nullConnectorCredentials
    Just authority -> getCredentials authority >>= case _ of
      Nothing -> pure nullConnectorCredentials
      Just (Credential username password) -> pure { username: toNullable (Just username), password: toNullable (Just password) }

  nullConnectorCredentials :: { username :: Nullable UserName, password :: Nullable Password }
  nullConnectorCredentials = { username: toNullable Nothing, password: toNullable Nothing }

-- | PUT the database URL once to ensure it exists. Accept 201 (created) and 412 (already exists).
createRemoteDatabaseIfMissing :: forall f. DatabaseName -> MonadPouchdb f Unit
createRemoteDatabaseIfMissing dbUrl = do
  rq <- authenticatedUrlRequest dbUrl
  res <- liftAff $ AJ.request $ rq
    { method = Left PUT
    , url = dbUrl
    , content = Nothing
    }
  onAccepted
    res
    [ StatusCode 201, StatusCode 202, StatusCode 412 ]
    "createRemoteDatabaseIfMissing"
    (\_ -> pure unit)

endpointRegex :: Regex
endpointRegex = unsafeRegex "^https?" noFlags

startsWithDatabaseEndpoint :: DatabaseName -> Boolean
startsWithDatabaseEndpoint = test endpointRegex

-- | Creates a remote database or a local database, depending on whether the first argument is an Url or not.
foreign import createDatabaseImpl
  :: EffectFn3
       String
       (Nullable UserName)
       (Nullable Password)
       PouchdbDatabase

foreign import createRemoteDatabaseImpl
  :: EffectFn4
       DatabaseName
       CouchdbUrl
       (Nullable UserName)
       (Nullable Password)
       PouchdbDatabase

foreign import basicAuthenticationHeader :: UserName -> Password -> Nullable String

-----------------------------------------------------------
-- DELETE DATABASE
-----------------------------------------------------------
-- | Deletes the database, if it exists.
-- | NOTE that due to the way Pouchdb is implemented, if the database does not yet exist
-- | this function will create it first and then delete it.
deleteDatabase :: forall f. DatabaseName -> MonadPouchdb f Unit
deleteDatabase dbName = withDatabase dbName
  \db -> do
    modify \(s@{ databases }) -> s { databases = delete dbName databases }
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ deleteDatabaseImpl db
        case (read f) of
          Left e -> throwError $ error ("deleteDatabase: error in decoding result: " <> show e)
          Right ({ ok } :: { ok :: Boolean }) ->
            if ok then pure unit
            else throwError $ error ("deleteDatabase did not succeed in deleting '" <> dbName <> "'.")
      -- Convert the incoming message to a PouchError type.
      (handlePouchError "deleteDatabase" dbName)

foreign import deleteDatabaseImpl :: PouchdbDatabase -> EffectFnAff Foreign

-----------------------------------------------------------
-- ENSUREDATABASE
-----------------------------------------------------------

-----------------------------------------------------------
-- WITHDATABASE
-----------------------------------------------------------
-- | Provides the PouchdbDatabase to the function in MonadPouchdb.
-- | Ensures authentication.
withDatabase
  :: forall f a
   . DatabaseName
  -> (PouchdbDatabase -> MonadPouchdb f a)
  -> MonadPouchdb f a
withDatabase dbName fun = withDatabaseConnector dbName \db -> do
  ensureDatabaseExists dbName
  fun db

-- | Open a connector under authentication without creating a remote database.
withDatabaseConnector
  :: forall f a
   . DatabaseName
  -> (PouchdbDatabase -> MonadPouchdb f a)
  -> MonadPouchdb f a
withDatabaseConnector dbName fun = do
  if startsWithDatabaseEndpoint dbName then ensureAuthentication (Url dbName)
    ( \_ -> do
        db <- connector
        fun db
    )
  else do
    mprefix <- getCouchdbBaseURL
    case mprefix of
      Nothing -> do
        db <- connector
        fun db
      Just prefix -> ensureAuthentication (Authority prefix)
        ( \_ -> do
            db <- connector
            fun db
        )

  where

  connector :: MonadPouchdb f PouchdbDatabase
  connector = do
    mdb <- gets \{ databases } -> lookup dbName databases
    case mdb of
      Nothing -> do
        createDatabaseConnector dbName
        db <- gets \{ databases } -> unsafePartial $ fromJust $ lookup dbName databases
        pure db
      Just db -> pure db

foreign import ensureDatabaseInfoImpl :: PouchdbDatabase -> EffectFnAff Foreign

-- | Call only after all users of the cached connectors have stopped.
-- | Closed connectors are removed; failures remain cached so shutdown can retry.
closeCachedDatabaseConnectors :: forall f. MonadPouchdb f Unit
closeCachedDatabaseConnectors = do
  databases <- gets _.databases
  for_ (toUnfoldable databases :: Array (Tuple String PouchdbDatabase)) \(Tuple name db) -> do
    liftAff $ fromEffectFnAff $ closeDatabaseImpl db
    modify \s -> s { databases = delete name s.databases }

foreign import closeDatabaseImpl :: PouchdbDatabase -> EffectFnAff Unit

-- | Check a remote database once per connector, rechecking after an HTTP 404.
-- | For local/IndexedDB, this is a no-op.
ensureDatabaseExists :: forall f. DatabaseName -> MonadPouchdb f Unit
ensureDatabaseExists dbName = do
  let isUrl = startsWithDatabaseEndpoint dbName
  dbUrl <-
    if isUrl then pure dbName
    else do
      mprefix <- getCouchdbBaseURL
      case mprefix of
        Nothing -> pure ""
        Just prefix -> pure (prefix <> dbName)
  if dbUrl == "" then pure unit
  else do
    mdb <- gets \{ databases } -> lookup dbName databases
    case mdb of
      Nothing -> pure unit
      Just db -> do
        infoOk <- catchError
          do
            _ <- liftAff $ fromEffectFnAff $ ensureDatabaseInfoImpl db
            pure true
          \e -> do
            ({ status } :: PouchError) <- parsePouchError "databaseInfo" dbUrl e
            case status of
              Just 404 -> pure false
              _ -> throwError e
        if infoOk then pure unit
        else do
          -- Try to create and then re-probe once.
          createRemoteDatabaseIfMissing dbUrl
          _ <- liftAff $ fromEffectFnAff $ ensureDatabaseInfoImpl db
          pure unit

-----------------------------------------------------------
-- DATABASEINFO
-----------------------------------------------------------
type DatabaseInfo =
  { db_name :: DatabaseName
  , doc_count :: Int
  }

-- This is only used in Main when clearing the local models database, in setupPerspectivesInCouchdb
-- and in createUserDatabases.
databaseInfo :: forall f. DatabaseName -> MonadPouchdb f DatabaseInfo
databaseInfo dbName = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ databaseInfoImpl db
      case (read f) of
        Left e -> throwError $ error ("databaseInfo: error in decoding result: " <> show e)
        Right info -> pure info
    -- Convert the incoming message to a PouchError type.
    (handlePouchError "databaseInfo" dbName)

-----------------------------------------------------------
-- COMPACTDATABASE
-----------------------------------------------------------
compactDatabase :: forall f. DatabaseName -> MonadPouchdb f Unit
compactDatabase dbName = withDatabase dbName
  \db -> do
    _ <- liftAff $ fromEffectFnAff $ runEffectFnAff1 compactDatabaseImpl db
    _ <- liftAff $ fromEffectFnAff $ runEffectFnAff1 viewCleanupImpl db
    pure unit

foreign import compactDatabaseImpl :: EffectFn1 PouchdbDatabase Foreign
foreign import viewCleanupImpl :: EffectFn1 PouchdbDatabase Foreign

-----------------------------------------------------------
-- CLEANUPDELETEDDOCS
-----------------------------------------------------------
-- cleanupDatabase :: forall f. DatabaseName -> MonadPouchdb f Unit
cleanupDeletedDocs :: forall f. DatabaseName -> MonadPouchdb f Int
cleanupDeletedDocs dbName = do
  nrOfKeptDocuments <- liftAff $ Promise.toAffE $ cleanupDeletedDocs_ dbName
  -- cleanupDeletedDocs_ destroys and recreates the underlying in-memory database.
  -- Any connector cached in state now points to the destroyed store; remove it
  -- so that the next withDatabase call creates a fresh connector.
  modify \(s@{ databases }) -> s { databases = delete dbName databases }
  pure nrOfKeptDocuments

cleanupDeletedDocs_ :: DatabaseName -> Effect (Promise.Promise Int)
cleanupDeletedDocs_ = runEffectFn1 cleanupDeletedDocsImpl

foreign import cleanupDeletedDocsImpl
  :: EffectFn1
       DatabaseName
       (Promise.Promise Int)

-----------------------------------------------------------
-- REFRESHRECOVERYPOINT
-----------------------------------------------------------
-- | Refreshes the recovery point for the database.
-- | Creates the recovery point database if it doesn't exist. 
-- | It will be created with the same name as the database, but with a suffix of "-recovery".
-- | Accepts the `last_seq` parameter to specify the last sequence number to be used for the recovery point.
refreshRecoveryPoint :: forall f. DatabaseName -> String -> MonadPouchdb f String
refreshRecoveryPoint dbName lastSeq = withDatabase dbName
  \origin -> withDatabase (dbName <> "-recovery")
    \recovery -> do
      do
        liftAff $ fromEffectFnAff $ runEffectFnAff3 replicateOnce origin recovery lastSeq

foreign import replicateOnce
  :: EffectFn3
       PouchdbDatabase
       PouchdbDatabase
       String
       String

-----------------------------------------------------------
-- REPLICATEDATABASE
-----------------------------------------------------------
-- | Replicates a database identified by sourceDbName to a database identified by targetDbName.
-- | Both names may be local PouchDB names or full http(s) URLs for CouchDB.
-- | Credentials may be embedded in the URL as ******host:port/dbname.
-- | The target database is created if it does not yet exist.
replicateDatabase :: forall f. DatabaseName -> DatabaseName -> MonadPouchdb f Unit
replicateDatabase sourceDbName targetDbName =
  liftAff $ fromEffectFnAff $ runEffectFnAff2 replicateDatabaseImpl sourceDbName targetDbName

foreign import replicateDatabaseImpl
  :: EffectFn2
       DatabaseName
       DatabaseName
       Unit

-- | Replicate without resumable checkpoints and reject partial document writes.
replicateDatabaseChecked :: forall f. DatabaseName -> DatabaseName -> MonadPouchdb f Unit
replicateDatabaseChecked sourceDbName targetDbName =
  liftAff $ fromEffectFnAff $ runEffectFnAff2 replicateDatabaseCheckedImpl sourceDbName targetDbName

foreign import replicateDatabaseCheckedImpl
  :: EffectFn2
       DatabaseName
       DatabaseName
       Unit

-----------------------------------------------------------
-- RECOVERFROMRECOVERYPOINT
-----------------------------------------------------------
recoverFromRecoveryPoint :: forall f. DatabaseName -> MonadPouchdb f String
recoverFromRecoveryPoint dbName = withDatabase dbName
  \origin -> withDatabase (dbName <> "-recovery")
    \recovery -> do
      do
        liftAff $ fromEffectFnAff $ runEffectFnAff3 replicateOnce recovery origin ""

-----------------------------------------------------------
-- DOCUMENTSINDATABASE
-----------------------------------------------------------
includeDocs :: Boolean
includeDocs = true

excludeDocs :: Boolean
excludeDocs = false

-- | Argument `dbName` may be an url identifying a Couchdb database.
documentsInDatabase :: forall f. DatabaseName -> Boolean -> MonadPouchdb f PouchdbAllDocs
documentsInDatabase dbName include_docs = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 documentsInDatabaseImpl db (unsafeToForeign { include_docs })
      case (read f) of
        Left e -> throwError $ error ("documentsInDatabase: error in decoding result: " <> show e)
        Right r -> pure r
    -- Convert the incoming message to a PouchError type.
    (handlePouchError "documentsInDatabase" dbName)

-- | Retrieve all documents whose IDs fall within the given [startkey, endkey] range.
-- | This uses PouchDB's allDocs with startkey/endkey options.
-- | Documents are returned sorted by ID and include their full content.
documentsInRange :: forall f. DatabaseName -> String -> String -> MonadPouchdb f PouchdbAllDocs
documentsInRange dbName startkey endkey = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 documentsInDatabaseImpl db (unsafeToForeign { include_docs: true, startkey, endkey })
      case (read f) of
        Left e -> throwError $ error ("documentsInRange: error in decoding result: " <> show e)
        Right r -> pure r
    (handlePouchError "documentsInRange" dbName)

-- | Like documentsInRange, but bound the number of rows read from PouchDB.
documentsInRangeLimited :: forall f. DatabaseName -> String -> String -> Int -> MonadPouchdb f PouchdbAllDocs
documentsInRangeLimited dbName startkey endkey limit
  | limit <= 0 = throwError $ error "documentsInRangeLimited: limit must be positive"
  | otherwise = withDatabase dbName
      \db -> catchError
        do
          f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 documentsInDatabaseImpl db (unsafeToForeign { include_docs: true, startkey, endkey, limit })
          case read f of
            Left e -> throwError $ error ("documentsInRangeLimited: error in decoding result: " <> show e)
            Right r -> pure r
        (handlePouchError "documentsInRangeLimited" dbName)

-- | The options parameter is Foreign because PouchDB's allDocs accepts many different option combinations.
foreign import documentsInDatabaseImpl :: EffectFn2 PouchdbDatabase Foreign Foreign

type Rev = { rev :: String }
type PouchdbAllDocs =
  { offset :: Int
  , rows :: Array { id :: String, value :: Rev, doc :: Maybe Foreign }
  , total_rows :: Int
  , update_seq :: Maybe Int
  }

-----------------------------------------------------------
-- ADD DOCUMENT
-----------------------------------------------------------
-- | Creates the database if it does not exist.
-- | Creates the document in the database.
-- | Returns the new revision.
-- | Authentication ensured.
addDocument :: forall d f. Attachment d => WriteForeign d => Revision d => DatabaseName -> d -> DocumentName -> MonadPouchdb f Revision_
addDocument dbName doc docName = withDatabase dbName
  \db -> do
    doc' <- pure $ write doc
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 addDocumentImpl db doc' withoutForce
        case PutCouchdbDocument <$> (read f) of
          Left e -> throwError $ error ("addDocument: error in decoding result: " <> show e)
          Right (PutCouchdbDocument { rev }) -> pure rev
      \e -> do
        ({ status, message } :: PouchError) <- parsePouchError "addDocument" docName e
        case status of
          -- Preserve the existing last-writer-wins policy without creating revision branches.
          Just 409 -> resolveDocumentConflict dbName doc docName
          -- The database may have been recreated while the cached entity retained its old revision.
          Just 404 -> resolveDocumentConflict dbName doc docName
          -- Promise rejected otherwise. Convert the incoming message to a PouchError type.
          _ -> handlePouchError "addDocument" docName e

-- | Similar to addDocument but without the requirement that d is an instance of Revision.
addDocument_ :: forall d f. WriteForeign d => DatabaseName -> d -> DocumentName -> MonadPouchdb f Revision_
addDocument_ dbName doc docName = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 addDocumentImpl db (write doc) withoutForce
      case PutCouchdbDocument <$> (read f) of
        Left e -> throwError $ error ("addDocument: error in decoding result: " <> show e)
        Right (PutCouchdbDocument { rev }) -> pure rev
    -- Promise rejected. Convert the incoming message to a PouchError type.
    (handlePouchError "addDocument_" docName)

-- | Write a document and its complete set of attachments in one revision-checked operation.
putDocumentWithAttachments :: forall d f. WriteForeign d => DatabaseName -> d -> DocumentName -> Object { content_type :: String, data :: Foreign } -> MonadPouchdb f Revision_
putDocumentWithAttachments dbName doc docName attachments = withDatabase dbName \db -> catchError
  ( do
      document <- liftEffect $ runEffectFn2 withAttachmentsImpl (write doc) attachments
      result <- liftAff $ fromEffectFnAff $ runEffectFnAff3 addDocumentImpl db document withoutForce
      case PutCouchdbDocument <$> read result of
        Left e -> throwError $ error ("putDocumentWithAttachments: error decoding result: " <> show e)
        Right (PutCouchdbDocument { rev }) -> pure rev
  )
  (handlePouchError "putDocumentWithAttachments" docName)

foreign import withAttachmentsImpl :: EffectFn2 Foreign (Object { content_type :: String, data :: Foreign }) Foreign

foreign import addDocumentImpl :: EffectFn3 PouchdbDatabase Foreign Boolean Foreign

resolveDocumentConflict :: forall d f. WriteForeign d => Revision d => DatabaseName -> d -> DocumentName -> MonadPouchdb f Revision_
resolveDocumentConflict dbName doc docName = withDatabase dbName \db -> do
  current <- catchError
    do
      raw <- liftAff $ fromEffectFnAff $ runEffectFnAff3 getDocumentWithConflictsImpl db docName true
      case read raw of
        Left e -> throwError $ error ("resolveDocumentConflict: error in decoding current document: " <> show e)
        Right (stored :: { _rev :: String, _conflicts :: Maybe (Array String) }) -> pure $ Just stored
    (handleNotFound "resolveDocumentConflict" docName)
  let currentRevision = _._rev <$> current
  catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 addDocumentImpl db (write $ changeRevision currentRevision doc) withoutForce
      case PutCouchdbDocument <$> read f of
        Left e -> throwError $ error ("resolveDocumentConflict: error: " <> show e)
        Right (PutCouchdbDocument { rev }) -> do
          void $ traverse
            (\conflict -> liftAff $ fromEffectFnAff $ runEffectFnAff3 deleteDocumentImpl db docName conflict)
            ( case current of
                Just { _conflicts: Just conflicts } -> conflicts
                _ -> []
            )
          pure rev
    (handlePouchError "resolveDocumentConflict" docName)

withForce :: Boolean
withForce = true

withoutForce :: Boolean
withoutForce = false

foreign import getDocumentWithConflictsImpl :: EffectFn3 PouchdbDatabase DocumentName Boolean Foreign

-----------------------------------------------------------
-- FORCE CLEAN SAVE.
-- {ADD A REFERENCE TO POUCHDB DOCS}
-----------------------------------------------------------
forceCleanSave :: forall d f. WriteForeign d => DatabaseName -> d -> DocumentName -> MonadPouchdb f Revision_
forceCleanSave dbName doc docName = withDatabase dbName
  \db -> do
    log ("forceCleanSave: starting for '" <> docName <> "' in database '" <> dbName <> "'")
    -- First, explicitly try to delete any existing document, ignoring errors
    _ <- catchError
      (liftAff $ void $ fromEffectFnAff $ runEffectFnAff3 deleteDocumentImpl db docName "")
      (\e -> log ("forceCleanSave: deleteDocument failed for '" <> docName <> "' (ignored): " <> show e))

    -- Use PouchDB's internal purge functionality to completely remove document history
    _ <- catchError
      (liftAff $ void $ fromEffectFnAff $ runEffectFnAff3 purgeDocumentImpl db docName Nothing)
      (\e -> log ("forceCleanSave: purgeDocument failed for '" <> docName <> "' (ignored): " <> show e))

    -- Then add the document as new
    log ("forceCleanSave: adding document '" <> docName <> "' with force")
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 addDocumentImpl db (write doc) withForce
        case PutCouchdbDocument <$> (read f) of
          Left e -> throwError $ error ("forceCleanSave: error in decoding result: " <> show e)
          Right (PutCouchdbDocument { rev }) -> do
            log ("forceCleanSave: successfully saved '" <> docName <> "' with rev " <> show rev)
            pure rev
      (handlePouchError "forceCleanSave" docName)

-- https://pouchdb.com/api.html#purge
foreign import purgeDocumentImpl :: EffectFn3 PouchdbDatabase DocumentName Revision_ Foreign

-----------------------------------------------------------
-- BULK ADD
-- https://pouchdb.com/api.html#batch_create
-----------------------------------------------------------
foreign import bulkDocsImpl :: EffectFn3 PouchdbDatabase Foreign Boolean Foreign

-- | Add an Array of documents all at once. If _id or _rev fields are not provided, they will be generated by Couchdb. 
-- | The function result gives a status for each of the documents.
addDocuments :: forall d f. WriteForeign d => DatabaseName -> Array d -> MonadPouchdb f (Array PutCouchdbDocument)
addDocuments dbName docs = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 bulkDocsImpl db (write docs) false
      case map PutCouchdbDocument <$> (read f) of
        Left e -> throwError $ error ("addDocument: error in decoding result: " <> show e)
        Right resultsPerDoc -> pure resultsPerDoc
    (handlePouchError "`addDocuments` (bulk document add) ran into a parsing error on the results returned from Couchdb." "multiple documents")

-----------------------------------------------------------
-- DELETE DOCUMENT
-----------------------------------------------------------
foreign import deleteDocumentImpl
  :: EffectFn3
       PouchdbDatabase
       DocumentName
       String
       Foreign

-- | Deletes the document.
-- | Returns true if no revision is supplied, or if the document is deleted correctly.
-- | May return false if the document did not exist to start with!
-- | Note: if the database did not exist, it will exist after calling this function!
-- | Authentication ensured.
deleteDocument :: forall f. DatabaseName -> DocumentName -> Revision_ -> MonadPouchdb f Boolean
deleteDocument dbName docName mrev = case mrev of
  Just rev -> withDatabase dbName
    \db -> do
      catchError
        do
          f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 deleteDocumentImpl db docName rev
          case DeleteCouchdbDocument <$> (read f) of
            Left e -> pure false
            Right (DeleteCouchdbDocument { ok }) -> case ok of
              Just b -> pure b
              Nothing -> pure false
        -- Promise rejected. Convert the incoming message to a PouchError type.
        (handlePouchError "deleteDocument" docName)
  Nothing -> retrieveDocumentVersion dbName docName >>= case _ of
    -- This takes care of a situation where we do not have the revision in cache.
    -- Without this analysis, we get an infinite loop if the document doesn't exist.
    Nothing -> pure false
    Just rev -> deleteDocument dbName docName (Just rev)

-----------------------------------------------------------
-- BULK DELETE
-----------------------------------------------------------
-- | Add an Array of documents all at once. _id and _rev fields are required!
-- | The function result gives a status for each of the documents.
deleteDocuments :: forall d f. WriteForeign d => DatabaseName -> Array d -> MonadPouchdb f (Array PutCouchdbDocument)
deleteDocuments dbName docs = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff3 bulkDocsImpl db (write docs) true
      case map PutCouchdbDocument <$> (read f) of
        Left e -> throwError $ error ("addDocument: error in decoding result: " <> show e)
        Right resultsPerDoc -> pure resultsPerDoc
    (handlePouchError "`addDocuments` (bulk document add) ran into a parsing error on the results returned from Couchdb." "multiple documents")

-----------------------------------------------------------
-- GET DOCUMENT
-----------------------------------------------------------
-- | Get the document.
-- | Authentication ensured.
-- TODO. Zolang we de generic encode gebruiken die een tagged versie oplevert zonder _id en _rev members,
-- moeten we de _rev van de entiteit overschrijven met die van de envelope.
-- Zodra dat niet meer nodig is, kunnen we getDocument vervangen door getDocument_
getDocument :: forall d f. Attachment d => Revision d => ReadForeign d => DatabaseName -> DocumentName -> MonadPouchdb f d
getDocument dbName docName = withDatabase dbName
  \db -> do
    f <- catchError
      (liftAff $ fromEffectFnAff $ runEffectFnAff2 getDocumentImpl db docName)
      (handlePouchError "getDocument" docName)
    case read f of
      Left e -> throwError $ error ("getDocument : error in decoding result: " <> show e)
      Right result -> pure result

tryGetDocument :: forall d f. Attachment d => Revision d => ReadForeign d => DatabaseName -> DocumentName -> MonadPouchdb f (Maybe d)
tryGetDocument dbName docName = withDatabase dbName
  \db -> do
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 getDocumentImpl db docName
        case read f of
          Left e -> throwError $ error ("tryGetDocument : error in decoding result: " <> show e)
          Right result -> pure $ Just result
      -- Returns Nothing if the document is not in the database; re-throws other errors.
      (handleNotFound "tryGetDocument" docName)

-- | Similar to getDocument but without the requirement that the resulting document is an instance of Revision or Attachment.
-- NOTE: this function replaces getDocument as soon as we have an encoding that preserves _rev.
getDocument_ :: forall d f. ReadForeign d => DatabaseName -> DocumentName -> MonadPouchdb f d
getDocument_ dbName docName = withDatabase dbName
  \db -> do
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 getDocumentImpl db docName
        case read f of
          Left e -> throwError $ error ("getDocument_ : error in decoding result: " <> show e)
          Right result -> pure result
      (handlePouchError "getDocument_" docName)

-- | Similar to tryGetDocument but without the requirement that the resulting document is an instance of Revision or Attachment.
-- NOTE: this function replaces tryGetDocument as soon as we have an encoding that preserves _rev.
tryGetDocument_ :: forall d f. ReadForeign d => DatabaseName -> DocumentName -> MonadPouchdb f (Maybe d)
tryGetDocument_ dbName docName = withDatabase dbName
  \db -> catchError
    do
      f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 getDocumentImpl db docName
      case read f of
        Left e -> throwError $ error ("tryGetDocument_ : error in decoding result: " <> show e)
        Right result -> pure result
    (handleNotFound "tryGetDocument_" docName)

-- | Similar to getDocument but without the requirement that the resulting document is an instance of Revision
-- | or ReadForeign or Attachment.
getDocument__ :: forall f. DatabaseName -> DocumentName -> MonadPouchdb f Foreign
getDocument__ dbName docName = withDatabase dbName
  \db -> do
    catchError
      (liftAff $ fromEffectFnAff $ runEffectFnAff2 getDocumentImpl db docName)
      (handlePouchError "getDocument_" docName)

getDocumentAtRevision :: forall d f. ReadForeign d => DatabaseName -> DocumentName -> String -> MonadPouchdb f d
getDocumentAtRevision dbName docName revision = withDatabaseConnector dbName \db -> catchError
  ( do
      result <- liftAff $ fromEffectFnAff $ runEffectFnAff3 getDocumentAtRevisionImpl db docName revision
      case read result of
        Left e -> throwError $ error ("getDocumentAtRevision: error decoding result: " <> show e)
        Right document -> pure document
  )
  (handlePouchError "getDocumentAtRevision" docName)

foreign import getDocumentAtRevisionImpl :: EffectFn3 PouchdbDatabase DocumentName String Foreign

foreign import getDocumentImpl
  :: EffectFn2
       PouchdbDatabase
       DocumentName
       Foreign

-----------------------------------------------------------
-- DOCUMENT VERSION
-----------------------------------------------------------
retrieveDocumentVersion :: forall f. DatabaseName -> DocumentName -> MonadPouchdb f (Maybe String)
retrieveDocumentVersion dbName docName = withDatabase dbName
  \db -> do
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ runEffectFnAff2 getDocumentImpl db docName
        case read f of
          Left e -> throwError $ error ("retrieveDocumentVersion : error in decoding result: " <> show e)
          Right (a :: DocumentWithRevision) -> pure a._rev
      (handleNotFound "retrieveDocumentVersion" docName)

-----------------------------------------------------------
-- ADDATTACHMENT
-----------------------------------------------------------
-- | Requires a revision if the document exists prior to adding the attachment.
-- | Notice that the revision of the document changes if an attachment is added succesfully!
addAttachment :: forall f attachmentType. DatabaseName -> DocumentName -> Revision_ -> AttachmentName -> attachmentType -> MediaType -> MonadPouchdb f DeleteCouchdbDocument
addAttachment dbName docName rev attachmentName attachment mimetype = withDatabase dbName
  \db -> do
    catchError
      do
        f <- liftAff $ fromEffectFnAff $ runEffectFnAff6 addAttachmentImpl db docName attachmentName (toNullable rev) attachment mimetype
        case read f of
          Left e -> throwError $ error ("addAttachment : error in decoding result: " <> show e)
          Right d -> pure d
      (handlePouchError "addAttachment" docName)

foreign import addAttachmentImpl
  :: forall attachmentType
   . EffectFn6
       PouchdbDatabase
       DocumentName
       AttachmentName
       (Nullable String)
       attachmentType
       MediaType
       Foreign

-----------------------------------------------------------
-- GETATTACHMENT
-----------------------------------------------------------
getAttachment :: forall f. DatabaseName -> DocumentName -> AttachmentName -> MonadPouchdb f (Maybe Foreign)
getAttachment dbName docName attachmentName = withDatabaseConnector dbName
  \db -> catchError
    (liftAff $ Just <$> (fromEffectFnAff $ runEffectFnAff3 getAttachmentImpl db docName attachmentName))
    (handleNotFound "getAttachment" docName)

getAttachmentAtRevision :: forall f. DatabaseName -> DocumentName -> String -> AttachmentName -> MonadPouchdb f Foreign
getAttachmentAtRevision dbName docName revision attachmentName = withDatabaseConnector dbName \db ->
  catchError
    (liftAff $ fromEffectFnAff $ runEffectFnAff4 getAttachmentAtRevisionImpl db docName attachmentName revision)
    (handlePouchError "getAttachmentAtRevision" docName)

foreign import getAttachmentAtRevisionImpl :: EffectFn4 PouchdbDatabase DocumentName AttachmentName String Foreign

foreign import getAttachmentImpl
  :: EffectFn3
       PouchdbDatabase
       DocumentName
       AttachmentName
       Foreign

-----------------------------------------------------------
-- DESIGN DOCUMENT
-----------------------------------------------------------
newtype DesignDocument = DesignDocument
  { _id :: String
  , _rev :: Maybe String
  , views :: Object View
  , validate_doc_update :: Maybe String
  }

derive newtype instance WriteForeign DesignDocument
derive newtype instance ReadForeign DesignDocument

-----------------------------------------------------------
-- ADDVIEWTODATABASE
-----------------------------------------------------------
-- | Adding a view leaves the indices already built for views that had been added before, intact.
-- | If a new definition is given for a view, its index will be rebuilt.
-- | A new definition for a view with the same viewname just replaces the original definition in the document.
addViewToDatabase :: forall f. DatabaseName -> DocumentName -> ViewName -> View -> MonadPouchdb f Revision_
addViewToDatabase dbName docname viewname view = do
  (mddoc :: Maybe DesignDocument) <- tryGetDocument_ dbName ("_design/" <> docname)
  case mddoc of
    Nothing -> addDocument_ dbName (addView (defaultDesignDocumentWithViewsSection docname) viewname view) ("_design/" <> docname)
    Just ddoc -> addDocument_ dbName (addView ddoc viewname view) ("_design/" <> docname)

type View =
  { map :: String
  , reduce :: Maybe String
  }

defaultDesignDocumentWithViewsSection :: String -> DesignDocument
defaultDesignDocumentWithViewsSection n = DesignDocument
  { _id: "_design/" <> n
  , _rev: Nothing
  , views: empty
  , validate_doc_update: Nothing
  }

addView :: DesignDocument -> ViewName -> View -> DesignDocument
addView (DesignDocument r@{ views }) name view = DesignDocument r { views = insert name view views }

-----------------------------------------------------------
-- GETVIEWONDATABASE
-----------------------------------------------------------
data Keys a = NoKey | Key a | Keys (Array a)

-- DIT IS WAARSCHIJNLIJK OVERBODIG
instance WriteForeign a => WriteForeign (Keys a) where
  writeImpl NoKey = write { constructor: "NoKey" }
  writeImpl (Key a) = write { constructor: "Key", value: a }
  writeImpl (Keys as) = write { constructor: "Keys", value: as }

instance (Partial, ReadForeign a) => ReadForeign (Keys a) where
  readImpl f =
    ( read' f >>= case _ of
        ({ constructor } :: { constructor :: String }) | constructor == "NoKey" -> pure NoKey
    )
      <|>
        ( read' f >>= case _ of
            ({ constructor, value } :: { constructor :: String, value :: a }) | constructor == "Key" -> pure $ Key value
        )
      <|>
        ( read' f >>= case _ of
            ({ constructor, value } :: { constructor :: String, value :: Array a }) | constructor == "Keys" -> pure $ Keys value
        )

multipleKeys :: Boolean
multipleKeys = true

singleKey :: Boolean
singleKey = false

noKey :: Boolean
noKey = false

getViewWithDocs
  :: forall f doc
   . ReadForeign doc
  => DatabaseName
  -> ViewName
  -> Keys String
  -> MonadPouchdb f (Array doc)
getViewWithDocs dbName viewname keys = withDatabase dbName
  \db -> catchError
    do
      f <- case keys of
        NoKey -> liftAff $ fromEffectFnAff $ runEffectFnAff6 getViewOnDatabaseImpl db viewname (write "") noKey includeDocs false
        Key k -> liftAff $ fromEffectFnAff $ runEffectFnAff6 getViewOnDatabaseImpl db viewname (unsafeToForeign k) singleKey includeDocs false
        -- We have to provide an Array String to the Pouchdb query function when using 'keys'.
        Keys ks -> liftAff $ fromEffectFnAff $ runEffectFnAff6 getViewOnDatabaseImpl db viewname (unsafeToForeign ks) multipleKeys includeDocs false
      case read f of
        Left e -> throwError $ error ("getViewWithDocs : error in decoding result: " <> show e)
        Right ((ViewDocResult { rows }) :: (ViewDocResult doc String)) -> do
          pure (map (\(ViewDocResultRow { doc }) -> doc) rows)
    (handlePouchError "getViewWithDocs" viewname)

getViewOnDatabase
  :: forall f value key
   . ReadForeign key
  => WriteForeign key
  => ReadForeign value
  => DatabaseName
  -> ViewName
  -> Keys key
  -> MonadPouchdb f (Array value)
getViewOnDatabase dbName viewname keys = getViewOnDatabase_ dbName viewname keys false {-no refresh-}

-- | Get the view on the database. Notice that the type of the value in the result
-- | is parameterised and must be an instance of ReadForeign.
getViewOnDatabase_
  :: forall f value key
   . ReadForeign key
  => WriteForeign key
  => ReadForeign value
  => DatabaseName
  -> ViewName
  -> Keys key
  -> Boolean
  -> MonadPouchdb f (Array value)
getViewOnDatabase_ dbName viewname keys forceRefresh = withDatabase dbName
  \db -> catchError
    do
      f <- case keys of
        NoKey -> liftAff $ fromEffectFnAff $ runEffectFnAff6 getViewOnDatabaseImpl db viewname (write "") noKey false forceRefresh
        Key k -> liftAff $ fromEffectFnAff $ runEffectFnAff6 getViewOnDatabaseImpl db viewname (write k) singleKey false forceRefresh
        Keys ks -> liftAff $ fromEffectFnAff $ runEffectFnAff6 getViewOnDatabaseImpl db viewname (write ks) multipleKeys false forceRefresh
      case read f of
        Left e -> throwError $ error ("getViewOnDatabase : error in decoding result: " <> show e)
        Right ((ViewResult { rows }) :: (ViewResult Foreign key)) -> do
          (r :: F (Array value)) <- pure $ traverse
            (\(ViewResultRow { value }) -> read' value)
            rows
          case runExcept r of
            Left e -> throwError (error ("getViewOnDatabase: multiple errors: " <> show e))
            Right results -> pure results
    (handlePouchError "getViewOnDatabase" viewname)

foreign import getViewOnDatabaseImpl
  :: EffectFn6
       PouchdbDatabase
       ViewName
       Foreign
       Boolean -- true iff a key is provided.
       Boolean -- when true, include docs.
       Boolean -- when true, force refresh of the view.
       Foreign

-----------------------------------------------------------
-- RESET A VIEW INDEX
-----------------------------------------------------------
resetViewIndex :: forall f. DatabaseName -> ViewName -> MonadPouchdb f Boolean
resetViewIndex dbName viewname = withDatabase dbName
  \db -> liftAff $ toAffE (resetViewIndexImpl_ db viewname)

foreign import resetViewIndexImpl :: EffectFn2 PouchdbDatabase String (Promise Boolean)

resetViewIndexImpl_ :: PouchdbDatabase -> String -> Effect (Promise Boolean)
resetViewIndexImpl_ = runEffectFn2 resetViewIndexImpl

-----------------------------------------------------------
-- SPLIT AN URL INTO A COUCHDB DATABASE URL AND A DOCUMENT NAME
-----------------------------------------------------------
-- | This code is for the use case of files stored in Couchdb databases that are used as 
-- |    * Perspectives Repositories
-- |    * or instances databases.
-- | We consequently make strong assumptions here:
-- |    * that the URL is about a Couchdb installation;
-- |    * that the scheme is https (this is because all repositories)
-- | Consequently, we split the URL on the last forward slash. E.g.:
-- |    https://perspectives.domains/models_perspectives_domains/perspectives_domains-System.json
-- | will be split into
-- |    {database: https://perspectives.domains/models_perspectives_domains/, document: perspectives_domains-System.json}

repositoryFileRegex :: Regex
repositoryFileRegex = unsafeRegex "^https://([^/]+/)(.*)$" noFlags

splitRepositoryFileUrl :: String -> Maybe { database :: String, document :: String }
splitRepositoryFileUrl s = case match repositoryFileRegex s of
  (Just matches) -> case index matches 1, index matches 2 of
    Just (Just database), Just (Just document) -> Just { database, document }
    _, _ -> Nothing
  _ -> Nothing

-----------------------------------------------------------
-- FILE
-----------------------------------------------------------
type FileName = String
type MimeType = String

foreign import data File :: Type

foreign import toFileImpl
  :: EffectFn3
       FileName
       MimeType
       Foreign -- ArrayBuffer or String argument to be turned into a file
       File

toFile :: FileName -> MimeType -> Foreign -> Effect File
toFile = runEffectFn3 toFileImpl

fromBlob :: Foreign -> Aff String
fromBlob = fromBlob_ >>> Promise.toAffE

fromBlob_ :: Foreign -> Effect (Promise.Promise String)
fromBlob_ = runEffectFn1 fromBlobImpl

foreign import fromBlobImpl
  :: EffectFn1
       Foreign
       (Promise.Promise String)

-----------------------------------------------------------
-- ISOFFLINE
-----------------------------------------------------------
isOffLine :: Aff Boolean
isOffLine = liftEffect isOffLineImpl

foreign import isOffLineImpl :: Effect Boolean