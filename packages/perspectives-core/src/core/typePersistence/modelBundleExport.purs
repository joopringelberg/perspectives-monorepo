-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Perspectives.ModelBundleExport (exportModelBundle, exportModelBundleAtRevision) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe(..))
import Data.TraversableWithIndex (traverseWithIndex)
import Effect (Effect)
import Effect.Aff (error)
import Effect.Aff.Class (liftAff)
import Foreign (Foreign)
import Foreign.Object (Object, empty)
import Perspectives.CoreTypes (MonadPerspectives)
import Perspectives.Persistence.API (getAttachmentAtRevision, getDocumentAtRevision, getDocument_)
import Simple.JSON (writeJSON)

foreign import archiveBundle :: String -> Object { contentType :: String, body :: Foreign } -> Effect (Promise Foreign)

exportModelBundle :: String -> String -> MonadPerspectives Foreign
exportModelBundle database document = do
  initial :: { _rev :: Maybe String } <- getDocument_ database document
  revision <- case initial._rev of
    Nothing -> throwError $ error ("Repository document has no revision: " <> document)
    Just rev -> pure rev
  exportModelBundleAtRevision database document revision

exportModelBundleAtRevision :: String -> String -> String -> MonadPerspectives Foreign
exportModelBundleAtRevision database document revision = do
  raw :: Foreign <- getDocumentAtRevision database document revision
  metadata :: { _rev :: String, _attachments :: Maybe (Object { content_type :: String }) } <-
    getDocumentAtRevision database document revision
  unless (metadata._rev == revision) $ throwError $ error ("Wrong document revision returned for " <> document)
  attachments <- traverseWithIndex
    (\name stub -> { contentType: stub.content_type, body: _ } <$> getAttachmentAtRevision database document revision name)
    ( case metadata._attachments of
        Nothing -> empty
        Just stubs -> stubs
    )
  liftAff $ toAffE $ archiveBundle (writeJSON raw) attachments
