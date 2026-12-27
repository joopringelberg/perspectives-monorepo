-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.SidecarStorage where

import Prelude

import Control.Promise (Promise, fromAff)
import Control.Monad.Error.Class (throwError)
import Data.Either (Either(..))
import Data.MediaType (MediaType(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign (Foreign, unsafeToForeign)
import IDBKeyVal (clear, idbDel, idbGet, idbSet)
import Perspectives.Couchdb (DeleteCouchdbDocument(..))
import Perspectives.Persistence.API (addAttachment, addDocument_, getAttachment, getDocument_, toFile)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Simple.JSON (read)

writeSynthetic :: Effect (Promise Unit)
writeSynthetic = fromAff $ runPerspectivesWithoutCouchdb "sidecar-diagnostic" do
  void $ addDocument_ "sidecar-pdr-synthetic" { _id: "marker", value: "written-through-pdr" } "marker"

readSynthetic :: Effect (Promise String)
readSynthetic = fromAff $ runPerspectivesWithoutCouchdb "sidecar-diagnostic" do
  (document :: { value :: String }) <- getDocument_ "sidecar-pdr-synthetic" "marker"
  pure document.value

writeSyntheticAttachment :: String -> Foreign -> Effect (Promise String)
writeSyntheticAttachment documentName content = fromAff $ runPerspectivesWithoutCouchdb "sidecar-diagnostic" do
  let fileName = "synthetic.bin"
  let mimeType = "application/octet-stream"
  revision <- addDocument_ "sidecar-pdr-attachments" { _id: documentName, fileName, mimeType } documentName
  file <- liftEffect $ toFile fileName mimeType content
  DeleteCouchdbDocument { rev } <- addAttachment "sidecar-pdr-attachments" documentName revision "attachment" file (MediaType mimeType)
  case rev of
    Nothing -> throwError $ error "Missing synthetic attachment revision"
    Just result -> pure result

readSyntheticAttachment :: String -> Effect (Promise { fileName :: String, mimeType :: String, revision :: String, content :: Foreign, attachmentMimeType :: String, attachmentLength :: Int })
readSyntheticAttachment documentName = fromAff $ runPerspectivesWithoutCouchdb "sidecar-diagnostic" do
  (document :: { _rev :: String, fileName :: String, mimeType :: String, _attachments :: { attachment :: { content_type :: String, length :: Int } } }) <- getDocument_ "sidecar-pdr-attachments" documentName
  attachment <- getAttachment "sidecar-pdr-attachments" documentName "attachment"
  case attachment of
    Nothing -> throwError $ error "Missing synthetic attachment"
    Just content -> pure
      { fileName: document.fileName
      , mimeType: document.mimeType
      , revision: document._rev
      , content
      , attachmentMimeType: document._attachments.attachment.content_type
      , attachmentLength: document._attachments.attachment.length
      }

writeSyntheticKeyValue :: Effect (Promise Unit)
writeSyntheticKeyValue = fromAff $ idbSet "diagnostic-value" (unsafeToForeign "synthetic-value")

deleteSyntheticKeyValue :: Effect (Promise Unit)
deleteSyntheticKeyValue = fromAff $ idbDel "diagnostic-value"

clearSyntheticKeyValue :: Effect (Promise Unit)
clearSyntheticKeyValue = fromAff clear

readSyntheticKeyValue :: Effect (Promise String)
readSyntheticKeyValue = fromAff do
  value <- idbGet "diagnostic-value"
  case value of
    Nothing -> throwError $ error "Missing synthetic key-value entry"
    Just raw -> case read raw of
      Left _ -> throwError $ error "Invalid synthetic key-value entry"
      Right result -> pure result
