-- SPDX-FileCopyrightText: 2026 Joop Ringelberg, Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.RoleFiles where

import Prelude

import Control.Monad.Trans.Class (lift)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff.AVar (empty, take)
import Effect.Aff.Class (liftAff)
import Effect.AVar as AVar
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object as Object
import Perspectives.Api (dispatchOnRequest)
import Perspectives.ApiTypes (RequestType(..))
import Perspectives.Assignment.Update (cacheAndSave, saveFile)
import Perspectives.Extern.Files (getPFileTextValue)
import Perspectives.Identifiers (typeUri2couchdbFilename)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.Instances.Values (parsePerspectivesFile, writePerspectivesFile)
import Perspectives.Persistence.API (fromBlob, getAttachment, getDocument_)
import Perspectives.Persistent (getPerspectRol, saveMarkedResources)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getEnumeratedRole)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (Value(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..))
import Perspectives.ResourceIdentifiers (resourceIdentifier2DocLocator)
import Simple.JSON (read)
import Test.BindingReplacement as Binding
import Test.TransactionQueue (requestRecord)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)
import Test.VerificationBundles (withSigningFixture)

main :: Effect Unit
main = runTest $ suite "Role file persistence" do
  test "SaveFile API retains the filename selected by the user" $
    withSigningFixture true \_ -> do
      lift do
        PerspectRol role <- getPerspectRol Binding.visibleId
        { documentName } <- resourceIdentifier2DocLocator (unwrap Binding.visibleId)
        cacheAndSave Binding.visibleId $ PerspectRol role
          { _id = documentName, properties = Object.delete (unwrap Binding.visibleProperty) role.properties }
        saveMarkedResources
      response <- liftAff empty
      completed <- liftAff empty
      let
        request = (requestRecord SaveFile 1 completed)
          { subject = writePerspectivesFile
              { fileName: "selected.txt"
              , mimeType: "text/plain"
              , propertyType: Binding.visibleProperty
              , roleFileName: unwrap Binding.visibleId
              , database: Nothing
              }
          , authoringRole = Just $ unwrap Binding.userType
          , contextDescription = unsafeToForeign "content"
          , reactStateSetter = Just $ unsafeToForeign \value -> void $ AVar.tryPut value response
          }
      lift $ dispatchOnRequest request
      result <- liftAff $ take response
      case read result of
        Right (value :: { responseType :: String, result :: Array String }) -> case value.result of
          [ metadata ] -> case parsePerspectivesFile metadata of
            Right file -> liftAff $ equal "selected.txt" file.fileName
            Left _ -> liftAff $ assert "Invalid file metadata" false
          _ -> liftAff $ assert "Expected one SaveFile result" false
        Left errors -> liftAff $ assert (show errors) false
      fileResponse <- liftAff empty
      let
        getRequest = (requestRecord GetFile 2 completed)
          { subject = unwrap Binding.visibleId
          , predicate = unwrap Binding.visibleProperty
          , authoringRole = Just $ unwrap Binding.userType
          , reactStateSetter = Just $ unsafeToForeign \value -> void $ AVar.tryPut value fileResponse
          }
      lift $ dispatchOnRequest getRequest
      fileResult <- liftAff $ take fileResponse
      case read fileResult of
        Right (value :: { responseType :: String, result :: Array Foreign }) -> case value.result of
          [ bytes ] -> do
            content <- liftAff $ fromBlob bytes
            liftAff $ equal "content" content
          _ -> liftAff $ assert "Expected one GetFile result" false
        Left errors -> liftAff $ assert (show errors) false

  test "replacement uses the new filename and MIME type" $
    withSigningFixture true \_ -> do
      lift do
        PerspectRol role <- getPerspectRol Binding.visibleId
        { documentName } <- resourceIdentifier2DocLocator (unwrap Binding.visibleId)
        cacheAndSave Binding.visibleId $ PerspectRol role { _id = documentName }
        saveMarkedResources
      first <- saveFile Binding.visibleId Binding.visibleProperty (unsafeToForeign "first") "text/plain" (Just "first.txt")
      second <- saveFile Binding.visibleId Binding.visibleProperty (unsafeToForeign "second") "application/json" (Just "second.json")
      case parsePerspectivesFile first, parsePerspectivesFile second of
        Right original, Right replacement -> liftAff do
          equal "first.txt" original.fileName
          equal "text/plain" original.mimeType
          equal "second.json" replacement.fileName
          equal "application/json" replacement.mimeType
        _, _ -> liftAff $ assert "Expected file metadata" false
      third <- saveFile Binding.visibleId Binding.visibleProperty (unsafeToForeign "third") "text/csv" Nothing
      case parsePerspectivesFile third of
        Right replacement -> liftAff do
          equal "second.json" replacement.fileName
          equal "text/csv" replacement.mimeType
        Left _ -> liftAff $ assert "Expected replacement metadata" false
      { database, documentName } <- lift $ resourceIdentifier2DocLocator (unwrap Binding.visibleId)
      let attachmentName = typeUri2couchdbFilename $ unwrap Binding.visibleProperty
      (document :: { _attachments :: Object.Object { content_type :: String } }) <- lift $ getDocument_ database documentName
      case Object.lookup attachmentName document._attachments of
        Nothing -> liftAff $ assert "Expected attachment metadata" false
        Just metadata -> liftAff $ equal "text/csv" metadata.content_type
      attachment <- lift $ getAttachment database documentName attachmentName
      case attachment of
        Nothing -> liftAff $ assert "Expected role attachment" false
        Just bytes -> do
          content <- liftAff $ fromBlob bytes
          liftAff $ equal "third" content

  test "GetFile resolves an aspect property replacement on the same role" $
    withSigningFixture true \_ -> do
      let alias = EnumeratedPropertyType "model://test.example#BindingReplacement$Aspect$File"
      lift do
        EnumeratedRole roleType <- getEnumeratedRole Binding.visibleType
        cacheInDomeinFile Binding.visibleType $ EnumeratedRole roleType
          { propertyAliases = Object.insert (unwrap alias) Binding.visibleProperty roleType.propertyAliases }
        PerspectRol role <- getPerspectRol Binding.visibleId
        { documentName } <- resourceIdentifier2DocLocator (unwrap Binding.visibleId)
        cacheAndSave Binding.visibleId $ PerspectRol role
          { _id = documentName
          , properties = Object.singleton (unwrap Binding.visibleProperty)
              [ Value $ writePerspectivesFile
                  { fileName: "old.txt"
                  , mimeType: "text/plain"
                  , propertyType: alias
                  , roleFileName: documentName
                  , database: Nothing
                  }
              ]
          }
        saveMarkedResources
      metadata <- saveFile Binding.visibleId alias (unsafeToForeign "replacement contents") "text/plain" (Just "replacement.txt")
      case parsePerspectivesFile metadata of
        Right file -> liftAff $ equal Binding.visibleProperty file.propertyType
        Left _ -> liftAff $ assert "Expected replacement metadata" false
      fileText <- lift $ getPFileTextValue metadata
      liftAff $ equal (Just "replacement contents") fileText
      response <- liftAff empty
      completed <- liftAff empty
      let
        request = (requestRecord GetFile 3 completed)
          { subject = unwrap Binding.visibleId
          , predicate = unwrap alias
          , authoringRole = Just $ unwrap Binding.userType
          , reactStateSetter = Just $ unsafeToForeign \value -> void $ AVar.tryPut value response
          }
      lift $ dispatchOnRequest request
      result <- liftAff $ take response
      case read result of
        Right (value :: { result :: Array Foreign }) -> case value.result of
          [ bytes ] -> do
            content <- liftAff $ fromBlob bytes
            liftAff $ equal "replacement contents" content
          _ -> liftAff $ assert "Expected the replacement attachment" false
        Left errors -> liftAff $ assert (show errors) false
