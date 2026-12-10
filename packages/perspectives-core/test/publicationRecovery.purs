-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.PublicationRecovery where

import Prelude

import Control.Monad.Reader (runReaderT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.AvarMonadAsk (get, modify)
import Data.Array (elem, filter, length)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Decacheable (decache)
import Effect (Effect)
import Effect.Aff.AVar (new)
import Effect.Aff.Class (liftAff)
import Perspectives.Persistence.API (deleteDatabase, documentsInDatabase, getDocument, withDatabase)
import Foreign.Object (insert)
import Perspectives.Checking.PropertyProvenance (findPropertyProvenance)
import Perspectives.CoreTypes ((##=))
import Perspectives.Data.EncodableMap as EM
import Perspectives.Deltas (addPublicKeysToTransaction, sortSignedDeltas)
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.ModelDependencies as DEP
import Perspectives.Persistence.DeltaStore (storeDeltaFromSignedDelta)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.Types (withoutResourceRepair)
import Perspectives.PerspectivesState (defaultRuntimeOptions, getPerspectivesUser)
import Perspectives.Persistent (entityExists, saveMarkedResources)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), PerspectivesUser(..), perspectivesUser2RoleInstance)
import Perspectives.ResourceIdentifiers (createPublicIdentifier, takeGuid)
import Perspectives.RunMonadPerspectivesTransaction (runSterileTransaction)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.StrippedDelta (stripResourceSchemes)
import Perspectives.Sync.ConstructionHistory (getContextConstructionHistory)
import Perspectives.Sync.DateTime (SerializableDateTime(..))
import Perspectives.Sync.DeltaInTransaction (DeltaInTransaction(..))
import Perspectives.Sync.HandleTransaction (Delta(..), executeDeltas, expandDeltas)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.Transaction (Transaction(..), createTransaction)
import Perspectives.Sync.TransactionForPeer (currentTransactionForPeer)
import Perspectives.Sync.VersionedDelta (DeltaEnvelope(..), parseIncomingDelta, signVersionedDelta)
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.TypesForDeltas (RolePropertyDelta(..), RolePropertyDeltaType(..), UniverseContextDelta(..), UniverseRoleDelta(..), UniverseRoleDeltaType(..))
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Public versioned manifest creation" do
  test "recreates a previously cached public context after its database is deleted" do
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus "test/pdr-snapshot/universe/alice" \pdr ->
      runInPDR pdr do
        let
          database = "https://publication.invalid/cw_publication_regression/"
          contextId = ContextInstance "pub:https://publication.invalid/cw_publication_regression/#publication@2.0"
          roleId = RoleInstance "pub:https://publication.invalid/cw_publication_regression/#publication@2.0$External"
          subject = ENR $ EnumeratedRoleType "model://perspectives.domains#xyfxpg3lzq$purp0vollf$btvwbqimks"
          applyCreation = case parseIncomingDelta externalDelta, parseIncomingDelta contextDelta of
            Right (UniverseRoleEnvelope (UniverseRoleDelta role)), Right (UniverseContextEnvelope (UniverseContextDelta context)) ->
              executeDeltas
                [ URD signed (UniverseRoleDelta $ role { id = contextId, roleInstance = roleId })
                , UCD signed (UniverseContextDelta $ context { id = contextId })
                ]
            _, _ -> lift $ liftAff $ assert "Both creation deltas must decode to their own envelope types" false
        withDatabase "cw_publication_regression" \db ->
          modify \s -> s { databases = insert database db s.databases }
        transaction <- liftAff $ createTransaction subject false >>= new
        runReaderT applyCreation transaction
        saveMarkedResources
        PerspectContext context <- getDocument database "publication@2.0"
        PerspectRol external <- getDocument database "publication@2.0$External"
        liftAff $ equal contextId context.id
        liftAff $ equal roleId external.id
        deleteDatabase "cw_publication_regression"
        withDatabase "cw_publication_regression" \db ->
          modify \s -> s { databases = insert database db s.databases }
        decache contextId
        decache roleId
        replay <- liftAff $ createTransaction subject false >>= new
        runReaderT applyCreation replay
        saveMarkedResources
        PerspectContext recreated <- getDocument database "publication@2.0"
        PerspectRol recreatedExternal <- getDocument database "publication@2.0$External"
        liftAff $ equal contextId recreated.id
        liftAff $ equal roleId recreatedExternal.id
        deleteDatabase "cw_publication_regression"

  test "merges key evidence with content before publishing into fresh and partial databases" do
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus "test/pdr-snapshot/universe/alice" \pdr ->
      runInPDR pdr $ withoutResourceRepair do
        prepared <- runSterileTransaction do
          author <- lift getPerspectivesUser
          let
            identity = perspectivesUser2RoleInstance author
            property = EnumeratedPropertyType DEP.perspectivesUsersPublicKey
          subject <- lift $ CR <$> toStable (CalculatedRoleType "model://perspectives.domains#System$TheWorld$Initializer")
          provenance <- lift $ findPropertyProvenance author subject identity property [ SetPropertyValue ]
          liftAff $ assert "The key write must exercise actual Initializer=me provenance" $ isJust provenance
          values <- lift (identity ##= getProperty property)
          keyWrite <- signVersionedDelta $ stripResourceSchemes $ RolePropertyDelta
            { id: identity
            , roleType: EnumeratedRoleType DEP.perspectivesUsers
            , property
            , deltaType: SetProperty
            , values
            , subject
            , resourceKey: unwrap identity <> "#" <> unwrap property
            , resourceVersion: 1
            , provenance
            }
          lift $ storeDeltaFromSignedDelta keyWrite
          Transaction input <- get
          Transaction output <- lift $ addPublicKeysToTransaction $
            Transaction input { deltas = [ DeltaInTransaction { users: [], delta: keyWrite } ] }
          world <- lift $ getContextConstructionHistory $ ContextInstance "def:#TheWorld"
          social <- lift $ getContextConstructionHistory $ ContextInstance "def:#TheSocialEnvironment"
          let
            signedRecords = map (\(DeltaStoreRecord record) -> record.signedDelta)
            external = filter
              ( \delta -> case parseIncomingDelta (unwrap delta).encryptedDelta of
                  Right (UniverseRoleEnvelope (UniverseRoleDelta { deltaType: ConstructExternalRole })) -> true
                  _ -> false
              )
              (signedRecords social)
            packet publicKeys deltas = currentTransactionForPeer
              { author
              , perspectivesSystem: ContextInstance "def:#publication-probe"
              , timeStamp: SerializableDateTime bottom
              , deltas
              , publicKeys
              }
          liftAff $ equal 1 $ length external
          pure
            { packet: packet
                (map (\info -> info { deltas = filter (not <<< flip elem external) info.deltas }) output.publicKeys)
                (external <> [ keyWrite ])
            , scaffolding: packet EM.empty $ sortSignedDeltas $ signedRecords world <> external
            , keyWrite
            , identity
            , property
            , values
            }
        for_ [ false, true ] \partial -> do
          let
            name = "cw_key_publication_" <> if partial then "partial" else "fresh"
            database = "https://publication.invalid/" <> name <> "/"
            social = ContextInstance $ createPublicIdentifier database "TheSocialEnvironment"
            socialExternal = RoleInstance $ createPublicIdentifier database "TheSocialEnvironment$External"
          withDatabase name \db -> modify \s -> s { databases = insert database db s.databases }
          when partial $ runSterileTransaction $ expandDeltas prepared.scaffolding database >>= executeDeltas
          contextExists <- entityExists social
          externalExists <- entityExists socialExternal
          liftAff do
            equal false contextExists
            equal partial externalExists
          expanded <- runSterileTransaction $ expandDeltas prepared.packet database
          runSterileTransaction $ executeDeltas expanded
          saveMarkedResources
          for_ [ "TheWorld", "TheSocialEnvironment" ] \id -> do
            PerspectContext published <- getDocument database id
            PerspectRol external <- getDocument database (id <> "$External")
            liftAff do
              equal (ContextInstance $ createPublicIdentifier database id) published.id
              equal (RoleInstance $ createPublicIdentifier database $ id <> "$External") external.id
          let
            isKeyWrite = case _ of
              RPD signed _ -> (unwrap signed).encryptedDelta == (unwrap prepared.keyWrite).encryptedDelta
              _ -> false
            identity = RoleInstance $ createPublicIdentifier database $ takeGuid $ unwrap prepared.identity
          liftAff $ equal 1 $ length $ filter isKeyWrite expanded
          values <- identity ##= getProperty prepared.property
          liftAff $ equal prepared.values values
          beforeReplay <- documentsInDatabase name false
          for_ [ 1, 2 ] \_ -> do
            runSterileTransaction $ expandDeltas prepared.packet database >>= executeDeltas
            saveMarkedResources
          afterReplay <- documentsInDatabase name false
          liftAff $ equal
            (map (\row -> { id: row.id, revision: row.value.rev }) beforeReplay.rows)
            (map (\row -> { id: row.id, revision: row.value.rev }) afterReplay.rows)
          deleteDatabase name
  where
  signed = SignedDelta { author: PerspectivesUser "alice", encryptedDelta: "", signature: Nothing }
  externalDelta = "{\"authorizedRole\":\"model://perspectives.domains#xyfxpg3lzq$purp0vollf$ghdhfh0c6p@12.4\",\"authorizedRoleKind\":\"ENR\",\"contextType\":\"model://perspectives.domains#xyfxpg3lzq$j4md0196ew@12.4\",\"deltaFamily\":\"UniverseRoleDelta\",\"deltaFormatVersion\":5,\"deltaType\":\"ConstructExternalRole\",\"id\":\"publication@2.0\",\"resourceKey\":\"def:#publication@2.0$External\",\"resourceVersion\":0,\"roleInstance\":\"publication@2.0$External\",\"roleType\":\"model://perspectives.domains#xyfxpg3lzq$j4md0196ew$External@12.4\",\"subject\":\"model://perspectives.domains#xyfxpg3lzq$purp0vollf$btvwbqimks@12.4\",\"subjectKind\":\"ENR\"}"
  contextDelta = "{\"contextType\":\"model://perspectives.domains#xyfxpg3lzq$j4md0196ew@12.4\",\"deltaFamily\":\"UniverseContextDelta\",\"deltaFormatVersion\":5,\"deltaType\":\"ConstructEmptyContext\",\"id\":\"publication@2.0\",\"resourceKey\":\"def:#publication@2.0\",\"resourceVersion\":0,\"subject\":\"model://perspectives.domains#xyfxpg3lzq$purp0vollf$btvwbqimks@12.4\",\"subjectKind\":\"ENR\"}"
