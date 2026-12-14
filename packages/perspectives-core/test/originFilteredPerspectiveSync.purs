-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.OriginFilteredPerspectiveSync where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except.Trans (runExceptT)
import Data.Array (elem, null)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String.Common (joinWith)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (error, message)
import Effect.Ref as Ref
import Foreign.Object as Object
import Node.Encoding (Encoding(..))
import Node.FS.Aff (readTextFile)
import Perspectives.ApiTypes (ContextSerialization(..), PropertySerialization(..), RolSerialization(..))
import Perspectives.Assignment.Update (setProperty)
import Perspectives.CoreTypes ((##=), (##>))
import Perspectives.Instances.Builders (constructContext, createAndAddRoleInstance)
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Names (getMySystem)
import Perspectives.PerspectivesState (defaultRuntimeOptions, getPerspectivesUser)
import Perspectives.Persistent (tryGetPerspectRol)
import Perspectives.Query.UnsafeCompiler (getRoleInstances)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance, Value(..), externalRole, perspectivesUser2RoleInstance)
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, runMonadPerspectivesTransaction', shareWithPeers)
import Perspectives.Sidecar.StableIdMapping (ModelUri(..), Stable, StableIdMapping)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.TypePersistence.LoadArc (loadAndCompileArcFileWithSidecar_, loadCompileAndStoreArcFile_)
import Test.PDRInstance (connectPDRs, pollUntil, testPouchdbUser, withTwoPDRsCached)
import Test.PDRInstance.Types (PDRInstance, runInPDR)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest $ suite "Origin-dependent filtered perspective synchronization" do
  test "sends selected data on visibility gain, stops updates on loss, and keeps selfonly properties private" $
    withTwoPDRsCached
      (testPouchdbUser "alice")
      defaultRuntimeOptions
      Nothing
      "test/pdr-snapshot/newdeltas/alice"
      (testPouchdbUser "bob")
      defaultRuntimeOptions
      Nothing
      "test/pdr-snapshot/newdeltas/bob"
      \pdrA pdrB -> do
        source <- readTextFile UTF8 "test/originFilteredPerspectiveSync.arc"
        mapping <- compileModel pdrA source Nothing
        void $ compileModel pdrB source (Just mapping)
        liftEffect $ log "Fixture models compiled; connecting PDRs"
        connectPDRs pdrA pdrB
        liftEffect $ log "PDRs connected; creating fixture"
        fixture <- createFixture pdrA pdrB
        failures <- liftEffect $ Ref.new []
        let
          check label action = do
            result <- attempt action
            case result of
              Right _ -> pure unit
              Left err -> liftEffect $ Ref.modify_ (_ <> [ label <> ": " <> message err ]) failures

        setValueAndMark pdrA fixture fixture.meetingExternal fixture.enabled "false" "setup"
        check "setup barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "setup")
        check "selected shared participant" $ assertAtPeer pdrB fixture.participant fixture.shared (Just $ Value "public participant value")
        check "selfonly property privacy" $ assertAtPeer pdrB fixture.participant fixture.secret Nothing
        check "initial sender selection" $ assertSelection pdrA fixture false true
        check "initially hidden dossier" $ assertAtPeer pdrB fixture.firstDossierExternal fixture.endDate Nothing
        check "initially selected dossier" $ assertAtPeer pdrB fixture.excludedDossierExternal fixture.endDate (Just $ Value "excluded-initial")

        setValueAndMark pdrA fixture fixture.meetingExternal fixture.enabled "true" "gain"
        check "gain barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "gain")
        check "gained sender selection" $ assertSelection pdrA fixture true false
        check "visibility gain" $ assertAtPeer pdrB fixture.firstDossierExternal fixture.endDate (Just $ Value "initial")

        setValueAndMark pdrA fixture fixture.firstDossierExternal fixture.endDate "selected-update" "selected"
        check "selected update barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "selected")
        check "selected property update" $ assertAtPeer pdrB fixture.firstDossierExternal fixture.endDate (Just $ Value "selected-update")

        setValueAndMark pdrA fixture fixture.excludedDossierExternal fixture.endDate "excluded-update" "excluded"
        check "excluded update barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "excluded")
        check "excluded property update" $ assertAtPeer pdrB fixture.excludedDossierExternal fixture.endDate (Just $ Value "excluded-initial")

        setValueAndMark pdrA fixture fixture.meetingExternal fixture.enabled "false" "loss"
        check "loss barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "loss")
        check "lost sender selection" $ assertSelection pdrA fixture false true
        setValueAndMark pdrA fixture fixture.firstDossierExternal fixture.endDate "after-visibility-loss" "after-loss"
        check "lost update barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "after-loss")
        check "updates after visibility loss" $ assertAtPeer pdrB fixture.firstDossierExternal fixture.endDate (Just $ Value "selected-update")

        setValueAndMark pdrA fixture fixture.meetingExternal fixture.enabled "true" "regain"
        check "regain barrier" $ assertAtPeer pdrB fixture.meetingExternal fixture.marker (Just $ Value "regain")
        check "visibility regain" $ assertAtPeer pdrB fixture.firstDossierExternal fixture.endDate (Just $ Value "after-visibility-loss")
        errors <- liftEffect $ Ref.read failures
        assert (joinWith "\n" errors) $ null errors

type Fixture =
  { manager :: RoleType
  , meeting :: ContextInstance
  , meetingExternal :: RoleInstance
  , firstDossierExternal :: RoleInstance
  , excludedDossierExternal :: RoleInstance
  , participant :: RoleInstance
  , enabled :: EnumeratedPropertyType
  , marker :: EnumeratedPropertyType
  , eligible :: EnumeratedPropertyType
  , endDate :: EnumeratedPropertyType
  , secret :: EnumeratedPropertyType
  , shared :: EnumeratedPropertyType
  }

compileModel :: PDRInstance -> String -> Maybe StableIdMapping -> Aff StableIdMapping
compileModel pdr source existingMapping = runInPDR pdr do
  mapping <- case existingMapping of
    Just known -> pure known
    Nothing -> do
      generated <- runMonadPerspectivesTransaction' doNotShareWithPeers (ENR $ EnumeratedRoleType sysUser) $
        loadAndCompileArcFileWithSidecar_
          (ModelUri stableModelUriUnversioned :: ModelUri Stable)
          source
          false
          Nothing
          "ofpsync"
          (model <> "@1.0")
          (Just "1.0")
      case generated of
        Left errors -> throwError $ error $ "Failed to generate fixture stable ids: " <> show errors
        Right (Tuple _ (Tuple _ generatedMapping)) -> pure generatedMapping
  result <- runMonadPerspectivesTransaction' doNotShareWithPeers (ENR $ EnumeratedRoleType sysUser) $
    loadCompileAndStoreArcFile_
      (ModelUri stableModelUri :: ModelUri Stable)
      source
      true
      "ofpsync"
      (model <> "@1.0")
      Nothing
      (Just mapping)
  case result of
    Left errors -> throwError $ error $ "Failed to compile origin-filtered fixture: " <> show errors
    Right (Tuple _ (Tuple _ mapping)) -> pure mapping

createFixture :: PDRInstance -> PDRInstance -> Aff Fixture
createFixture pdrA pdrB = do
  bob <- runInPDR pdrB getPerspectivesUser
  alice <- runInPDR pdrA getPerspectivesUser
  let
    managerType = EnumeratedRoleType $ model <> "$Meeting$Manager"
    meetingType = ContextType $ model <> "$Meeting"
    dossierType = ContextType $ model <> "$Dossier"
    audienceType = EnumeratedRoleType $ model <> "$Meeting$Audience"
    participantType = EnumeratedRoleType $ model <> "$Meeting$Participant"
    attendeesType = EnumeratedRoleType $ model <> "$Meeting$Attendees"
    enabled = EnumeratedPropertyType $ model <> "$Meeting$External$Enabled"
    marker = EnumeratedPropertyType $ model <> "$Meeting$External$Marker"
    eligible = EnumeratedPropertyType $ model <> "$Dossier$External$Eligible"
    endDate = EnumeratedPropertyType $ model <> "$Dossier$External$EndDate"
    participantEligible = EnumeratedPropertyType $ model <> "$Meeting$Participant$Eligible"
    secret = EnumeratedPropertyType $ model <> "$Meeting$Participant$Secret"
    shared = EnumeratedPropertyType $ model <> "$Meeting$Participant$Shared"
  meeting <- runInPDR pdrA do
    liftEffect $ log "Constructing meeting context"
    mySystem <- ContextInstance <$> getMySystem
    startContextsType' <- toStable $ EnumeratedRoleType "model://perspectives.domains#System$PerspectivesSystem$StartContexts"
    installerType' <- toStable $ EnumeratedRoleType "model://perspectives.domains#System$PerspectivesSystem$Installer"
    contextType' <- toStable meetingType
    runMonadPerspectivesTransaction' shareWithPeers (ENR installerType') do
      result <- runExceptT $ constructContext (Just $ ENR startContextsType') $
        ContextSerialization
          { id: Nothing
          , ctype: unwrap contextType'
          , prototype: Nothing
          , rollen: Object.empty
          , externeProperties: PropertySerialization Object.empty
          }
      context <- case result of
        Left err -> throwError $ error $ "Failed to create meeting context: " <> show err
        Right constructed -> pure constructed
      void $ createAndAddRoleInstance startContextsType' (unwrap mySystem)
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Just $ unwrap $ externalRole context
            }
        )
      pure context

  manager <- runInPDR pdrA do
    managerType' <- toStable managerType
    void $ runMonadPerspectivesTransaction' shareWithPeers (ENR managerType') $
      createAndAddRoleInstance managerType' (unwrap meeting)
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Just $ unwrap $ perspectivesUser2RoleInstance alice
            }
        )
    managers <- meeting ##= getRoleInstances (ENR managerType')
    case managers of
      [ _ ] -> pure $ ENR managerType'
      _ -> throwError $ error $ "Expected one manager role, found " <> show managers

  let
    meetingExternal = externalRole meeting
    bobIdentity = perspectivesUser2RoleInstance bob
    aliceIdentity = perspectivesUser2RoleInstance alice

  created <- runInPDR pdrA do
    audienceType' <- toStable audienceType
    participantType' <- toStable participantType
    attendeesType' <- toStable attendeesType
    dossierType' <- toStable dossierType
    enabled' <- toStable enabled
    eligible' <- toStable eligible
    participantEligible' <- toStable participantEligible
    endDate' <- toStable endDate
    runMonadPerspectivesTransaction' shareWithPeers manager do
      firstResult <- runExceptT $ constructContext (Just $ ENR attendeesType') $
        ContextSerialization
          { id: Nothing
          , ctype: unwrap dossierType'
          , prototype: Nothing
          , rollen: Object.empty
          , externeProperties: PropertySerialization Object.empty
          }
      dossier1 <- case firstResult of
        Left err -> throwError $ error $ "Failed to create first dossier: " <> show err
        Right context -> pure context
      secondResult <- runExceptT $ constructContext (Just $ ENR attendeesType') $
        ContextSerialization
          { id: Nothing
          , ctype: unwrap dossierType'
          , prototype: Nothing
          , rollen: Object.empty
          , externeProperties: PropertySerialization Object.empty
          }
      dossier2 <- case secondResult of
        Left err -> throwError $ error $ "Failed to create excluded dossier: " <> show err
        Right context -> pure context
      let dossier1External = externalRole dossier1
      let dossier2External = externalRole dossier2
      void $ createAndAddRoleInstance audienceType' (unwrap meeting)
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Just $ unwrap bobIdentity
            }
        )
      maybeParticipant <- createAndAddRoleInstance participantType' (unwrap meeting)
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Just $ unwrap aliceIdentity
            }
        )
      participant <- case maybeParticipant of
        Just role -> pure role
        Nothing -> throwError $ error "Failed to create private participant role"
      void $ createAndAddRoleInstance attendeesType' (unwrap meeting)
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Just $ unwrap dossier1External
            }
        )
      void $ createAndAddRoleInstance attendeesType' (unwrap meeting)
        ( RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Just $ unwrap dossier2External
            }
        )
      setProperty [ meetingExternal ] enabled' Nothing [ Value "false" ]
      setProperty [ participant ] participantEligible' Nothing [ Value "true" ]
      setProperty [ dossier1External ] eligible' Nothing [ Value "true" ]
      setProperty [ dossier1External ] endDate' Nothing [ Value "initial" ]
      setProperty [ dossier2External ] eligible' Nothing [ Value "false" ]
      setProperty [ dossier2External ] endDate' Nothing [ Value "excluded-initial" ]
      pure
        { participant
        , firstDossierExternal: dossier1External
        , excludedDossierExternal: dossier2External
        }

  runInPDR pdrA do
    secret' <- toStable secret
    participantType' <- toStable participantType
    runMonadPerspectivesTransaction' shareWithPeers (ENR participantType') $
      setProperty [ created.participant ] secret' Nothing [ Value "true" ]
  runInPDR pdrA do
    shared' <- toStable shared
    runMonadPerspectivesTransaction' shareWithPeers manager $
      setProperty [ created.participant ] shared' Nothing [ Value "public participant value" ]

  pure
    { manager
    , meeting
    , meetingExternal
    , firstDossierExternal: created.firstDossierExternal
    , excludedDossierExternal: created.excludedDossierExternal
    , participant: created.participant
    , enabled
    , marker
    , eligible
    , endDate
    , secret
    , shared
    }

setValueAndMark :: PDRInstance -> Fixture -> RoleInstance -> EnumeratedPropertyType -> String -> String -> Aff Unit
setValueAndMark pdr fixture role property value marker = runInPDR pdr do
  property' <- toStable property
  marker' <- toStable fixture.marker
  runMonadPerspectivesTransaction' shareWithPeers fixture.manager do
    setProperty [ role ] property' Nothing [ Value value ]
    setProperty [ fixture.meetingExternal ] marker' Nothing [ Value marker ]

assertAtPeer
  :: PDRInstance
  -> RoleInstance
  -> EnumeratedPropertyType
  -> Maybe Value
  -> Aff Unit
assertAtPeer pdr role property expected =
  case expected of
    Just expectedValue -> do
      actual <- pollUntil 40 (Milliseconds 100.0)
        ("Expected " <> show expectedValue <> " for " <> show property <> " on " <> show role)
        do
          value <- readAtPeer pdr role property
          pure $ if value == Just expectedValue then value else Nothing
      equal expectedValue actual
    Nothing -> do
      actual <- readAtPeer pdr role property
      assert ("Expected no synchronized value for " <> show role) (actual == Nothing)

assertSelection :: PDRInstance -> Fixture -> Boolean -> Boolean -> Aff Unit
assertSelection pdr fixture firstSelected secondSelected = do
  roles <- runInPDR pdr do
    selection <- toStable $ CalculatedRoleType $ model <> "$Meeting$OriginDossiers"
    fixture.meeting ##= getRoleInstances (CR selection)
  equal firstSelected $ elem fixture.firstDossierExternal roles
  equal secondSelected $ elem fixture.excludedDossierExternal roles

readAtPeer :: PDRInstance -> RoleInstance -> EnumeratedPropertyType -> Aff (Maybe Value)
readAtPeer pdr role property = runInPDR pdr do
  property' <- toStable property
  exists <- tryGetPerspectRol role
  case exists of
    Nothing -> pure Nothing
    Just _ -> role ##> getProperty property'

model :: String
model = "model://test.local#OriginFilteredPerspectiveSync"

stableModelUri :: String
stableModelUri = "model://test.local#ofpsync@1.0"

stableModelUriUnversioned :: String
stableModelUriUnversioned = "model://test.local#ofpsync"
