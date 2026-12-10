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
-- Full text of this license can be found in the LICENSE directory in the
-- projects root.

-- END LICENSE

module Test.Layer3ScaffoldTests
  ( main
  , scaffoldTests
  , installerBootstrapTests
  ) where

import Prelude

import Data.Array (length, null)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Effect.Aff (Aff)
import Effect (Effect)
import Effect.Class (liftEffect)
import Perspectives.Cuid2 (cuid2)
import Perspectives.Checking.PropertyProvenance (findPropertyProvenance)
import Perspectives.CoreTypes (LogLevel(..), LogTopic(..), (##=))
import Perspectives.Identifiers (modelUri2ManifestUrl)
import Perspectives.InstanceRepresentation (PerspectContext(..))
import Perspectives.Instances.ObjectGetters (binding_, getUnlinkedRoleInstances)
import Perspectives.Logging (ansiMagenta, ansiRed, infoTest)
import Perspectives.ModelDependencies (mySocialEnvironment, socialEnvironmentPersons, sysMe)
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (getMySystem, getUserIdentifier, lookupIndexedContext, lookupIndexedRole)
import Perspectives.Persistence.DeltaStore (getDeltasForResource)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.State (getSystemIdentifier)
import Perspectives.Persistent (getPerspectContext, tryGetPerspectRol)
import Perspectives.PerspectivesState (defaultRuntimeOptions, getPerspectivesUser, setTopicLogLevel)
import Perspectives.Query.UnsafeCompiler (getRoleInstances)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.ResourceIdentifiers (createDefaultIdentifier, stripNonPublicIdentifiers)
import Perspectives.Sync.VersionedDelta (DeltaEnvelope(..), parseIncomingDelta)
import Perspectives.TypesForDeltas (ContextDelta(..), RoleBindingDelta(..), RolePropertyDelta(..), UniverseRoleDelta(..))
import Partial.Unsafe (unsafePartial)
import Test.PDRInstance (connectPDRs, noBus, pollUntil, testPouchdbUser, withPDR, withTwoPDRs)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (TestSuite, suite, test, testOnly, testSkip)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest installerBootstrapTests

scaffoldTests :: TestSuite
scaffoldTests = suite "PDRInstance scaffold" do
  installerBootstrapTests

  testSkip "start a single PDR instance and read its system identifier" do
    let user = testPouchdbUser "alice"
    withPDR user defaultRuntimeOptions (Just ansiRed) noBus \pdr -> do
      sysId <- runInPDR pdr getSystemIdentifier
      assert "system identifier should equal alice_macbook" (sysId == "alice_macbook")

  test "Start a single PDR instance and count the number of Person instances that are created" do
    let user = testPouchdbUser "alice"
    withPDR user defaultRuntimeOptions (Just ansiRed) noBus \pdr -> do
      runInPDR pdr $ setTopicLogLevel TEST Info
      instancesOfMe <-
        pollUntil 100 (Milliseconds 100.0)
          "Polling for Person instances..." $ do
          runInPDR pdr $ do
            -- Replace the following line with the actual code to count Person instances
            -- Get the indexed context sys:MySocialEnvironment
            mMySocialEnvironment <- lookupIndexedContext mySocialEnvironment
            case mMySocialEnvironment of
              Just mySocialEnvironment -> do
                -- Then get the Persons instance in that context
                persons <- mySocialEnvironment ##= getUnlinkedRoleInstances (EnumeratedRoleType socialEnvironmentPersons)
                infoTest $ "Found persons: " <> (show $ length persons)
                -- pollUntil stops at the first `Just`, so only succeed once there is a Person.
                pure $ if null persons then Nothing else Just persons
              Nothing -> do
                infoTest "No MySocialEnvironment found"
                pure Nothing
      assert "Person count should be 2 initially (one local and one public)" (length instancesOfMe == 2)

  testSkip "start two PDR instances with distinct identifiers" do
    withTwoPDRs
      (testPouchdbUser "alice")
      defaultRuntimeOptions
      (Just ansiRed)
      (testPouchdbUser "bob")
      defaultRuntimeOptions
      (Just ansiMagenta)
      \pdrA pdrB -> do
        sysA <- runInPDR pdrA getSystemIdentifier
        sysB <- runInPDR pdrB getSystemIdentifier
        assert "PDR-A system identifier should equal alice_macbook" (sysA == "alice_macbook")
        assert "PDR-B system identifier should equal bob_macbook" (sysB == "bob_macbook")
        assert "PDR-A and PDR-B should have distinct identifiers" (sysA /= sysB)

  testSkip "start two PDR instances and connect them" do
    withTwoPDRs
      (testPouchdbUser "alice")
      defaultRuntimeOptions
      (Just ansiRed)
      (testPouchdbUser "bob")
      defaultRuntimeOptions
      (Just ansiMagenta)
      \pdrA pdrB -> do
        runInPDR pdrA
          ( do
              setTopicLogLevel TEST Debug
              setTopicLogLevel DELTA Trace
          )
        runInPDR pdrB
          ( do
              setTopicLogLevel BROKER Debug
              setTopicLogLevel SYNC Trace
              setTopicLogLevel TEST Debug
              setTopicLogLevel RESOURCE Trace
          )
        connectPDRs pdrA pdrB
        malice <- runInPDR pdrA do
          muser <- lookupIndexedRole sysMe
          case muser of
            Just user -> binding_ user
            Nothing -> pure Nothing
        mbob <- runInPDR pdrB do
          muser <- lookupIndexedRole sysMe
          case muser of
            Just user -> binding_ user
            Nothing -> pure Nothing
        case malice, mbob of
          Just alice, Just bob -> do
            maliceForBob <- runInPDR pdrB $ tryGetPerspectRol alice
            mbobForAlice <- runInPDR pdrA $ tryGetPerspectRol bob
            case maliceForBob, mbobForAlice of
              Just _, Just _ -> assert "Both PDRs should have each others' Person instance" true
              Just _, Nothing -> assert "Bobs' Person instance should be visible for Alice, too" false
              _, _ -> assert "Both PDRs should have each others' Person instance" false
          _, _ -> assert "Both PDRs should have a `me` instance" false

installerBootstrapTests :: TestSuite
installerBootstrapTests = suite "Installer bootstrap authority" do
  test "signs initial identity keys with the author's Persons witness" do
    name <- liftEffect $ cuid2 "key-bootstrap"
    withPDR (testPouchdbUser name) defaultRuntimeOptions Nothing noBus \pdr -> do
      author <- runInPDR pdr getPerspectivesUser
      let
        storage = perspectivesUser2RoleInstance author
        world = ContextInstance $ createDefaultIdentifier "TheWorld"
        subject = CR $ CalculatedRoleType DEP.theWorldInitializer
      actors <- runInPDR pdr (world ##= getRoleInstances subject)
      case actors of
        [ actor ] -> do
          filler <- runInPDR pdr $ binding_ actor
          equal (Just storage) filler
          for_ [ DEP.perspectivesUsersPublicKey, DEP.perspectivesUsersTransportPublicKey ] \property -> do
            records <- runInPDR pdr $ getDeltasForResource (unwrap storage <> "#" <> property)
            equal 1 (length records)
            for_ records \(DeltaStoreRecord record) ->
              case parseIncomingDelta (unwrap record.signedDelta).encryptedDelta of
                Left failure -> assert failure false
                Right (RolePropertyEnvelope (RolePropertyDelta delta)) -> do
                  equal subject delta.subject
                  case delta.provenance of
                    Nothing -> assert ("The initial key write must contain signed provenance: " <> property) false
                    Just provenance -> do
                      equal (stripNonPublicIdentifiers $ unwrap actor) (unwrap provenance.subjectInstance)
                      equal (stripNonPublicIdentifiers $ unwrap world) (unwrap provenance.evaluationContext)
                      equal (stripNonPublicIdentifiers $ unwrap storage) (unwrap provenance.objectInstance)
                Right _ -> assert "The initial key history must contain a property delta" false
        _ -> assert "Initializer must resolve to the author's Persons instance" false

  test "keeps Installer bootstrap authority and registers installed models as User" do
    name <- liftEffect $ cuid2 "installer-bootstrap"
    withPDR (testPouchdbUser name) defaultRuntimeOptions Nothing noBus \pdr -> do
      system <- ContextInstance <$> runInPDR pdr getMySystem
      let
        installerType = ENR $ EnumeratedRoleType DEP.installer
        userType = ENR $ EnumeratedRoleType DEP.sysUser
      installers <- runInPDR pdr (system ##= getRoleInstances installerType)
      case installers of
        [ installer ] -> do
          author <- runInPDR pdr getPerspectivesUser
          filler <- runInPDR pdr $ binding_ installer
          equal (Just $ perspectivesUser2RoleInstance author) filler
          user <- RoleInstance <$> runInPDR pdr getUserIdentifier
          PerspectContext context <- runInPDR pdr $ getPerspectContext system
          equal (Just user) context.me
          let
            root = ContextInstance $ createDefaultIdentifier $
              (unsafePartial modelUri2ManifestUrl DEP.systemModelName).manifestName <> "_modelRootContext"
          modelInstallers <- runInPDR pdr (root ##= getRoleInstances installerType)
          assert "The model-root Installer must remain separate from the System Installer" $
            length modelInstallers == 1 && modelInstallers /= installers
          let
            assertWitness subjectType subjectInstance role property = do
              witness <- runInPDR pdr $
                findPropertyProvenance author subjectType role property [ SetPropertyValue ]
              case witness of
                Nothing -> assert ("Missing property witness for " <> show subjectType) false
                Just provenance -> do
                  equal subjectInstance provenance.subjectInstance
                  equal system provenance.evaluationContext
          starts <- runInPDR pdr (system ##= getRoleInstances (ENR $ EnumeratedRoleType DEP.startContexts))
          nameDeltas <- join <$> for starts \start -> do
            external <- runInPDR pdr $ binding_ start
            case external of
              Nothing -> assert "An installed StartContext must have its context filler" false *> pure []
              Just role -> do
                assertWitness installerType installer role (EnumeratedPropertyType DEP.rootName)
                runInPDR pdr $ getDeltasForResource (unwrap role <> "#" <> DEP.rootName)
          assert "Initial app names must have property deltas" $ not $ null nameDeltas
          assertPropertyProvenance installerType system installer nameDeltas
          models <- runInPDR pdr (system ##= getRoleInstances (ENR $ EnumeratedRoleType DEP.modelsInUse))
          modelDeltas <- join <$> for models \model -> do
            construction <- runInPDR pdr $ getDeltasForResource (unwrap model)
            equal 2 (length construction)
            for_ construction \(DeltaStoreRecord record) ->
              case parseIncomingDelta (unwrap record.signedDelta).encryptedDelta of
                Right (UniverseRoleEnvelope (UniverseRoleDelta delta)) -> equal userType delta.subject
                Right (ContextEnvelope (ContextDelta delta)) -> equal userType delta.subject
                Left failure -> assert failure false
                Right _ -> assert "Expected registration construction history" false
            filler <- runInPDR pdr $ binding_ model
            for_ filler \_ -> do
              bindings <- runInPDR pdr $ getDeltasForResource (unwrap model <> "#binding")
              assert "A filled registration must retain its binding delta" $ not $ null bindings
              for_ bindings \(DeltaStoreRecord record) ->
                case parseIncomingDelta (unwrap record.signedDelta).encryptedDelta of
                  Right (RoleBindingEnvelope (RoleBindingDelta delta)) -> equal userType delta.subject
                  Left failure -> assert failure false
                  Right _ -> assert "Expected registration binding history" false
            assertWitness userType user model (EnumeratedPropertyType DEP.modelToRemove)
            for_ [ DEP.installedPatch, DEP.installedBuild, DEP.modelToRemove ] \property -> do
              metadata <- runInPDR pdr $ getDeltasForResource (unwrap model <> "#" <> property)
              assert ("A registration must initialize " <> property) $ not $ null metadata
              assertPropertyProvenance userType system user metadata
            runInPDR pdr $ getDeltasForResource (unwrap model <> "#" <> DEP.modelToRemove)
          assert "Installed dependencies must have ModelToRemove deltas" $ not $ null modelDeltas
          assertPropertyProvenance userType system user modelDeltas
        _ -> assert "A fresh System must contain exactly one Installer" false

assertPropertyProvenance :: RoleType -> ContextInstance -> RoleInstance -> Array DeltaStoreRecord -> Aff Unit
assertPropertyProvenance subjectType system subjectInstance records =
  for_ records \(DeltaStoreRecord record) ->
    case parseIncomingDelta (unwrap record.signedDelta).encryptedDelta of
      Left err -> assert ("The stored property delta must decode: " <> err) false
      Right (RolePropertyEnvelope (RolePropertyDelta delta)) -> do
        equal subjectType delta.subject
        case delta.provenance of
          Nothing -> pure unit
          Just provenance -> do
            equal (stripNonPublicIdentifiers $ unwrap subjectInstance) (unwrap provenance.subjectInstance)
            equal (stripNonPublicIdentifiers $ unwrap system) (unwrap provenance.evaluationContext)
      Right _ -> assert "The property history must contain property deltas" false
