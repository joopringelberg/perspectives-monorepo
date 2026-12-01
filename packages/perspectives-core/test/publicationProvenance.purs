-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.PublicationProvenance where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (runExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Array (difference, filterA, length, null)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, error)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Foreign.Object as Object
import Main.RecompileBasicModels (UninterpretedDomeinFile(..))
import Node.Encoding (Encoding(..))
import Node.FS.Aff (readTextFile)
import Partial.Unsafe (unsafePartial)
import Perspectives.ApiTypes (ContextSerialization(..), PropertySerialization(..), RolSerialization(..))
import Perspectives.Assignment.Update (setProperty)
import Perspectives.Checking.PropertyProvenance (checkPropertyProvenance, findPropertyProvenance, witnessSearchDiagnostics)
import Perspectives.CoreTypes (LogLevel(..), LogTopic(..), MonadPerspectives, (##=))
import Perspectives.CollectAffectedContexts (aisInPropertyDelta)
import Perspectives.Cuid2 (cuid2)
import Perspectives.Identifiers (buitenRol, modelUri2ModelUrl)
import Perspectives.Instances.Builders (createAndAddRoleInstance, constructContext)
import Perspectives.Instances.ObjectGetters (binding_, context_, contextType_, roleType_)
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (lookupIndexedContext)
import Perspectives.Persistence.API (getDocument_)
import Perspectives.Persistence.DeltaStore (getDeltasForResource)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.PerspectivesState (defaultRuntimeOptions, disableAllLogging, getPerspectivesUser, setTopicLogLevel)
import Perspectives.Query.UnsafeCompiler (getRoleInstances)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), IndexedContext(..), RoleType(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.RunMonadPerspectivesTransaction (runMonadPerspectivesTransaction', shareWithPeers)
import Perspectives.Sidecar.StableIdMapping (ModelUri(..), Stable)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.SaveUserData (setFirstBinding)
import Perspectives.Sync.VersionedDelta (DeltaEnvelope(..), parseIncomingDelta)
import Perspectives.TypePersistence.LoadArc (loadCompileAndStoreArcFile_)
import Perspectives.TypesForDeltas (RolePropertyDelta(..), RolePropertyDeltaType(..))
import Test.PDRInstance (SynchronisationResult, noBus, pollUntil, settleAndSave, snapshotExists, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.SinglePDRScaffold (TestModelLoadMethod(..), emptyLogConfiguration, executeModelTest, loadModel)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest $ suite "RepositoryTools publication provenance" do
  test "publishes a fresh probe model with concrete authority for all five writes" do
    suffix <- liftEffect $ cuid2 "publication-provenance"
    let name = "PublicationProvenance_" <> suffix
    let namespace = "model://joopringelberg.nl#" <> name
    let
      cfg =
        { testAppManager: namespace <> "$TestApp$Manager"
        , testsType: namespace <> "$TestApp$Tests"
        , testTimeLimit: Milliseconds 120000.0
        , testNameProperty: tools <> "$Test$External$TestName"
        , testSucceededProperty: tools <> "$Test$External$TestSucceeded"
        }
    source <- replaceAll (Pattern "PublicationProvenance") (Replacement name) <$>
      readTextFile UTF8 "src/model/testmodels/publicationProvenance@1.0.arc"
    exists <- snapshotExists snapshotDirectory
    unless exists $ throwError $ error $ "Required model snapshot is missing: " <> snapshotDirectory
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr -> do
      runInPDR pdr do
        disableAllLogging
        setTopicLogLevel AUTH Warn
        setTopicLogLevel INSTALL Warn
      loadModel pdr $ CompileModelFromSource
        { modelUri: "model://joopringelberg.nl#ncr77pkxia@1.0"
        , sourcePath: "src/model/testmodels/repositoryTools@1.0.arc"
        , modelUriReadable: tools <> "@1.0"
        , basedOnVersion: Nothing
        }
      modelCuid <- liftEffect $ cuid2 name
      let stableUri = "model://joopringelberg.nl#" <> modelCuid
      runInPDR pdr do
        result <- runMonadPerspectivesTransaction' shareWithPeers (ENR $ EnumeratedRoleType DEP.sysUser)
          $ loadCompileAndStoreArcFile_ (ModelUri $ stableUri <> "@1.0" :: ModelUri Stable)
              source
              true
              modelCuid
              (namespace <> "@1.0")
              Nothing
              Nothing
        case result of
          Left errors -> throwError $ error $ "Publication harness compilation failed: " <> show errors
          Right _ -> pure unit
      app <- pollUntil 100 (Milliseconds 100.0) "Publication test app" $
        runInPDR pdr do
          IndexedContext indexed <- toStable $ IndexedContext $ namespace <> "$" <> name <> "App"
          lookupIndexedContext indexed
      couchdbApp <- pollUntil 100 (Milliseconds 100.0) "CouchDB management app" $
        runInPDR pdr do
          IndexedContext indexed <- toStable $ IndexedContext $ couchdb <> "$MyCouchdbApp"
          lookupIndexedContext indexed
      serverType <- runInPDR pdr $ toStable $ EnumeratedRoleType $ couchdb <> "$CouchdbManagementApp$CouchdbServers"
      serversBefore <- runInPDR pdr (couchdbApp ##= getRoleInstances (ENR serverType))
      setup <- executeModelTest pdr app (tools <> "$ManageCouchdb") emptyLogConfiguration cfg
      assertSucceeded setup
      repositoryRegistration <- runInPDR pdr do
        serversAfter <- couchdbApp ##= getRoleInstances (ENR serverType)
        server <- requireOne "new CouchDB server registration" (difference serversAfter serversBefore)
          >>= requireBinding
          >>= context_
          >>= requireOne "new CouchDB server"
        admin <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbServer$Admin")
        registration <- toStable $ EnumeratedRoleType $ couchdb <> "$CouchdbServer$Repositories"
        repositoryType <- toStable $ ContextType $ couchdb <> "$Repository"
        repositoryAdminType <- toStable $ EnumeratedRoleType $ couchdb <> "$Repository$Admin"
        serverAdmin <- oneRole server (couchdb <> "$CouchdbServer$Admin")
        namespaceProperty <- toStable $ EnumeratedPropertyType "model://perspectives.domains#System$ManifestCollection$External$NameSpace_"
        runMonadPerspectivesTransaction' shareWithPeers admin do
          created <- createAndAddRoleInstance registration (unwrap server) $ RolSerialization
            { id: Nothing
            , properties: PropertySerialization Object.empty
            , binding: Nothing
            }
          registered <- case created of
            Nothing -> lift $ throwError $ error "Could not create an isolated repository registration"
            Just role -> pure role
          constructed <- runExceptT $ constructContext (Just $ ENR registration) $ ContextSerialization
            { id: Nothing
            , ctype: unwrap repositoryType
            , prototype: Nothing
            , rollen: Object.empty
            , externeProperties: PropertySerialization Object.empty
            }
          repository <- case constructed of
            Left err -> lift $ throwError $ error $ "Could not construct the isolated repository: " <> show err
            Right context -> pure context
          void $ setFirstBinding registered (RoleInstance $ buitenRol $ unwrap repository) Nothing
          owner <- createAndAddRoleInstance repositoryAdminType (unwrap repository) $ RolSerialization
            { id: Nothing, properties: PropertySerialization Object.empty, binding: Just $ unwrap serverAdmin }
          when (not $ isJust owner) $ lift $ throwError $ error "Could not assign the isolated repository administrator"
          setProperty [ registered ] namespaceProperty Nothing [ Value "joopringelberg_nl" ]
          pure registered
      settleAndSave pdr
      runInPDR pdr do
        admin <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbServer$Admin")
        property <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbServer$Repositories$NameSpace"
        runMonadPerspectivesTransaction' shareWithPeers admin $
          setProperty [ repositoryRegistration ] property Nothing [ Value "joopringelberg.nl" ]
      settleAndSave pdr
      result <- executeModelTest pdr app (namespace <> "$PublishProbe")
        { pdr: [ { topic: AUTH, logLevel: Warn }, { topic: RESOURCE, logLevel: Warn } ] }
        cfg
      assertSucceeded result
      settleAndSave pdr
      runInPDR pdr do
        testsType <- toStable $ EnumeratedRoleType cfg.testsType
        cases <- app ##= getRoleInstances (ENR testsType)
        probeType <- toStable $ ContextType $ namespace <> "$PublishProbe"
        probe <- findProbe probeType cases
        repository <- boundContext probe (tools <> "$AddModel$Repository")
        manifest <- boundContext probe (tools <> "$AddModel$Manifest")
        version <- oneRole probe (tools <> "$AddModel$Version") >>= requireBinding
        manifestRole <- oneRole repository "model://perspectives.domains#CouchdbManagement$Repository$Manifests"
        versionRole <- oneRole manifest "model://perspectives.domains#CouchdbManagement$ModelManifest$Versions"
        external <- oneRole probe (namespace <> "$PublishProbe$External")
        for_
          [ { role: manifestRole, property: "model://perspectives.domains#System$ManifestCollection$Manifests$LocalModelName", upload: false, shared: true }
          , { role: versionRole, property: "model://perspectives.domains#System$ModelManifest$Versions$Version", upload: false, shared: true }
          , { role: version, property: "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ArcFile", upload: false, shared: true }
          , { role: version, property: "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ArcFile", upload: true, shared: true }
          , { role: external, property: tools <> "$Test$External$TestSucceeded", upload: false, shared: false }
          ]
          \write -> assertWrite write
      let location = unsafePartial $ modelUri2ModelUrl $ stableUri <> "@1.0"
      published <- runInPDR pdr do
        UninterpretedDomeinFile document <- getDocument_ location.repositoryUrl location.documentName
        pure document
      equal stableUri (unwrap published.id)
      equal namespace published.namespace
      equal source published.arc
      log $ "Published probe model: " <> location.repositoryUrl <> "/" <> location.documentName

tools :: String
tools = "model://joopringelberg.nl#RepositoryTools"

couchdb :: String
couchdb = "model://perspectives.domains#CouchdbManagement"

snapshotDirectory :: String
snapshotDirectory = "test/pdr-snapshot/universe/alice"

assertSucceeded :: SynchronisationResult -> Aff Unit
assertSucceeded = case _ of
  Left failure -> throwError failure.err
  Right result -> assert result.testName result.testSucceeded

findProbe :: ContextType -> Array RoleInstance -> MonadPerspectives ContextInstance
findProbe probeType roles = do
  contexts <- traverse (context_ <=< requireBinding) roles
  matching <- filterA (\ctx -> (_ == probeType) <$> contextType_ ctx) (join contexts)
  requireOne "PublishProbe context" matching

oneRole :: ContextInstance -> String -> MonadPerspectives RoleInstance
oneRole context name = do
  roleType <- toStable $ EnumeratedRoleType name
  (context ##= getRoleInstances (ENR roleType)) >>= requireOne name

boundContext :: ContextInstance -> String -> MonadPerspectives ContextInstance
boundContext context name = oneRole context name >>= requireBinding >>= context_ >>= requireOne name

requireBinding :: RoleInstance -> MonadPerspectives RoleInstance
requireBinding role = binding_ role >>= case _ of
  Nothing -> throwError $ error $ "Unfilled test role: " <> unwrap role
  Just filler -> pure filler

requireOne :: forall a. String -> Array a -> MonadPerspectives a
requireOne _ [ value ] = pure value
requireOne label values = throwError $ error $ "Expected exactly one " <> label <> "; found " <> show (length values)

assertWrite :: { role :: RoleInstance, property :: String, upload :: Boolean, shared :: Boolean } -> MonadPerspectives Unit
assertWrite write = do
  property <- toStable $ EnumeratedPropertyType write.property
  author <- getPerspectivesUser
  subject <- ENR <$> toStable (EnumeratedRoleType $ tools <> "$AddModel$Tester")
  witness <- findPropertyProvenance author subject write.role property [ SetPropertyValue ]
  case witness of
    Nothing -> do
      diagnostic <- witnessSearchDiagnostics author
      throwError $ error $ "No publication witness for " <> write.property <> ". " <> diagnostic
    Just proof -> checkPropertyProvenance author subject write.role property SetPropertyValue proof >>= case _ of
      Left reason -> throwError $ error $ "Publication witness rejected: " <> reason
      Right _ -> pure unit
  unless write.shared do
    actualType <- roleType_ write.role
    users <- runMonadPerspectivesTransaction' shareWithPeers subject $
      aisInPropertyDelta write.role write.role property property actualType
    unless (null users) $ throwError $ error $ "Expected a local-only completion write; recipients: " <> show users
  records <- getDeltasForResource $ unwrap write.role <> "#" <> unwrap property
  matching <- filterA (matchesWrite subject) records
  when (null matching) $ throwError $ error $ "No matching signed publication delta for " <> write.property
  where
  matchesWrite subject (DeltaStoreRecord record) =
    pure case parseIncomingDelta (unwrap record.signedDelta).encryptedDelta of
      Right (RolePropertyEnvelope (RolePropertyDelta delta)) ->
        delta.subject == subject
          && delta.deltaType == (if write.upload then UploadFile else SetProperty)
          && (not write.shared || isJust delta.provenance)
      _ -> false
