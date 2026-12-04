-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.RebootModelCompilation where

import Prelude

import Control.Monad.Error.Class (catchError, throwError, try)
import Data.Array (difference, head)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Effect.Exception (error, message)
import Foreign.Object as Object
import Perspectives.Assignment.RunAction (runContextActionWithArguments)
import Perspectives.CoreTypes (MonadPerspectives, (##=))
import Perspectives.DomeinCache (lookupStableModelUri, retrieveDomeinFile, storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.Me (computeMe_)
import Perspectives.Instances.ObjectGetters (binding_, getProperty)
import Perspectives.Persistent (getPerspectContext, getPerspectRol)
import Perspectives.PerspectivesState (defaultRuntimeOptions)
import Perspectives.Query.UnsafeCompiler (getRoleInstances)
import Perspectives.Representation.Action (Action(..), ActionEffect(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, Value(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..), roletype2string)
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, runMonadPerspectivesTransaction')
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sidecar.ToStable (toStable)
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.PublicationRecovery as Publication
import Test.RebootPropertyProvenance as Fixture
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  theSuite
  Publication.theSuite

theSuite :: TestSuite
theSuite = suite "Reboot model compilation without executing reboot actions" do
  test "compiles the setup models and executes native authority handoffs without creating CouchDB databases" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus
      "test/pdr-snapshot/universe/alice"
      \pdr ->
        runInPDR pdr do
          Fixture.compileModel "model://perspectives.domains#System" "model://perspectives.domains#tiodn6tcyc" "7.0" "src/model/systemmodels/perspectivesSysteem@7.0.arc"
          Fixture.compileModel couchdb "model://perspectives.domains#xyfxpg3lzq" "12.4" "src/model/systemmodels/couchdbManagement@12.4.arc"
          Fixture.compileModel tools "model://joopringelberg.nl#ncr77pkxia" "1.0" "src/model/testmodels/repositoryTools@1.0.arc"
          toolsApp <- Fixture.newContext $ tools <> "$TestApp"
          Fixture.indexContext (tools <> "$RepositoryToolsApp") toolsApp.context
          Fixture.compileModel reboot "model://joopringelberg.nl#p80ohyse8t" "2.0" "src/model/testmodels/rebootUniverse@2.0.arc"
          Fixture.compileModel "model://joopringelberg.nl#TestModelDependencies" "model://joopringelberg.nl#TestModelDependencies" "1.0" "src/model/testmodels/modelDependenciesTest@1.0.arc"
          Fixture.compileModel "model://joopringelberg.nl#PublicationProvenance" "model://joopringelberg.nl#PublicationProvenance" "1.0" "src/model/testmodels/publicationProvenance@1.0.arc"
          app <- Fixture.newContext $ couchdb <> "$CouchdbManagementApp"
          Fixture.indexContext (couchdb <> "$MyCouchdbApp") app.context
          manager <- Fixture.calculatedSubject $ couchdb <> "$CouchdbManagementApp$Manager"
          registrations <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbManagementApp$CouchdbServers")
          before <- app.context ##= getRoleInstances registrations
          -- Credentials are not set in the first stage, so no HTTP database creation is triggered.
          withFirstStageOnly "RegisterPerspectivesServer" $
            invoke manager (tools <> "$RegisterPerspectivesServer") app.context [ [ "unused" ], [ "unused" ] ]
          after <- app.context ##= getRoleInstances registrations
          case difference after before of
            [ registration ] -> do
              url <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbManagementApp$CouchdbServers$Url"
              values <- registration ##= getProperty url
              liftAff $ equal [ Value "https://perspectives.domains/" ] values
              Fixture.witness manager registration (couchdb <> "$CouchdbManagementApp$CouchdbServers$Url") app.context
            _ -> liftAff $ assert "The calculated Manager must create exactly one registration" false

          actor <- computeMe_
          server <- Fixture.newContext $ couchdb <> "$CouchdbServer"
          admin <- Fixture.newRole server.context $ couchdb <> "$CouchdbServer$Admin"
          Fixture.linkRole admin actor
          PerspectRol adminRole <- getPerspectRol admin
          void $ cacheEntity admin $ PerspectRol adminRole { isMe = true }
          source <- Fixture.newTester tools "CreateBigBangsDatabase" actor
          toolsReference <- Fixture.newRole source.context $ tools <> "$CreateBigBangsDatabase$ToolsApp"
          Fixture.linkRole toolsReference toolsApp.external
          adminType <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbServer$Admin")
          withFirstStageOnly "InitialiseBigBangsDatabase" $
            invoke adminType (tools <> "$InitialiseBigBangsDatabase") server.context [ [ unwrap source.context ] ]
          databaseType <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbServer$BespokeDatabases")
          databaseReferences <- server.context ##= getRoleInstances databaseType
          database <- case databaseReferences of
            [ reference ] -> do
              Fixture.witness adminType reference (couchdb <> "$CouchdbServer$BespokeDatabases$EnteredDatabaseName") server.context
              filler <- binding_ reference
              case filler of
                Just external -> do
                  PerspectRol role <- getPerspectRol external
                  pure { context: role.context, external }
                Nothing -> throwError $ error "The native Admin did not construct a database context"
            _ -> throwError $ error "The native Admin must create exactly one database registration"
          databaseAdmin <- Fixture.calculatedSubject $ couchdb <> "$BespokeDatabase$CBAdmin"
          databaseActors <- database.context ##= getRoleInstances databaseAdmin
          liftAff $ equal [ admin ] databaseActors
          Fixture.witness databaseAdmin database.external (couchdb <> "$BespokeDatabase$External$Endorsed") database.context
          ownerType <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$BespokeDatabase$Owner")
          owner <- Fixture.newRole database.context $ couchdb <> "$BespokeDatabase$Owner"
          Fixture.linkRole owner admin
          PerspectRol ownerRole <- getPerspectRol owner
          void $ cacheEntity owner $ PerspectRol ownerRole { isMe = true }
          invoke ownerType (tools <> "$PublishBigBangsDatabase") database.context []
          public <- toStable $ EnumeratedPropertyType $ couchdb <> "$BespokeDatabase$External$Public"
          publicValues <- database.external ##= getProperty public
          liftAff $ equal [ Value "true" ] publicValues
          Fixture.witness ownerType database.external (couchdb <> "$BespokeDatabase$External$Public") database.context
          Fixture.modelWritingAuthorities server.context admin actor

          aspectContext <- Fixture.newContext $ tools <> "$AddModel"
          for_
            [ { namespace: "perspectives.domains"
              , models:
                  [ Tuple "Couchdb" "4.0"
                  , Tuple "Serialise" "3.0"
                  , Tuple "Sensor" "3.0"
                  , Tuple "Utilities" "3.0"
                  , Tuple "System" "7.0"
                  , Tuple "BodiesWithAccounts" "5.0"
                  , Tuple "Parsing" "3.0"
                  , Tuple "HelpLib" "1.0"
                  , Tuple "Files" "3.0"
                  , Tuple "CouchdbManagement" "12.4"
                  , Tuple "RabbitMQ" "2.0"
                  , Tuple "BrokerServices" "7.0"
                  , Tuple "HyperContext" "1.0"
                  , Tuple "Introduction" "1.0"
                  , Tuple "HelpProject" "3.0"
                  , Tuple "Disconnect" "1.1"
                  , Tuple "RepositoryRegistry" "1.0"
                  , Tuple "SharedFileServices" "4.0"
                  ]
              }
            , { namespace: "joopringelberg.nl"
              , models:
                  [ Tuple "RepositoryTools" "1.0"
                  , Tuple "RebootUniverse" "2.0"
                  , Tuple "SynchronisationTestModel" "2.0"
                  , Tuple "TwoPDRDestructiveTests" "1.0"
                  , Tuple "StateTestModel" "1.0"
                  , Tuple "SinglePDRDestructiveTests" "2.0"
                  , Tuple "TransactionExecutionTests" "1.0"
                  , Tuple "AMQPtestSetup" "1.0"
                  , Tuple "AMQPtestModel" "1.0"
                  ]
              }
            ]
            \group -> for_ group.models \(Tuple model version) -> do
              setup <- Fixture.newTester reboot ("AddModel_" <> model) actor
              invoke setup.subject "RunTest" setup.context []
              PerspectContext setupContext <- getPerspectContext setup.context
              let
                versions =
                  if model == "System" then "Couchdb=4.0; Serialise=3.0; Sensor=3.0; Utilities=3.0"
                  else ""
              for_
                [ { property: "AddModel$External$NameSpace", value: group.namespace }
                , { property: "AddModel$External$ModelName", value: model }
                , { property: "AddModel$External$VersionNumber", value: version }
                , { property: "AddModel$External$ModelVersions", value: versions }
                , { property: "AddModel$External$StartTest", value: "true" }
                , { property: "Test$External$TestName", value: "Add the model " <> model }
                ]
                \expected -> do
                  property <- toStable $ EnumeratedPropertyType $ tools <> "$" <> expected.property
                  values <- setupContext.buitenRol ##= getProperty property
                  otherValues <- aspectContext.external ##= getProperty property
                  liftAff do
                    assert (model <> " must initialise " <> expected.property) $ values == [ Value expected.value ]
                    equal [] otherValues

invoke :: RoleType -> String -> ContextInstance -> Array (Array String) -> MonadPerspectives Unit
invoke subject name context arguments =
  catchError
    ( runMonadPerspectivesTransaction' doNotShareWithPeers subject $
        runContextActionWithArguments (roletype2string subject) name (unwrap context) arguments
    )
    (\failure -> throwError $ error $ name <> ": " <> message failure)

withFirstStageOnly :: String -> MonadPerspectives Unit -> MonadPerspectives Unit
withFirstStageOnly name operation = do
  modelId <- lookupStableModelUri $ ModelUri tools
  original@(DomeinFile model) <- retrieveDomeinFile modelId
  case model.declaredContextActions of
    Nothing -> throwError $ error "Missing declared setup actions"
    Just declarations -> case Object.lookup (tools <> "$" <> name) declarations of
      Nothing -> throwError $ error $ "Missing action " <> name
      Just declaration -> do
        let Action action = declaration.action
        let ActionEffect effect = action.qfd
        case head effect.stages of
          Nothing -> throwError $ error $ "Missing first stage for " <> name
          Just first -> do
            let shortened = declaration { action = Action action { qfd = ActionEffect effect { stages = [ first ] } } }
            void $ storeDomeinFileInCache modelId $ DomeinFile model
              { declaredContextActions = Just $ Object.insert (tools <> "$" <> name) shortened declarations }
            result <- try operation
            void $ storeDomeinFileInCache modelId original
            case result of
              Left failure -> throwError failure
              Right _ -> pure unit

couchdb :: String
couchdb = "model://perspectives.domains#CouchdbManagement"

tools :: String
tools = "model://joopringelberg.nl#RepositoryTools"

reboot :: String
reboot = "model://joopringelberg.nl#RebootUniverse"
