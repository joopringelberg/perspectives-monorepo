-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.RebootPropertyProvenance where

import Prelude

import Control.Monad.AvarMonadAsk (modify)
import Control.Monad.Error.Class (throwError)
import Data.Array (elem, filterA, last, nub)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.MediaType (MediaType(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (error)
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Foreign.Object as Object
import Foreign (unsafeToForeign)
import Node.Encoding (Encoding(..))
import Node.FS.Aff (readTextFile)
import Partial.Unsafe (unsafePartial)
import Perspectives.Assignment.RunAction (runContextActionWithArguments)
import Perspectives.Checking.PropertyProvenance (checkPropertyProvenance, findPropertyProvenance, refutedPropertyProvenance)
import Perspectives.Checking.Authorization (roleHasPerspectiveOnRoleWithVerb)
import Perspectives.CompileAssignment (compileAssignment)
import Perspectives.ContextAndRole (defaultContextRecord, defaultRolRecord)
import Perspectives.CoreTypes (MonadPerspectives, (##=), (##>), (###=))
import Perspectives.Cuid2 (cuid2)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.Extern.Couchdb (createSystemUser)
import Perspectives.Identifiers (modelUri2LocalName)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.Instances.ObjectGetters (binding_, getMe, getPreferredUserRoleType)
import Perspectives.Instances.Me (computeMe_, getMyType)
import Perspectives.InvertedQuery.Storable (removeInvertedQueriesContributedByModel, saveInvertedQueries)
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (getMySystem)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.PerspectivesState (clearQueryCache, defaultRuntimeOptions, getPerspectivesUser, setModelUri)
import Perspectives.Persistent (entitiesDatabaseName, getPerspectContext, getPerspectRol, modelDatabaseName)
import Perspectives.Persistence.API (addAttachment, addDocument, getDocument, toFile)
import Perspectives.Query.UnsafeCompiler (compileFunction, getRoleInstances)
import Perspectives.Query.QueryTypes (Calculation(..))
import Perspectives.Representation.Class.PersistentType (getState)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.Role (perspectivesOfRoleType)
import Perspectives.Representation.Action (Action(..), ActionEffect(..))
import Perspectives.Representation.Perspective (Perspective(..))
import Perspectives.Representation.State (State(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), IndexedContext(..), RoleType(..), StateIdentifier(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Representation.Verbs as Verbs
import Perspectives.ResourceIdentifiers (resourceIdentifier2WriteDocLocator)
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, evaluateStates, runMonadPerspectivesTransaction', runSterileTransaction)
import Perspectives.ScheduledAssignment (StateEvaluation(..))
import Perspectives.Sidecar.StableIdMapping (ModelUri(..), fromLocalModels, fromRepository, loadStableMapping)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.TypePersistence.LoadArc (loadAndCompileArcFileWithSidecar_)
import Perspectives.Types.ObjectGetters (getContextActionFromUnqualifiedName, propertiesInPerspective, roleAspectsClosure, supportsPropertyForVerb)
import Test.PDRInstance (noBus, pollUntil, settleAndSave, snapshotExists, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)
import Simple.JSON (writeJSON)

main :: Effect Unit
main = runTest theSuite

modelWritingAuthorities :: ContextInstance -> RoleInstance -> RoleInstance -> MonadPerspectives Unit
modelWritingAuthorities server admin actor = do
  author <- getPerspectivesUser
  modelRepository <- newContext $ couchdb <> "$Repository"
  modelRepositoryReference <- newRole server $ couchdb <> "$CouchdbServer$Repositories"
  linkRole modelRepositoryReference modelRepository.external
  repositoryAdmin <- newRole modelRepository.context $ couchdb <> "$Repository$Admin"
  linkRole repositoryAdmin admin
  modelManifest <- newContext $ couchdb <> "$ModelManifest"
  manifestReference <- newRole modelRepository.context $ couchdb <> "$Repository$Manifests"
  linkRole manifestReference modelManifest.external
  modelAuthor <- newRole modelManifest.context $ couchdb <> "$ModelManifest$Author"
  linkRole modelAuthor repositoryAdmin
  modelVersion <- newContext $ couchdb <> "$VersionedModelManifest"
  versionReference <- newRole modelManifest.context $ couchdb <> "$ModelManifest$Versions"
  linkRole versionReference modelVersion.external
  versionAuthor <- newRole modelVersion.context $ couchdb <> "$VersionedModelManifest$Author"
  linkRole versionAuthor modelAuthor
  translation <- newRole modelVersion.context $ couchdb <> "$VersionedModelManifest$Translation"
  modelTester <- newTester reboot "AddModel_Couchdb" actor
  for_
    [ { role: "Repository", filler: modelRepository.external }
    , { role: "Manifest", filler: modelManifest.external }
    , { role: "Version", filler: modelVersion.external }
    ]
    \reference -> do
      role <- newRole modelTester.context $ tools <> "$AddModel$" <> reference.role
      linkRole role reference.filler
  repositorySubject <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$Repository$Admin")
  modelSubject <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$ModelManifest$Author")
  versionSubject <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$VersionedModelManifest$Author")
  for_
    [ { subject: repositorySubject, storage: manifestReference, property: system <> "$ManifestCollection$Manifests$LocalModelName", context: modelRepository.context }
    , { subject: repositorySubject, storage: manifestReference, property: couchdb <> "$Repository$Manifests$EnteredModelCuid", context: modelRepository.context }
    , { subject: modelSubject, storage: versionReference, property: system <> "$ModelManifest$Versions$Version", context: modelManifest.context }
    , { subject: versionSubject, storage: modelVersion.external, property: couchdb <> "$VersionedModelManifest$External$ArcFile", context: modelVersion.context }
    , { subject: versionSubject, storage: modelVersion.external, property: couchdb <> "$VersionedModelManifest$External$Store", context: modelVersion.context }
    , { subject: versionSubject, storage: modelVersion.external, property: couchdb <> "$VersionedModelManifest$External$AutoUpload", context: modelVersion.context }
    , { subject: versionSubject, storage: translation, property: couchdb <> "$VersionedModelManifest$Translation$GenerateYaml", context: modelVersion.context }
    ]
    \target -> do
      witness target.subject target.storage target.property target.context
      property <- toStable $ EnumeratedPropertyType target.property
      proof <- findPropertyProvenance author modelTester.subject target.storage property [ SetPropertyValue ]
      liftAff $ assert "AddModel's Tester must not retain native model-writing permissions" $ not $ isJust proof

theSuite :: TestSuite
theSuite = suite "Big Bang provenance and completion without reboot operations" do
  wwwUserConstruction
  test "witnesses setup writes through stored references despite different receiver indexes" do
    exists <- snapshotExists snapshotDirectory
    unless exists $ throwError $ error $ "Required model snapshot is missing: " <> snapshotDirectory
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
      runInPDR pdr do
        brokerType <- toStable $ ContextType broker
        compileModel system "model://perspectives.domains#tiodn6tcyc" "7.0" "src/model/systemmodels/perspectivesSysteem@7.0.arc"
        registrationContext <- newContext $ system <> "$PerspectivesSystem"
        installerActor <- newRole registrationContext.context $ system <> "$PerspectivesSystem$Installer"
        author <- getPerspectivesUser
        linkRole installerActor (perspectivesUser2RoleInstance author)
        registration <- newRole registrationContext.context $ system <> "$PerspectivesSystem$ModelsInUse"
        installerRoleType <- toStable $ EnumeratedRoleType $ system <> "$PerspectivesSystem$Installer"
        let installerType = ENR installerRoleType
        for_ [ Verbs.Create, Verbs.Fill ] \verb -> do
          permission <- roleHasPerspectiveOnRoleWithVerb installerType installerRoleType [ verb ] Nothing Nothing
          liftAff $ assert ("Installer must authorize its own bootstrap verb " <> show verb) case permission of
            Right true -> true
            _ -> false
        registrationType <- toStable $ EnumeratedRoleType $ system <> "$PerspectivesSystem$ModelsInUse"
        for_ [ Verbs.Create, Verbs.CreateAndFill, Verbs.Fill ] \verb -> do
          permission <- roleHasPerspectiveOnRoleWithVerb installerType registrationType [ verb ] Nothing Nothing
          liftAff $ assert ("Installer must authorize registration verb " <> show verb) case permission of
            Right true -> true
            _ -> false
        for_ [ "InstalledPatch", "InstalledBuild", "ModelToRemove" ] \property ->
          witness installerType registration (system <> "$PerspectivesSystem$ModelsInUse$" <> property) registrationContext.context
        compileModel couchdb "model://perspectives.domains#xyfxpg3lzq" "12.4" "src/model/systemmodels/couchdbManagement@12.4.arc"
        compileModel broker (unwrap brokerType) "7.0" "src/model/systemmodels/BrokerServices@7.0.arc"
        compileModel tools "model://joopringelberg.nl#ncr77pkxia" "1.0" "src/model/testmodels/repositoryTools@1.0.arc"
        toolsApp <- newContext $ tools <> "$TestApp"
        indexContext (tools <> "$RepositoryToolsApp") toolsApp.context
        compileModel reboot "model://joopringelberg.nl#p80ohyse8t" "2.0" "src/model/testmodels/rebootUniverse@2.0.arc"

        app <- newContext $ couchdb <> "$CouchdbManagementApp"
        indexContext (couchdb <> "$MyCouchdbApp") app.context
        manager <- calculatedSubject $ couchdb <> "$CouchdbManagementApp$Manager"
        actors <- app.context ##= getRoleInstances manager
        actor <- case actors of
          [ authorRole ] -> pure authorRole
          _ -> throwError $ error "The snapshot must contain exactly one author-linked me role"
        installation <- newContext $ system <> "$PerspectivesSystem"
        installationUser <- newRole installation.context $ system <> "$PerspectivesSystem$User"
        linkRole installationUser actor
        otherInstallation <- newContext $ system <> "$PerspectivesSystem"
        indexContext (system <> "$MySystem") otherInstallation.context
        stateCondition (system <> "$PerspectivesSystem$NoGlobalUpgradeHook") (unwrap installation.context) true
        globalHook <- newRole installation.context $ system <> "$PerspectivesSystem$GlobalUpgradeHook"
        stateCondition (system <> "$PerspectivesSystem$NoGlobalUpgradeHook") (unwrap installation.context) false
        stateCondition (system <> "$PerspectivesSystem$GlobalUpgradeHook$Unfilled") (unwrap globalHook) true
        domainContext <- newContext system
        domainHook <- newRole domainContext.context $ system <> "$SystemDataUpgrade"
        linkRole globalHook domainHook
        stateCondition (system <> "$PerspectivesSystem$GlobalUpgradeHook$Unfilled") (unwrap globalHook) false
        installationSubject <- ENR <$> toStable (EnumeratedRoleType $ system <> "$PerspectivesSystem$User")
        witness installationSubject domainHook (system <> "$SystemDataUpgrade$LastHandledUpgrade") installation.context

        manifest <- newContext $ couchdb <> "$ModelManifest"
        manifestAuthor <- newRole manifest.context $ couchdb <> "$ModelManifest$Author"
        linkRole manifestAuthor actor
        installedModel <- newRole installation.context $ system <> "$PerspectivesSystem$ModelsInUse"
        manifestSubject <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$ModelManifest$Author")
        visitor <- calculatedSubject $ couchdb <> "$ModelManifest$Visitor"
        witness installationSubject installedModel (system <> "$PerspectivesSystem$ModelsInUse$ModelToRemove") installation.context
        modelToRemove <- toStable $ EnumeratedPropertyType $ system <> "$PerspectivesSystem$ModelsInUse$ModelToRemove"
        for_ [ manifestSubject, visitor ] \subject -> do
          proof <- findPropertyProvenance author subject installedModel modelToRemove [ SetPropertyValue ]
          liftAff $ assert "Manifest roles must delegate installation writes to its User" $ not $ isJust proof
        unrelatedInstallation <- newRole otherInstallation.context $ system <> "$PerspectivesSystem$ModelsInUse"
        unrelatedProof <- findPropertyProvenance author installationSubject unrelatedInstallation modelToRemove [ SetPropertyValue ]
        liftAff $ assert "The installation User must not authorize an unrelated installation" $ not $ isJust unrelatedProof
        otherApp <- newContext $ couchdb <> "$CouchdbManagementApp"
        indexContext (couchdb <> "$MyCouchdbApp") otherApp.context

        server <- newContext $ couchdb <> "$CouchdbServer"
        registration <- newRole app.context $ couchdb <> "$CouchdbManagementApp$CouchdbServers"
        linkRole registration server.external
        admin <- newRole server.context $ couchdb <> "$CouchdbServer$Admin"
        linkRole admin actor
        for_ [ "AuthorizedDomain", "Password", "SpecificUserName" ] \property ->
          witness manager admin (system <> "$WithCredentials$" <> property) app.context
        tester <- newTester tools "ManageCouchdb" actor
        appReference <- newRole tester.context $ tools <> "$ManageCouchdb$CouchdbApp"
        linkRole appReference app.external
        witness manager server.external (couchdb <> "$CouchdbServer$External$Name") app.context
        name <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbServer$External$Name"
        testerNameProof <- findPropertyProvenance author tester.subject server.external name [ SetPropertyValue ]
        liftAff $ assert "Server setup must use the app Manager, not Tester" $ not $ isJust testerNameProof

        for_ [ "CreatePerspectivesDomainsRepository", "CreateJoopringelbergNlRepository" ] \testCase -> do
          repository <- newRole server.context $ couchdb <> "$CouchdbServer$Repositories"
          repositoryContext <- newContext $ couchdb <> "$Repository"
          linkRole repository repositoryContext.external
          repositoryTester <- newTester tools testCase actor
          serverReference <- newRole repositoryTester.context $ tools <> "$" <> testCase <> "$Server"
          linkRole serverReference server.external
          adminType <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbServer$Admin")
          witness adminType repository (couchdb <> "$CouchdbServer$Repositories$NameSpace") server.context
          namespace <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbServer$Repositories$NameSpace"
          testerProof <- findPropertyProvenance author repositoryTester.subject repository namespace [ SetPropertyValue ]
          liftAff $ assert "Repository setup must use the server Admin, not the test's Tester" $ not $ isJust testerProof
        database <- newContext $ couchdb <> "$BespokeDatabase"
        databaseRegistration <- newRole server.context $ couchdb <> "$CouchdbServer$BespokeDatabases"
        linkRole databaseRegistration database.external
        databaseTester <- newTester tools "CreateBigBangsDatabase" actor
        serverReference <- newRole databaseTester.context $ tools <> "$CreateBigBangsDatabase$Server"
        linkRole serverReference server.external
        adminSubject <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$CouchdbServer$Admin")
        databaseAdmin <- calculatedSubject $ couchdb <> "$BespokeDatabase$CBAdmin"
        databaseOwner <- newRole database.context $ couchdb <> "$BespokeDatabase$Owner"
        linkRole databaseOwner admin
        ownerSubject <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$BespokeDatabase$Owner")
        witness adminSubject databaseRegistration (couchdb <> "$CouchdbServer$BespokeDatabases$EnteredDatabaseName") server.context
        witness databaseAdmin database.external (couchdb <> "$BespokeDatabase$External$Endorsed") database.context
        witness ownerSubject database.external (couchdb <> "$BespokeDatabase$External$Public") database.context
        for_ [ Verbs.Create, Verbs.Fill ] \verb -> do
          ownerType <- toStable $ EnumeratedRoleType $ couchdb <> "$BespokeDatabase$Owner"
          permission <- roleHasPerspectiveOnRoleWithVerb databaseAdmin ownerType [ verb ] Nothing Nothing
          liftAff $ assert ("CBAdmin must authorize Owner " <> show verb) $ permission == Right true
        for_
          [ { storage: databaseRegistration, property: couchdb <> "$CouchdbServer$BespokeDatabases$EnteredDatabaseName" }
          , { storage: database.external, property: couchdb <> "$BespokeDatabase$External$Endorsed" }
          , { storage: database.external, property: couchdb <> "$BespokeDatabase$External$Public" }
          ]
          \target -> do
            property <- toStable $ EnumeratedPropertyType target.property
            proof <- findPropertyProvenance author databaseTester.subject target.storage property [ SetPropertyValue ]
            liftAff $ assert "Database property writes must not be authorised as Tester" $ not $ isJust proof
        unrelatedServer <- newContext $ couchdb <> "$CouchdbServer"
        unrelatedDatabase <- newRole unrelatedServer.context $ couchdb <> "$CouchdbServer$BespokeDatabases"
        enteredName <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbServer$BespokeDatabases$EnteredDatabaseName"
        unrelatedProof <- findPropertyProvenance author adminSubject unrelatedDatabase enteredName [ SetPropertyValue ]
        liftAff $ assert "A server Admin must not authorize another server's registration" $ not $ isJust unrelatedProof

        modelWritingAuthorities server.context admin actor

        upgrader <- calculatedSubject $ system <> "$Upgrader"
        for_ [ system <> "$PerspectivesSystem", broker <> "$BrokerService", broker <> "$BrokerContract", broker <> "$BrokerService", broker <> "$BrokerContract" ] \contextType -> do
          upgrading <- newContext contextType
          bookkeeping <- newRole upgrading.context $ contextType <> "$SystemDataUpgrade"
          witness upgrader bookkeeping (system <> "$SystemDataUpgrade$LastHandledUpgrade") upgrading.context

        brokers <- newContext $ broker <> "$BrokerServices"
        stateCondition (broker <> "$BrokerServices$NoManager") (unwrap brokers.context) true
        managerIdentity <- newRole brokers.context $ broker <> "$BrokerServices$ManagerIdentity"
        linkRole managerIdentity actor
        stateCondition (broker <> "$BrokerServices$NoManager") (unwrap brokers.context) false
        brokersManager <- calculatedSubject $ broker <> "$BrokerServices$Manager"
        otherBrokers <- newContext $ broker <> "$BrokerServices"
        indexContext (broker <> "$MyBrokers") otherBrokers.context
        managed <- newRole brokers.context $ broker <> "$BrokerServices$ManagedBrokers"
        for_ [ "StorageLocation", "GivenIdentifier" ] \property ->
          witness brokersManager managed (broker <> "$BrokerServices$ManagedBrokers$" <> property) brokers.context
        contract <- newContext $ broker <> "$BrokerContract"
        accountHolder <- newRole contract.context $ broker <> "$BrokerContract$AccountHolder"
        linkRole accountHolder actor
        queue <- newRole contract.context $ broker <> "$BrokerContract$Queues"
        linkRole queue installation.external
        accountSubject <- ENR <$> toStable (EnumeratedRoleType $ broker <> "$BrokerContract$AccountHolder")
        witness accountSubject installation.external (system <> "$PerspectivesSystem$External$ConnectedToAMQPBroker") contract.context

        let groups = "model://perspectives.domains#ModelTestGroups"
        compileModel groups groups "2.0" "src/model/systemmodels/ModelTestGroups@2.0.arc"
        groupApp <- newContext $ groups <> "$ModelTestGroupApp"
        otherGroupApp <- newContext $ groups <> "$ModelTestGroupApp"
        indexContext (groups <> "$MyTestGroupApp") groupApp.context
        group <- newContext $ groups <> "$ModelTestGroup"
        participant <- newRole group.context $ groups <> "$ModelTestGroup$Participants"
        linkRole participant actor
        PerspectRol participantRole <- getPerspectRol participant
        void $ cacheEntity participant $ PerspectRol participantRole
          { isMe = true
          , allTypes = [ participantRole.pspType ]
          , states = [ StateIdentifier $ unwrap participantRole.pspType ]
          }
        stateCondition (groups <> "$ModelTestGroup$Participants$RegisterIncoming") (unwrap participant) true
        registerState <- toStable $ StateIdentifier $ groups <> "$ModelTestGroup$Participants$RegisterIncoming"
        runSterileTransaction $ evaluateStates [ RoleStateEvaluation registerState participant ]
        incomingType <- ENR <$> toStable (EnumeratedRoleType $ groups <> "$ModelTestGroupApp$IncomingModelTestGroups")
        incoming <- groupApp.context ##= getRoleInstances incomingType
        case incoming of
          [ reference ] -> do
            filler <- binding_ reference
            liftAff $ equal (Just group.external) filler
          _ -> throwError $ error $ "Expected one app-owned incoming registration, got " <> show incoming
        stateCondition (groups <> "$ModelTestGroup$Participants$RegisterIncoming") (unwrap participant) false
        managerType <- toStable $ CalculatedRoleType $ groups <> "$ModelTestGroupApp$Manager"
        participantSubject <- ENR <$> toStable (EnumeratedRoleType $ groups <> "$ModelTestGroup$Participants")
        let
          groupManager = CR managerType
          registerGroup source = runMonadPerspectivesTransaction' doNotShareWithPeers participantSubject $
            runContextActionWithArguments (unwrap managerType) (groups <> "$RegisterIncomingModelTestGroup") (unwrap groupApp.context)
              [ [ unwrap source ] ]
        indexContext (groups <> "$MyTestGroupApp") otherGroupApp.context
        registerGroup group.context
        registeredAgain <- groupApp.context ##= getRoleInstances incomingType
        unrelatedRegistrations <- otherGroupApp.context ##= getRoleInstances incomingType
        liftAff do
          equal incoming registeredAgain
          equal [] unrelatedRegistrations
        developer <- newRole group.context $ groups <> "$ModelTestGroup$Developer"
        linkRole developer actor
        developerSubject <- ENR <$> toStable (EnumeratedRoleType $ groups <> "$ModelTestGroup$Developer")
        groupName <- toStable $ EnumeratedPropertyType $ system <> "$RoleWithName$Name"
        for_ [ developerSubject, participantSubject ] \subject -> do
          proof <- findPropertyProvenance author subject group.external groupName [ SetPropertyValue ]
          case proof of
            Just provenance -> do
              liftAff do
                equal group.context provenance.evaluationContext
                equal group.external provenance.objectInstance
              modify \state -> state { perspectivesUser = PerspectivesUser "def:#receiving-peer" }
              checked <- checkPropertyProvenance author subject group.external groupName SetPropertyValue provenance
              modify \state -> state { perspectivesUser = author }
              liftAff $ equal (Right unit) checked
            Nothing -> throwError $ error $ "Expected group-owned name provenance for " <> show subject
        appNameProof <- findPropertyProvenance author groupManager group.external groupName [ SetPropertyValue ]
        liftAff $ assert "App lists must not retain shared group-name mutation authority" $ not $ isJust appNameProof
        ownedGroup <- newContext $ groups <> "$ModelTestGroup"
        ownedParticipant <- newRole ownedGroup.context $ groups <> "$ModelTestGroup$Participants"
        linkRole ownedParticipant actor
        ownedReference <- newRole groupApp.context $ groups <> "$ModelTestGroupApp$ModelTestGroups"
        linkRole ownedReference ownedGroup.external
        registerGroup ownedGroup.context
        afterOwned <- groupApp.context ##= getRoleInstances incomingType
        liftAff $ equal incoming afterOwned
        indexContext (groups <> "$MyTestGroupApp") groupApp.context
        stateCondition (groups <> "$ModelTestGroup$Participants$RegisterIncoming") (unwrap ownedParticipant) false
        service <- newContext $ broker <> "$BrokerService"
        linkRole managed service.external
        administrator <- newRole service.context $ broker <> "$BrokerService$Administrator"
        linkRole administrator actor
        brokerTester <- newTester reboot "ManageBrokerService" actor
        brokersReference <- newRole brokerTester.context $ reboot <> "$ManageBrokerService$Brokers"
        linkRole brokersReference brokers.external
        referenceReader brokerTester.context (reboot <> "$ManageBrokerService$ReferenceReaders") administrator
        witness brokerTester.subject managed (broker <> "$BrokerServices$ManagedBrokers$StorageLocation") brokerTester.context
        for_ [ "Url", "Exchange", "ManagementEndpoint", "SelfRegisterEndpoint", "Name" ] \property ->
          witness brokerTester.subject service.external (broker <> "$BrokerService$External$" <> property) brokerTester.context

        hypertexts <- newContext $ hypertext <> "$HyperTexts"
        otherHypertexts <- newContext $ hypertext <> "$HyperTexts"
        indexContext (hypertext <> "$HyperTextApp") otherHypertexts.context
        collection <- newContext $ hypertext <> "$PublicPageCollection"
        collectionAuthor <- newRole collection.context $ hypertext <> "$PublicPageCollection$Author"
        linkRole collectionAuthor actor
        collectionRegistration <- newRole hypertexts.context $ hypertext <> "$HyperTexts$PublicPageCollections"
        linkRole collectionRegistration collection.external
        pageTester <- newTester reboot "Add_public_pages" actor
        hypertextReference <- newRole pageTester.context $ reboot <> "$Add_public_pages$HypertextApp"
        linkRole hypertextReference hypertexts.external
        referenceReader pageTester.context (reboot <> "$Add_public_pages$ReferenceReaders") collectionAuthor
        witness pageTester.subject collection.external (hypertext <> "$PublicPageCollection$External$Name") pageTester.context
        for_ [ 1, 2 ] \_ -> do
          page <- newContext $ hypertext <> "$PublicPage"
          pageRegistration <- newRole collection.context $ hypertext <> "$PublicPageCollection$PublicPages"
          linkRole pageRegistration page.external
          pageAuthor <- newRole page.context $ hypertext <> "$Page$Author"
          linkRole pageAuthor actor
          witness pageTester.subject page.external (hypertext <> "$Page$External$Title") pageTester.context
          author <- ENR <$> toStable (EnumeratedRoleType $ hypertext <> "$Page$Author")
          for_ [ 1, 2 ] \_ -> do
            text <- newRole page.context $ hypertext <> "$Page$TextBlocks"
            for_ [ "MD", "Condition" ] \property ->
              witness pageTester.subject text (hypertext <> "$Page$TextBlocks$" <> property) pageTester.context
            witness author text (hypertext <> "$Page$TextBlocks$CompiledCondition") page.context

        overview <- newContext $ registry <> "$RepositoryOverview"
        otherOverview <- newContext $ registry <> "$RepositoryOverview"
        indexContext (registry <> "$MyRepositoryOverview") otherOverview.context
        publicRegistry <- newContext $ registry <> "$PublicRepositoryOverview"
        registryManager <- newRole publicRegistry.context $ registry <> "$PublicRepositoryOverview$Manager"
        linkRole registryManager actor
        registryRegistration <- newRole overview.context $ registry <> "$RepositoryOverview$TheRegistry"
        linkRole registryRegistration publicRegistry.external
        registryTester <- newTester reboot "CreateRepositoryRegistryPublicPage" actor
        overviewReference <- newRole registryTester.context $ reboot <> "$CreateRepositoryRegistryPublicPage$Overview"
        linkRole overviewReference overview.external
        referenceReader registryTester.context (reboot <> "$CreateRepositoryRegistryPublicPage$ReferenceReaders") registryManager
        witness registryTester.subject publicRegistry.external (system <> "$RoleWithName$Name") registryTester.context
        completionAction <- getContextActionFromUnqualifiedName "RunTest" registryTester.subject
        case completionAction of
          Just (Action { qfd: ActionEffect action }) -> do
            rebootApp <- newContext $ reboot <> "$TestApp"
            indexContext (reboot <> "$RebootUniverseApp") rebootApp.context
            appManager <- newRole rebootApp.context $ reboot <> "$TestApp$ManagerIdentity"
            linkRole appManager actor
            managerSubject <- calculatedSubject $ reboot <> "$TestApp$Manager"
            witness managerSubject rebootApp.external (reboot <> "$TestApp$External$BrokerServiceUrl") rebootApp.context
            PerspectContext registryTest <- getPerspectContext registryTester.context
            registryTestRegistration <- newRole rebootApp.context $ reboot <> "$TestApp$Tests"
            linkRole registryTestRegistration registryTest.buitenRol
            bigBang <- newTester reboot "ExecuteBigBang" actor
            PerspectContext bigBangContext <- getPerspectContext bigBang.context
            testRegistration <- newRole rebootApp.context $ reboot <> "$TestApp$Tests"
            linkRole testRegistration bigBangContext.buitenRol
            -- Reboot republishes/reinstalls its own model; the indexed app may be replaced.
            replacementApp <- newContext $ reboot <> "$TestApp"
            indexContext (reboot <> "$RebootUniverseApp") replacementApp.context
            witness registryTester.subject rebootApp.external (reboot <> "$TestApp$External$BigBangFinished") registryTester.context
            case last action.stages of
              Just stage -> do
                complete <- compileAssignment stage
                runMonadPerspectivesTransaction' doNotShareWithPeers registryTester.subject $
                  complete registryTester.context
                finished <- toStable $ EnumeratedPropertyType $ reboot <> "$TestApp$External$BigBangFinished"
                succeeded <- toStable $ EnumeratedPropertyType $ tools <> "$Test$External$TestSucceeded"
                completion <- rebootApp.external ##= getProperty finished
                replacementCompletion <- replacementApp.external ##= getProperty finished
                PerspectContext testContext <- getPerspectContext registryTester.context
                success <- testContext.buitenRol ##= getProperty succeeded
                stateId <- toStable $ StateIdentifier $ reboot <> "$ExecuteBigBang$External$Success"
                State state <- getState stateId
                case state.query of
                  Q condition -> do
                    query <- compileFunction condition
                    values <- unwrap bigBangContext.buitenRol ##= query
                    liftAff $ equal [ "true" ] values
                  _ -> throwError $ error "Missing compiled Big Bang state"
                liftAff do
                  equal [ Value "true" ] success
                  equal [ Value "true" ] completion
                  equal [] replacementCompletion
                liftAff $ pollUntil 100 (Milliseconds 20.0) "Big Bang TestSucceeded" $
                  runInPDR pdr do
                    values <- bigBangContext.buitenRol ##= getProperty succeeded
                    pure $ if values == [ Value "true" ] then Just unit else Nothing
                liftAff $ settleAndSave pdr
                db <- entitiesDatabaseName
                { documentName: testDocument } <- resourceIdentifier2WriteDocLocator (unwrap bigBangContext.buitenRol)
                PerspectRol storedBigBang <- getDocument db testDocument
                liftAff $ equal (Just [ Value "true" ]) (Object.lookup (unwrap succeeded) storedBigBang.properties)
              Nothing -> throwError $ error "Missing registry completion stage"
          Nothing -> throwError $ error "Missing registry completion action"
        log "Confirmed index-independent property witnesses, owning-app completion and persisted Big Bang TestSucceeded."

wwwUserConstruction :: TestSuite
wwwUserConstruction = test "constructs stored WWWUser with verifiable authority while preferring User" do
  exists <- snapshotExists snapshotDirectory
  unless exists $ throwError $ error $ "Required model snapshot is missing: " <> snapshotDirectory
  withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
    runInPDR pdr do
      compileModel system "model://perspectives.domains#tiodn6tcyc" "7.0" "src/model/systemmodels/perspectivesSysteem@7.0.arc"
      installation <- ContextInstance <$> getMySystem
      author <- getPerspectivesUser
      person <- computeMe_
      userType <- toStable $ EnumeratedRoleType $ system <> "$PerspectivesSystem$User"
      wwwType <- toStable $ EnumeratedRoleType $ system <> "$PerspectivesSystem$WWWUser"
      runMonadPerspectivesTransaction' doNotShareWithPeers (ENR userType) createSystemUser
      users <- installation ##= getRoleInstances (ENR userType)
      webUsers <- installation ##= getRoleInstances (ENR wwwType)
      case users, webUsers of
        [ user ], [ webUser ] -> do
          userFiller <- binding_ user
          webFiller <- binding_ webUser
          preferred <- installation ##> getPreferredUserRoleType
          current <- installation ##> getMyType
          primary <- installation ##> getMe
          liftAff do
            equal (Just person) userFiller
            equal (Just person) webFiller
            equal (Just $ ENR userType) preferred
            equal (Just $ ENR userType) current
            equal (Just user) primary
          for_ [ Verbs.Create, Verbs.Fill ] \verb -> do
            permission <- roleHasPerspectiveOnRoleWithVerb (ENR userType) wwwType [ verb ] Nothing Nothing
            liftAff $ assert ("User must authorize WWWUser's bootstrap " <> show verb) $ permission == Right true
          for_ [ DEP.identifiableFirstName, DEP.identifiableLastName ] \propertyName -> do
            let property = EnumeratedPropertyType propertyName
            proof <- findPropertyProvenance author (ENR wwwType) (perspectivesUser2RoleInstance author) property [ SetPropertyValue ]
            case proof of
              Nothing -> throwError $ error $ "No stored WWWUser provenance for " <> propertyName
              Just provenance -> do
                liftAff do
                  equal webUser provenance.subjectInstance
                  equal installation provenance.evaluationContext
                  equal user provenance.objectInstance
                modify \state -> state { perspectivesUser = PerspectivesUser "def:#receiving-peer" }
                checked <- checkPropertyProvenance author (ENR wwwType) (perspectivesUser2RoleInstance author) property SetPropertyValue provenance
                modify \state -> state { perspectivesUser = author }
                liftAff $ assert ("A different receiver must verify WWWUser's " <> propertyName <> ": " <> show checked) $ checked == Right unit
        _, _ -> throwError $ error $ "Expected one User and WWWUser, got " <> show users <> " and " <> show webUsers

-- Store types and sidecars without installation, which would run model entry actions.
compileModel :: String -> String -> String -> String -> MonadPerspectives Unit
compileModel readable stable version sourcePath = do
  source <- liftAff $ readTextFile UTF8 sourcePath
  mapping <-
    if stable == readable then pure Nothing
    else do
      local <- loadStableMapping (ModelUri stable) fromLocalModels
      existing <- case local of
        Just known -> pure $ Just known
        Nothing -> loadStableMapping (ModelUri $ stable <> "@" <> version) fromRepository
      unless (isJust existing) $ throwError $ error $ "Required stable mapping is missing for " <> readable
      pure existing
  modelCuid <-
    if stable == readable then liftEffect $ cuid2 readable
    else pure $ unsafePartial modelUri2LocalName stable
  result <- runMonadPerspectivesTransaction' doNotShareWithPeers (ENR $ EnumeratedRoleType DEP.sysUser) $
    loadAndCompileArcFileWithSidecar_ (ModelUri stable) source false mapping
      modelCuid
      (readable <> "@" <> version)
      (Just version)
  case result of
    Left errors -> throwError $ error $ "Provenance fixture compilation failed for " <> readable <> ": " <> show errors
    Right (Tuple (DomeinFile record) (Tuple queries compiledMapping)) -> do
      { documentName } <- resourceIdentifier2WriteDocLocator (unwrap record.id)
      let model = DomeinFile record { _id = documentName }
      db <- modelDatabaseName
      revision <- addDocument db model documentName
      mappingFile <- liftEffect $ toFile "stableIdMapping.json" "application/json" (unsafeToForeign $ writeJSON compiledMapping)
      void $ addAttachment db documentName revision "stableIdMapping.json" mappingFile (MediaType "application/json")
      void $ storeDomeinFileInCache record.id model
      setModelUri record.namespace record.id
      removeInvertedQueriesContributedByModel record.id
      saveInvertedQueries queries
      clearQueryCache
      log $ "Compiled " <> readable

type FixtureContext = { context :: ContextInstance, external :: RoleInstance }

newContext :: String -> MonadPerspectives FixtureContext
newContext readable = do
  contextType <- toStable $ ContextType readable
  externalType <- toStable $ EnumeratedRoleType $ readable <> "$External"
  allTypes <- externalType ###= roleAspectsClosure
  id <- liftEffect $ cuid2 "provenance-context"
  let
    context = ContextInstance $ "def:#" <> id
    external = RoleInstance $ "def:#" <> id <> "$External"
  void $ cacheEntity context $ PerspectContext defaultContextRecord
    { _id = id, id = context, pspType = contextType, buitenRol = external }
  void $ cacheEntity external $ PerspectRol defaultRolRecord
    { _id = id <> "$External"
    , id = external
    , pspType = externalType
    , context = context
    , allTypes = allTypes
    , states = StateIdentifier <<< unwrap <$> allTypes
    }
  pure { context, external }

newRole :: ContextInstance -> String -> MonadPerspectives RoleInstance
newRole context readable = do
  roleType <- toStable $ EnumeratedRoleType readable
  id <- liftEffect $ cuid2 "provenance-role"
  let role = RoleInstance $ "def:#" <> id
  void $ cacheEntity role $ PerspectRol defaultRolRecord { _id = id, id = role, pspType = roleType, context = context }
  PerspectContext parent <- getPerspectContext context
  let roles = fromMaybe [] $ Object.lookup (unwrap roleType) parent.rolInContext
  void $ cacheEntity context $ PerspectContext parent
    { rolInContext = Object.insert (unwrap roleType) (roles <> [ role ]) parent.rolInContext }
  pure role

linkRole :: RoleInstance -> RoleInstance -> MonadPerspectives Unit
linkRole role filler = do
  PerspectRol bound <- getPerspectRol role
  PerspectContext parent <- getPerspectContext bound.context
  PerspectRol filling <- getPerspectRol filler
  let
    filledInContext = fromMaybe Object.empty $ Object.lookup (unwrap parent.pspType) filling.filledRoles
    filledOfType = fromMaybe [] $ Object.lookup (unwrap bound.pspType) filledInContext
  void $ cacheEntity role $ PerspectRol bound { binding = Just filler }
  void $ cacheEntity filler $ PerspectRol filling
    { filledRoles = Object.insert (unwrap parent.pspType)
        (Object.insert (unwrap bound.pspType) (nub $ filledOfType <> [ role ]) filledInContext)
        filling.filledRoles
    }

indexContext :: String -> ContextInstance -> MonadPerspectives Unit
indexContext readable context = do
  indexed <- toStable $ IndexedContext readable
  modify \state -> state { indexedContexts = Object.insert (unwrap indexed) context state.indexedContexts }

newTester :: String -> String -> RoleInstance -> MonadPerspectives { subject :: RoleType, context :: ContextInstance }
newTester model testCase actor = do
  context <- newContext $ model <> "$" <> testCase
  let readable = model <> "$" <> testCase <> "$Tester"
  role <- newRole context.context readable
  linkRole role actor
  PerspectRol tester <- getPerspectRol role
  void $ cacheEntity role $ PerspectRol tester { isMe = true }
  PerspectContext parent <- getPerspectContext context.context
  void $ cacheEntity context.context $ PerspectContext parent { me = Just role }
  subject <- ENR <$> toStable (EnumeratedRoleType readable)
  pure { subject, context: context.context }

calculatedSubject :: String -> MonadPerspectives RoleType
calculatedSubject readable = CR <$> toStable (CalculatedRoleType readable)

stateCondition :: String -> String -> Boolean -> MonadPerspectives Unit
stateCondition readable input expected = do
  clearQueryCache
  stateId <- toStable $ StateIdentifier readable
  State state <- getState stateId
  case state.query of
    Q condition -> do
      query <- compileFunction condition
      values <- input ##= query
      liftAff $ equal [ if expected then "true" else "false" ] values
    _ -> throwError $ error $ "Missing compiled state condition for " <> readable

referenceReader :: ContextInstance -> String -> RoleInstance -> MonadPerspectives Unit
referenceReader context readable expected = do
  subject <- calculatedSubject readable
  readers <- context ##= getRoleInstances subject
  liftAff $ assert ("Reference recipients must include " <> show expected <> " through " <> readable) $ elem expected readers
  perspectives <- perspectivesOfRoleType subject
  for_ perspectives \(Perspective p) -> for_ p.roleTypes \object -> case object of
    ENR role -> for_ [ Verbs.Create, Verbs.Fill, Verbs.Remove, Verbs.Delete ] \verb -> do
      permission <- roleHasPerspectiveOnRoleWithVerb subject role [ verb ] Nothing Nothing
      liftAff $ assert ("Reference recipients must not gain " <> show verb <> " on " <> show role) case permission of
        Left (UnauthorizedForRole _ _ _ _ _ _) -> true
        _ -> false
    _ -> throwError $ error $ "Expected stored reference object for " <> readable

witness :: RoleType -> RoleInstance -> String -> ContextInstance -> MonadPerspectives Unit
witness subject storage readableProperty expectedContext = do
  author <- getPerspectivesUser
  property <- toStable $ EnumeratedPropertyType readableProperty
  proof <- findPropertyProvenance author subject storage property [ SetPropertyValue ]
  case proof of
    Nothing -> do
      perspectives <- perspectivesOfRoleType subject
      diagnostics <- traverse
        ( \perspective@(Perspective p) -> do
            properties <- propertiesInPerspective perspective
            writable <- filterA (\prop -> toReadable prop >>= \readable -> supportsPropertyForVerb perspective readable SetPropertyValue) properties
            getter <- compileFunction p.object
            objects <- unwrap expectedContext ##= getter
            names <- traverse toReadable writable
            pure { properties: names, objects }
        )
        perspectives
      throwError $ error $ "No outgoing witness for " <> readableProperty <> " by " <> show subject <> ": " <> show diagnostics
    Just provenance -> do
      checked <- checkPropertyProvenance author subject storage property SetPropertyValue provenance
      refuted <- refutedPropertyProvenance subject provenance
      liftAff do
        equal expectedContext provenance.evaluationContext
        assert ("The receiver must confirm " <> readableProperty <> ": " <> show checked) $ checked == Right unit
        assert ("The receiver must not refute " <> readableProperty) $ not refuted

snapshotDirectory :: String
snapshotDirectory = "test/pdr-snapshot/universe/alice"

system :: String
system = "model://perspectives.domains#System"

couchdb :: String
couchdb = "model://perspectives.domains#CouchdbManagement"

broker :: String
broker = "model://perspectives.domains#BrokerServices"

tools :: String
tools = "model://joopringelberg.nl#RepositoryTools"

reboot :: String
reboot = "model://joopringelberg.nl#RebootUniverse"

hypertext :: String
hypertext = "model://perspectives.domains#HyperContext"

registry :: String
registry = "model://perspectives.domains#RepositoryRegistry"
