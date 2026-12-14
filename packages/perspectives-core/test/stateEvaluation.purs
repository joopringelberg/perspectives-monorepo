-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.StateEvaluation where

import Prelude

import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.AvarMonadAsk as AA
import Control.Monad.Error.Class (catchError, throwError, try)
import Control.Monad.Reader (mapReaderT)
import Control.Monad.Trans.Class (lift)
import Data.Array (any, elem, null)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.List (List(..))
import Data.List.NonEmpty as NonEmptyList
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, message)
import Effect.Ref as Ref
import Foreign.Object as Object
import Perspective.InvertedQuery.Indices (runtimeIndexForPropertyQueries)
import Perspectives.Assignment.SerialiseAsDeltas (serialiseDependencies, serialiseRoleInstancesAndPropertiesForInitialVisibility)
import Perspectives.Assignment.StateCache (cacheCompiledContextState)
import Perspectives.Assignment.Update (setProperty)
import Perspectives.CollectAffectedContexts (aisInPropertyDelta, compileBoth, createDeltasFromAssumption)
import Perspectives.ContextStateCompiler as ContextState
import Perspectives.CoreTypes (MonadPerspectives, (###=), (##=), (##>>))
import Perspectives.CoreTypes (InformedAssumption(..)) as Informed
import Perspectives.DataUpgrade.RecompileLocalModels (recompileLocalModel)
import Perspectives.DomeinCache (lookupStableModelUri_)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.ObjectGetters (getFilledRoles)
import Perspectives.InvertedQuery.Storable (getInvertedQueriesOfModel, getPropertyQueries, removeInvertedQueriesContributedByModel)
import Perspectives.ModelDependencies (socialEnvironment, socialEnvironmentPersons, sysUser)
import Perspectives.Persistence.Authentication (getCredentials)
import Perspectives.Persistence.DeltaStore (getDeltasForResource)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.Types (Credential(..), withoutResourceRepair)
import Perspectives.Parsing.Arc (domain) as ARC
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo')
import Perspectives.PerspectivesState (clearQueryCache, defaultRuntimeOptions)
import Perspectives.Persistent (getPerspectContext, getPerspectRol, modelDatabaseName)
import Perspectives.Query.UnsafeCompiler (getRoleInstances)
import Perspectives.Query.Interpreter.Dependencies (Dependency(..))
import Perspectives.Query.QueryTypes (Domain(..), QueryFunctionDescription(..), RoleInContext(..), domain, makeComposition, range)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getEnumeratedProperty, getState)
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, RoleInstance(..), Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.State (State(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..), StateIdentifier(..))
import Perspectives.ResourceIdentifiers (resourceIdentifier2WriteDocLocator)
import Perspectives.RoleStateCompiler as RoleState
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, evaluateStates, runMonadPerspectivesTransaction', runSterileTransaction)
import Perspectives.ScheduledAssignment (StateEvaluation(..))
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sync.Transaction (Transaction(..))
import Perspectives.Types.ObjectGetters (roleAspectsClosure)
import Test.BindingReplacement as Binding
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.PeerDelivery as PeerDelivery
import Test.RebootPropertyProvenance (compileModel, linkRole, newContext, newRole, snapshotDirectory, stateCondition)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)
import Test.VerificationBundles (withSigningFixture)

main :: Effect Unit
main = runTest stateEvaluationSuite

stateEvaluationSuite :: TestSuite
stateEvaluationSuite = suite "State reevaluation within a transaction" do
  test "allows a private filter for a provably local calculated user" do
    let
      source = "domain model://test.local#LocalPrivateFilter\n"
        <> "  thing Item (relational)\n"
        <> "    property Secret (Boolean, selfonly)\n"
        <> "    property Visible (String)\n"
        <> "  user Observer = me\n"
        <> "    perspective on filter Item with Secret\n"
        <> "      props (Visible) verbs (Consult)\n"
    parsed <- runIndentParser source ARC.domain
    case parsed of
      Left err -> assert (show err) false
      Right root -> do
        Tuple phaseTwo state <- runPhaseTwo' (traverseDomain root)
        case phaseTwo of
          Left errors -> assert (show errors) false
          Right (DomeinFile df) ->
            withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
              runInPDR pdr do
                result <- phaseThree df state.postponedStateQualifiedParts Nil
                liftAff case result of
                  Left errors -> assert (show errors) false
                  Right _ -> pure unit

  test "reevaluates filtered calculated dates after property and criterion changes" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
      runInPDR pdr do
        let model = "model://test.local#FilteredState"
        compileModel model model "1.0" "test/filteredStateTransitions.arc"
        meeting <- newContext $ model <> "$Meeting"
        dossier <- newContext $ model <> "$Dossier"
        viewer <- newRole meeting.context $ model <> "$Meeting$Viewer"
        attendee <- newRole meeting.context $ model <> "$Meeting$Attendees"
        for_ [ viewer, attendee ] \role -> do
          PerspectRol record <- getPerspectRol role
          allTypes <- record.pspType ###= roleAspectsClosure
          void $ cacheEntity role $ PerspectRol record { allTypes = allTypes, isMe = role == viewer }
        PerspectContext meetingRecord <- getPerspectContext meeting.context
        void $ cacheEntity meeting.context $ PerspectContext meetingRecord { me = Just viewer }
        linkRole attendee dossier.external
        today <- toStable $ EnumeratedPropertyType $ model <> "$Meeting$External$Today"
        eligible <- toStable $ EnumeratedPropertyType $ model <> "$Dossier$External$Eligible"
        endDate <- toStable $ EnumeratedPropertyType $ model <> "$Dossier$External$EndDate"
        dossierType <- toStable $ EnumeratedRoleType $ model <> "$Dossier$External"
        root <- toStable $ StateIdentifier $ model <> "$Meeting$Viewer"
        expires <- toStable $ StateIdentifier $ model <> "$Meeting$Viewer$Expires"
        stableModel <- lookupStableModelUri_ (ModelUri model) >>= case _ of
          Just uri -> pure uri
          Nothing -> throwError $ error "The compiled fixture must have a stable model URI"
        let keys = runtimeIndexForPropertyQueries dossierType dossierType endDate endDate
        removeInvertedQueriesContributedByModel stableModel
        clearQueryCache
        missing <- getPropertyQueries compileBoth keys
        liftAff $ assert "The old date index must be absent before recompilation" $ null missing
        recompiled <- recompileLocalModel (ModelUri model)
        liftAff $ assert "Local model recompilation must succeed" recompiled
        restored <- getPropertyQueries compileBoth keys
        liftAff $ assert "Recompilation must invalidate the cached empty index" $ not $ null restored
        db <- modelDatabaseName
        { documentName } <- resourceIdentifier2WriteDocLocator (unwrap stableModel)
        attached <- getInvertedQueriesOfModel db documentName
        liftAff $ assert "Recompilation must regenerate the stored-query attachment" $ not $ null attached
        let
          write roleInstance property value =
            runMonadPerspectivesTransaction' doNotShareWithPeers (ENR $ EnumeratedRoleType sysUser) $
              setProperty [ roleInstance ] property Nothing [ Value value ]
          check expected = do
            active <- RoleState.isActive expires viewer
            liftAff $ equal expected active
        runSterileTransaction $ RoleState.enteringRoleState viewer root
        write meeting.external today "1797206400000"
        write dossier.external eligible "true"
        write dossier.external endDate "1798588800000"
        check false
        write dossier.external endDate "1797638400000"
        check true
        write dossier.external endDate "1798502400000"
        check false
        write dossier.external endDate "1797638400000"
        check true
        write dossier.external eligible "false"
        check false
        write dossier.external eligible "true"
        check true
        write meeting.external today "1796083200000"
        check false
        write meeting.external today "1797206400000"
        check true

  for_
    [ { name: "independent", observer: "PlainObserver", selection: "PlainDossiers" }
    , { name: "origin-dependent", observer: "OriginObserver", selection: "OriginDossiers" }
    ]
    \{ name, observer, selection } -> do
      test ("evaluates the " <> name <> " perspective selection") $
        withFilteredPerspective observer \fixture -> do
          selected <- selectedRoles fixture.meeting selection
          liftAff $ equal [ fixture.dossier ] selected
          setFixtureProperty fixture.dossier fixture.eligible "false"
          excluded <- selectedRoles fixture.meeting selection
          liftAff $ equal [] excluded

      test ("selects recipients for a visible " <> name <> " perspective result") $
        withFilteredPerspective observer \fixture -> do
          selected <- selectedRoles fixture.meeting selection
          liftAff $ equal [ fixture.dossier ] selected
          visibleRecipients <- propertyRecipients fixture.dossier fixture.endDate fixture.dossierType
          liftAff $ assert "The active observer must receive a selected property" $ elem fixture.observer visibleRecipients

      test ("excludes recipients for a hidden " <> name <> " perspective result") $
        withFilteredPerspective observer \fixture -> do
          setFixtureProperty fixture.dossier fixture.eligible "false"
          excluded <- selectedRoles fixture.meeting selection
          liftAff $ equal [] excluded
          hiddenRecipients <- propertyRecipients fixture.dossier fixture.endDate fixture.dossierType
          liftAff $ assert "The observer must not receive an excluded property" $ not $ elem fixture.observer hiddenRecipients

  test "does not send a selfonly property to another user" $
    withFilteredPerspective "PrivateObserver" \fixture -> do
      selected <- selectedRoles fixture.meeting "SelectedParticipants"
      liftAff $ equal [ fixture.participant ] selected
      sharedRecipients <- propertyRecipients fixture.participant fixture.shared fixture.participantType
      liftAff $ assert "The observer must receive the selected shared property" $ elem fixture.observer sharedRecipients
      secretRecipients <- propertyRecipients fixture.participant fixture.secret fixture.participantType
      liftAff $ assert "The observer must not receive the selfonly property" $ not $ elem fixture.observer secretRecipients
      liftAff $ assert "The participant's active self-perspective must receive its own property" $ elem fixture.participant secretRecipients

  test "preserves calculated-user recipients while withholding the selfonly property" $
    withFilteredPerspective "CalculatedPrivateObserver" \fixture -> do
      root <- toStable $ StateIdentifier $ filteredStateModel <> "$Meeting"
      PerspectContext meeting <- getPerspectContext fixture.meeting
      void $ cacheEntity fixture.meeting $ PerspectContext meeting { states = meeting.states <> [ root ] }
      calculated <- selectedRoles fixture.meeting "CalculatedObserver"
      liftAff $ equal [ fixture.observer ] calculated
      shared <- propertyRecipients fixture.participant fixture.shared fixture.participantType
      secret <- propertyRecipients fixture.participant fixture.secret fixture.participantType
      liftAff do
        assert "The calculated user must receive the shared property" $ elem fixture.observer shared
        assert "The calculated user must not receive the private property" $ not $ elem fixture.observer secret

  test "retains state triggers for authoronly properties without sending the value" $
    withFilteredPerspective "PrivateObserver" \fixture -> do
      EnumeratedProperty property <- getEnumeratedProperty fixture.secret
      cacheInDomeinFile fixture.secret $ EnumeratedProperty property { selfonly = false, authoronly = true }
      runSterileTransaction do
        AA.modify \(Transaction transaction) -> Transaction transaction { isExecutingIncomingDeltas = true }
        recipients <- aisInPropertyDelta fixture.participant fixture.participant fixture.secret fixture.secret fixture.participantType
        Transaction transaction <- AA.get
        liftAff do
          equal [] recipients
          assert "The private change must still trigger state reevaluation" $ not $ null transaction.invertedQueryResults

  test "does not send a selfonly property when its owner's perspective is inactive" $
    withFilteredPerspective "PrivateObserver" \fixture -> do
      PerspectRol participant <- getPerspectRol fixture.participant
      void $ cacheEntity fixture.participant $ PerspectRol participant { states = [] }
      recipients <- propertyRecipients fixture.participant fixture.secret fixture.participantType
      liftAff $ assert "An inactive self-perspective must not authorize its owner" $ not $ elem fixture.participant recipients

  for_ [ "selfonly", "authoronly" ] \facet ->
    test ("does not serialize " <> facet <> " supporting property history on a forward path") $
      withSigningFixture true \_ -> do
        lift do
          EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
          cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property
            { selfonly = facet == "selfonly", authoronly = facet == "authoronly" }
        history <- lift $ getDeltasForResource (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty)
        liftAff $ assert "The private property must have stored history" $ not $ null history
        serialiseDependencies [ Binding.newRemotePeer ]
          $ NonEmptyList.cons (V (unwrap Binding.visibleProperty) (Value "visible-value"))
          $ NonEmptyList.singleton (R Binding.visibleId)
        Transaction transaction <- AA.get
        let sent = map (_.delta <<< unwrap) transaction.deltas
        liftAff $ assert "Supporting paths must not disclose private property history"
          $ not
          $ any (\(DeltaStoreRecord record) -> elem record.signedDelta sent) history

  for_ [ "", "ExistsF", "NotF", "FilledByF" ] \label ->
    test ("serializes role construction but not synthetic value dependency " <> show label) $
      withSigningFixture true \_ -> do
        serialiseDependencies [ Binding.newRemotePeer ]
          $ NonEmptyList.cons (V label (Value "true"))
          $ NonEmptyList.singleton (R Binding.visibleId)
        Transaction transaction <- AA.get
        let sent = map (_.delta <<< unwrap) transaction.deltas
        liftAff do
          assert "The role construction must still be sent" $ elem (Binding.roleDelta Binding.visibleId) sent
          assert "The synthetic value must not export property history" $ not $ elem Binding.visiblePropertyDelta sent

  test "propagates missing property metadata from a supporting path" $
    withSigningFixture true \_ -> do
      let missingProperty = unwrap Binding.visibleProperty <> "$MissingProperty"
      result <- try $ serialiseDependencies [ Binding.newRemotePeer ]
        $ NonEmptyList.cons (V missingProperty (Value "value"))
        $ NonEmptyList.singleton (R Binding.visibleId)
      liftAff case result of
        Left err -> assert ("Expected missing property error, got: " <> message err) $
          contains (Pattern "MissingProperty") (message err)
        Right _ -> assert "A type-shaped missing property must fail serialization" false

  test "propagates a broken selfonly recipient telescope" $
    withSigningFixture true \_ -> do
      lift do
        EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
        cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property { selfonly = true }
        PerspectRol user <- getPerspectRol Binding.userId
        void $ cacheEntity Binding.userId $ PerspectRol user { binding = Just $ RoleInstance "def:#missing-private-filler" }
      result <- try $ mapReaderT withoutResourceRepair
        $ serialiseDependencies [ Binding.userId ]
        $ NonEmptyList.cons (V (unwrap Binding.visibleProperty) (Value "visible-value"))
        $ NonEmptyList.singleton (R Binding.visibleId)
      liftAff case result of
        Left err -> assert ("Expected missing filler error, got: " <> message err) $
          contains (Pattern "missing-private-filler") (message err)
        Right _ -> assert "A missing filler must fail rather than silently exclude the recipient" false

  for_ [ "selfonly", "authoronly" ] \facet ->
    test ("does not serialize " <> facet <> " property assumptions to another user") $
      withSigningFixture true \_ -> do
        lift do
          EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
          cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property
            { selfonly = facet == "selfonly", authoronly = facet == "authoronly" }
        createDeltasFromAssumption [ Binding.newRemotePeer ] $ Informed.Property Binding.visibleId Binding.visibleProperty
        Transaction transaction <- AA.get
        liftAff $ assert "Property assumptions must not disclose private history"
          $ not
          $ elem Binding.visiblePropertyDelta (map (_.delta <<< unwrap) transaction.deltas)

  test "serializes selfonly history to the owning user through its filler telescope" $
    withSigningFixture true \_ -> do
      lift do
        EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
        cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property { selfonly = true }
        PerspectRol user <- getPerspectRol Binding.userId
        void $ cacheEntity Binding.userId $ PerspectRol user { binding = Just Binding.visibleId }
      history <- lift $ getDeltasForResource (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty)
      liftAff $ assert "The property must have stored history" $ not $ null history
      serialiseDependencies [ Binding.userId, Binding.newRemotePeer ]
        $ NonEmptyList.cons (V (unwrap Binding.visibleProperty) (Value "visible-value"))
        $ NonEmptyList.singleton (R Binding.visibleId)
      Transaction transaction <- AA.get
      let exported = map unwrap transaction.deltas
      liftAff do
        assert "The owner must receive the property on its filler" $
          any (\delta -> elem Binding.userId delta.users && any (\(DeltaStoreRecord record) -> record.signedDelta == delta.delta) history) exported
        assert "Another recipient must not receive that property"
          $ not
          $ any (\delta -> elem Binding.newRemotePeer delta.users && any (\(DeltaStoreRecord record) -> record.signedDelta == delta.delta) history) exported

  test "initial self-perspective visibility retains empty selfonly filler history" $
    withSigningFixture true \_ -> do
      lift do
        EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
        cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property { selfonly = true }
        PerspectRol user <- getPerspectRol Binding.userId
        void $ cacheEntity Binding.userId $ PerspectRol user { binding = Just Binding.visibleId }
        PerspectRol filler <- getPerspectRol Binding.visibleId
        void $ cacheEntity Binding.visibleId $ PerspectRol filler { properties = Object.empty }
      let
        userDomain = RDOM $ ST $ RoleInContext { context: Binding.contextType, role: Binding.userType }
        self = SQD (domain PeerDelivery.visibleObject) (RolGetter $ ENR Binding.userType) userDomain False False
      serialiseRoleInstancesAndPropertiesForInitialVisibility Binding.contextId (NonEmptyArray.singleton Binding.userId)
        self
        [ ENP Binding.visibleProperty ]
        true
        false
      Transaction transaction <- AA.get
      liftAff $ assert "The owner must receive the retained empty-property history" $
        elem Binding.visiblePropertyDelta (map (_.delta <<< unwrap) transaction.deltas)

  for_ [ "ordinary", "selfonly", "authoronly" ] \facet ->
    test ("initial visibility handles " <> facet <> " filter dependencies") $
      withSigningFixture true \_ -> do
        lift do
          EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
          cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property
            { selfonly = facet == "selfonly", authoronly = facet == "authoronly" }
        let
          roleDomain = range PeerDelivery.visibleObject
          valueDomain = VDOM PString Nothing
          getter = SQD roleDomain (PropertyGetter $ ENP Binding.visibleProperty) valueDomain True False
          constant = SQD roleDomain (Constant PString "visible-value") valueDomain True True
          equals = BQD roleDomain (BinaryCombinator EqualsF) getter constant (VDOM PBool Nothing) True False
          selection = makeComposition PeerDelivery.visibleObject (UQD roleDomain FilterF equals roleDomain False False)
        serialiseRoleInstancesAndPropertiesForInitialVisibility Binding.contextId (NonEmptyArray.singleton Binding.newRemotePeer)
          selection
          []
          false
          false
        Transaction transaction <- AA.get
        let sent = map (_.delta <<< unwrap) transaction.deltas
        liftAff $ equal (facet == "ordinary") $ elem Binding.visiblePropertyDelta sent

  test "evaluates both sides of an origin-dependent filter" $
    withFilteredPerspective "OriginObserver" \fixture -> do
      setFixtureProperty fixture.meetingExternal fixture.enabled "false"
      unmatched <- selectedRoles fixture.meeting "OriginDossiers"
      liftAff $ equal [] unmatched
      setFixtureProperty fixture.dossier fixture.eligible "false"
      matched <- selectedRoles fixture.meeting "OriginDossiers"
      liftAff $ equal [ fixture.dossier ] matched

  test "correlates origin-filtered property recipients with the changed result" $
    withFilteredPerspective "OriginObserver" \fixture -> do
      other <- newContext $ filteredStateModel <> "$Dossier"
      attendee <- newRole fixture.meeting $ filteredStateModel <> "$Meeting$Attendees"
      PerspectRol record <- getPerspectRol attendee
      allTypes <- record.pspType ###= roleAspectsClosure
      void $ cacheEntity attendee $ PerspectRol record
        { allTypes = allTypes, states = StateIdentifier <<< unwrap <$> allTypes }
      linkRole attendee other.external
      setFixtureProperty other.external fixture.eligible "false"
      selected <- selectedRoles fixture.meeting "OriginDossiers"
      liftAff $ equal [ fixture.dossier ] selected
      excludedRecipients <- propertyRecipients other.external fixture.endDate fixture.dossierType
      liftAff $ assert "A different selected dossier must not authorize this one"
        $ not
        $ elem fixture.observer excludedRecipients
      setFixtureProperty fixture.meetingExternal fixture.enabled "false"
      selectedAfterOriginChange <- selectedRoles fixture.meeting "OriginDossiers"
      liftAff $ equal [ other.external ] selectedAfterOriginChange
      nowExcluded <- propertyRecipients fixture.dossier fixture.endDate fixture.dossierType
      liftAff $ assert "The originally selected dossier must no longer authorize updates"
        $ not
        $ elem fixture.observer nowExcluded
      nowSelected <- propertyRecipients other.external fixture.endDate fixture.dossierType
      liftAff $ assert "The newly selected dossier must authorize updates" $
        elem fixture.observer nowSelected

  test "registers received CouchDB account credentials as soon as they are complete" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
      runInPDR pdr do
        let
          model = "model://perspectives.domains#CouchdbManagement"
          accountType = model <> "$CouchdbServer$Accounts"
          system = "model://perspectives.domains#System$WithCredentials"
        compileModel model "model://perspectives.domains#xyfxpg3lzq" "12.4" "src/model/systemmodels/couchdbManagement@12.4.arc"
        password <- toStable $ EnumeratedPropertyType $ system <> "$Password"
        domain <- toStable $ EnumeratedPropertyType $ system <> "$AuthorizedDomain"
        username <- toStable $ EnumeratedPropertyType $ system <> "$SpecificUserName"
        root <- toStable $ StateIdentifier accountType
        identity <- perspectivesUser2RoleInstance <$> gets _.perspectivesUser
        person <- identity ##>> getFilledRoles (ContextType socialEnvironment) (EnumeratedRoleType socialEnvironmentPersons)
        otherWorld <- newContext "model://perspectives.domains#System$TheWorld"
        otherIdentity <- newRole otherWorld.context "model://perspectives.domains#System$TheWorld$PerspectivesUsers"
        otherSocial <- newContext "model://perspectives.domains#System$SocialEnvironment"
        otherPerson <- newRole otherSocial.context "model://perspectives.domains#System$SocialEnvironment$Persons"
        linkRole otherPerson otherIdentity
        for_ [ false, true ] \completeOnReceipt -> do
          server <- newContext $ model <> "$CouchdbServer"
          account <- newRole server.context accountType
          linkRole account person
          PerspectRol role <- getPerspectRol account
          allTypes <- role.pspType ###= roleAspectsClosure
          let
            authority = if completeOnReceipt then "https://received.example/" else "https://delayed.example/"
            properties = Object.fromFoldable
              [ Tuple (unwrap password) [ Value "received-password" ]
              , Tuple (unwrap username) [ Value "received-user" ]
              ]
            evaluate = runSterileTransaction $ evaluateStates [ RoleStateEvaluation root account ]
          void $ cacheEntity account $ PerspectRol role
            { isMe = true
            , allTypes = allTypes
            , states = StateIdentifier <<< unwrap <$> allTypes
            , properties =
                if completeOnReceipt then Object.insert (unwrap domain) [ Value authority ] properties
                else properties
            }
          clearQueryCache
          before <- getCredentials authority
          liftAff $ assert "Credentials must not be registered before state evaluation" $ isNothing before
          evaluate
          unless completeOnReceipt do
            incomplete <- getCredentials authority
            liftAff $ assert "Incomplete credentials must not be registered" $ isNothing incomplete
            PerspectRol waiting <- getPerspectRol account
            void $ cacheEntity account $ PerspectRol waiting
              { properties = Object.insert (unwrap domain) [ Value authority ] waiting.properties }
            clearQueryCache
            evaluate
          actual <- getCredentials authority
          liftAff $ equal (Just $ Tuple "received-user" "received-password") $
            actual <#> \(Credential user secret) -> Tuple user secret
          otherAccount <- newRole server.context accountType
          linkRole otherAccount otherPerson
          PerspectRol other <- getPerspectRol otherAccount
          void $ cacheEntity otherAccount $ PerspectRol other
            { allTypes = allTypes
            , states = StateIdentifier <<< unwrap <$> allTypes
            , properties = Object.insert (unwrap domain) [ Value authority ] $
                Object.insert (unwrap username) [ Value "other-user" ] properties
            }
          clearQueryCache
          runSterileTransaction $ evaluateStates [ RoleStateEvaluation root otherAccount ]
          retained <- getCredentials authority
          liftAff $ equal (Just $ Tuple "received-user" "received-password") $
            retained <#> \(Credential user secret) -> Tuple user secret

  test "revisits substates without repeating entry or exit transitions" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
      runInPDR pdr do
        let
          model = "model://perspectives.domains#System"
          contextType = model <> "$PerspectivesSystem"
          condition = contextType <> "$NoGlobalUpgradeHook"
        compileModel model "model://perspectives.domains#tiodn6tcyc" "7.0" "src/model/systemmodels/perspectivesSysteem@7.0.arc"
        fixture <- newContext contextType
        root <- toStable $ StateIdentifier contextType
        state <- toStable $ StateIdentifier condition
        hook <- toStable $ EnumeratedRoleType $ contextType <> "$GlobalUpgradeHook"
        actor <- newRole fixture.context $ contextType <> "$User"
        PerspectRol user <- getPerspectRol actor
        void $ cacheEntity actor $ PerspectRol user { isMe = true }
        void $ newRole fixture.context $ contextType <> "$GlobalUpgradeHook"
        entries <- liftEffect $ Ref.new 0
        exits <- liftEffect $ Ref.new 0
        State originalRoot <- getState root
        compiledRoot <- runSterileTransaction $ ContextState.getCompiledState root
        compiledState <- runSterileTransaction $ ContextState.getCompiledState state
        let
          removeHook = do
            PerspectContext current <- getPerspectContext fixture.context
            void $ cacheEntity fixture.context $ PerspectContext current
              { rolInContext = Object.delete (unwrap hook) current.rolInContext }
            clearQueryCache
          restore = do
            cacheInDomeinFile root $ State originalRoot
            void $ pure $ cacheCompiledContextState root compiledRoot
            void $ pure $ cacheCompiledContextState state compiledState
          checkCounts entryCount exitCount = do
            actualEntries <- liftEffect $ Ref.read entries
            actualExits <- liftEffect $ Ref.read exits
            liftAff do
              equal entryCount actualEntries
              equal exitCount actualExits
          run = do
            cacheInDomeinFile root $ State originalRoot { subStates = [ state ] }
            void $ pure $ cacheCompiledContextState root compiledRoot
              { automaticOnEntry = Map.empty, notifyOnEntry = Map.empty, perspectivesOnEntry = Map.empty }
            void $ pure $ cacheCompiledContextState state compiledState
              { automaticOnEntry = Map.singleton (ENR user.pspType) \_ -> liftEffect $ Ref.modify_ (_ + 1) entries
              , automaticOnExit = Map.singleton (ENR user.pspType) \_ -> liftEffect $ Ref.modify_ (_ + 1) exits
              }
            runSterileTransaction do
              ContextState.enteringState fixture.context root
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              lift $ stateCondition condition (unwrap fixture.context) false
              lift removeHook
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              active <- lift $ ContextState.isActive state fixture.context
              liftAff $ assert "An already-entered parent must revisit its newly valid substate" active
              evaluateStates [ ContextStateEvaluation root fixture.context, ContextStateEvaluation state fixture.context ]
              checkCounts 1 0
              lift $ void $ newRole fixture.context $ contextType <> "$GlobalUpgradeHook"
              lift clearQueryCache
              lift $ stateCondition condition (unwrap fixture.context) false
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              stillActive <- lift $ ContextState.isActive state fixture.context
              liftAff $ assert "A state cannot undo its entry in the same transaction" stillActive
              checkCounts 1 0
            runSterileTransaction do
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              active <- lift $ ContextState.isActive state fixture.context
              liftAff $ assert "A fresh transaction must allow the state to exit" $ not active
              lift removeHook
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              stillInactive <- lift $ ContextState.isActive state fixture.context
              liftAff $ assert "A state cannot undo its exit in the same transaction" $ not stillInactive
              checkCounts 1 1
            runSterileTransaction do
              evaluateStates [ ContextStateEvaluation root fixture.context, ContextStateEvaluation root fixture.context ]
              checkCounts 2 1
            runSterileTransaction do
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              lift $ void $ newRole fixture.context $ contextType <> "$GlobalUpgradeHook"
              lift clearQueryCache
              evaluateStates [ ContextStateEvaluation root fixture.context ]
              active <- lift $ ContextState.isActive state fixture.context
              liftAff $ assert "An unchanged active state must still be allowed to exit later" $ not active
              checkCounts 2 2
        catchError (run *> restore) \e -> restore *> throwError e

  test "activates repository Success states after an initially false evaluation" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
      runInPDR pdr do
        let
          couchdb = "model://perspectives.domains#CouchdbManagement"
          tools = "model://joopringelberg.nl#RepositoryTools"
        compileModel couchdb "model://perspectives.domains#xyfxpg3lzq" "12.4" "src/model/systemmodels/couchdbManagement@12.4.arc"
        compileModel tools tools "1.0" "src/model/testmodels/repositoryTools@1.0.arc"
        for_ [ "perspectives.domains", "joopringelberg.nl" ] \domain -> do
          let
            testCase = if domain == "perspectives.domains" then "CreatePerspectivesDomainsRepository" else "CreateJoopringelbergNlRepository"
            condition = tools <> "$" <> testCase <> "$External$Success"
          fixture <- newContext $ tools <> "$" <> testCase
          server <- newContext $ couchdb <> "$CouchdbServer"
          void $ newRole server.context $ couchdb <> "$CouchdbServer$Admin"
          reference <- newRole fixture.context $ tools <> "$" <> testCase <> "$Server"
          linkRole reference server.external
          repository <- newContext $ couchdb <> "$Repository"
          registration <- newRole server.context $ couchdb <> "$CouchdbServer$Repositories"
          linkRole registration repository.external
          namespace <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbServer$Repositories$NameSpace"
          PerspectRol ref <- getPerspectRol registration
          void $ cacheEntity registration $ PerspectRol ref
            { properties = Object.singleton (unwrap namespace) [ Value domain ] }
          state <- toStable $ StateIdentifier condition
          root <- toStable $ StateIdentifier $ tools <> "$" <> testCase <> "$External"
          admin <- toStable $ EnumeratedRoleType $ couchdb <> "$Repository$Admin"
          let
            evaluation = RoleStateEvaluation root fixture.external
            removeAdmin = do
              PerspectContext current <- getPerspectContext repository.context
              void $ cacheEntity repository.context $ PerspectContext current
                { rolInContext = Object.delete (unwrap admin) current.rolInContext }
              clearQueryCache
          runSterileTransaction do
            RoleState.enteringRoleState fixture.external root
            lift $ stateCondition condition (unwrap fixture.external) false
            evaluateStates [ evaluation ]
            lift $ void $ newRole repository.context $ couchdb <> "$Repository$Admin"
            lift $ stateCondition condition (unwrap fixture.external) true
            evaluateStates [ evaluation ]
            active <- lift $ RoleState.isActive state fixture.external
            liftAff $ assert (testCase <> " Success must activate in the same transaction") active
            lift removeAdmin
            evaluateStates [ evaluation ]
            stillActive <- lift $ RoleState.isActive state fixture.external
            liftAff $ assert "A role state cannot undo its entry in the same transaction" stillActive
          runSterileTransaction do
            lift $ void $ newRole repository.context $ couchdb <> "$Repository$Admin"
            lift clearQueryCache
            evaluateStates [ evaluation ]
            lift removeAdmin
            evaluateStates [ evaluation ]
            active <- lift $ RoleState.isActive state fixture.external
            liftAff $ assert "An unchanged active role state must still be allowed to exit later" $ not active
            lift $ void $ newRole repository.context $ couchdb <> "$Repository$Admin"
            lift clearQueryCache
            evaluateStates [ evaluation ]
            stillInactive <- lift $ RoleState.isActive state fixture.external
            liftAff $ assert "A role state cannot undo its exit in the same transaction" $ not stillInactive

type FilteredPerspectiveFixture =
  { meeting :: ContextInstance
  , meetingExternal :: RoleInstance
  , dossier :: RoleInstance
  , observer :: RoleInstance
  , participant :: RoleInstance
  , eligible :: EnumeratedPropertyType
  , enabled :: EnumeratedPropertyType
  , endDate :: EnumeratedPropertyType
  , dossierType :: EnumeratedRoleType
  , secret :: EnumeratedPropertyType
  , shared :: EnumeratedPropertyType
  , participantType :: EnumeratedRoleType
  }

filteredStateModel :: String
filteredStateModel = "model://test.local#FilteredState"

withFilteredPerspective :: String -> (FilteredPerspectiveFixture -> MonadPerspectives Unit) -> Aff Unit
withFilteredPerspective observerName assertions =
  withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
    runInPDR pdr do
      compileModel filteredStateModel filteredStateModel "1.0" "test/filteredStateTransitions.arc"
      meeting <- newContext $ filteredStateModel <> "$Meeting"
      dossier <- newContext $ filteredStateModel <> "$Dossier"
      attendee <- newRole meeting.context $ filteredStateModel <> "$Meeting$Attendees"
      observer <- newRole meeting.context $ filteredStateModel <> "$Meeting$" <> observerName
      participant <- newRole meeting.context $ filteredStateModel <> "$Meeting$Participant"
      for_ [ attendee, observer, participant ] \role -> do
        PerspectRol record <- getPerspectRol role
        allTypes <- record.pspType ###= roleAspectsClosure
        void $ cacheEntity role $ PerspectRol record
          { allTypes = allTypes, states = StateIdentifier <<< unwrap <$> allTypes }
      linkRole attendee dossier.external
      enabled <- toStable $ EnumeratedPropertyType $ filteredStateModel <> "$Meeting$External$Enabled"
      eligible <- toStable $ EnumeratedPropertyType $ filteredStateModel <> "$Dossier$External$Eligible"
      endDate <- toStable $ EnumeratedPropertyType $ filteredStateModel <> "$Dossier$External$EndDate"
      dossierType <- toStable $ EnumeratedRoleType $ filteredStateModel <> "$Dossier$External"
      secret <- toStable $ EnumeratedPropertyType $ filteredStateModel <> "$Meeting$Participant$Secret"
      participantEligible <- toStable $ EnumeratedPropertyType $ filteredStateModel <> "$Meeting$Participant$Eligible"
      shared <- toStable $ EnumeratedPropertyType $ filteredStateModel <> "$Meeting$Participant$Shared"
      participantType <- toStable $ EnumeratedRoleType $ filteredStateModel <> "$Meeting$Participant"
      setFixtureProperty meeting.external enabled "true"
      setFixtureProperty dossier.external eligible "true"
      setFixtureProperty dossier.external endDate "1797638400000"
      setFixtureProperty participant secret "true"
      setFixtureProperty participant participantEligible "true"
      setFixtureProperty participant shared "visible"
      assertions
        { meeting: meeting.context
        , meetingExternal: meeting.external
        , dossier: dossier.external
        , observer
        , participant
        , eligible
        , enabled
        , endDate
        , dossierType
        , secret
        , shared
        , participantType
        }

setFixtureProperty :: RoleInstance -> EnumeratedPropertyType -> String -> MonadPerspectives Unit
setFixtureProperty role property value = do
  PerspectRol record <- getPerspectRol role
  void $ cacheEntity role $ PerspectRol record
    { properties = Object.insert (unwrap property) [ Value value ] record.properties }

selectedRoles :: ContextInstance -> String -> MonadPerspectives (Array RoleInstance)
selectedRoles meeting selection = do
  roleType <- toStable $ CalculatedRoleType $ filteredStateModel <> "$Meeting$" <> selection
  meeting ##= getRoleInstances (CR roleType)

propertyRecipients :: RoleInstance -> EnumeratedPropertyType -> EnumeratedRoleType -> MonadPerspectives (Array RoleInstance)
propertyRecipients role property roleType = runSterileTransaction do
  -- These cache-only fixtures have no construction history to serialize.
  AA.modify \(Transaction transaction) -> Transaction transaction { isExecutingIncomingDeltas = true }
  aisInPropertyDelta role role property property roleType
