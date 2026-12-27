-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.CausalSync where

import Prelude

import Control.Monad.AvarMonadAsk as AA
import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Reader (mapReaderT, runReaderT)
import Control.Monad.Trans.Class (lift)
import Data.Array (any, elem, find, head, length, mapMaybe, null, reverse, sort, (..))
import Data.List.NonEmpty as NonEmptyList
import Data.Either (Either(..), isLeft)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Map as Map
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Decacheable (decache)
import Effect (Effect)
import Effect.Aff.AVar (new)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, message)
import Data.String (Pattern(..), contains)
import Foreign.Object as Object
import Partial.Unsafe (unsafePartial)
import Perspectives.Assignment.StateCache (cacheCompiledContextState, clearModelStates)
import Perspectives.Assignment.SerialiseAsDeltas (serialiseDependencies)
import Perspectives.Assignment.Update (setProperty, withAuthoringRole)
import Perspectives.Authenticate (signDelta)
import Perspectives.CollectAffectedContexts (compileBoth, createDeltasFromAssumption, handleNewCalculatedUsersForBinding)
import Perspectives.ContextAndRole (defaultContextRecord, defaultRolRecord)
import Perspectives.CoreTypes (InformedAssumption(..), MonadPerspectivesTransaction, (##=))
import Perspectives.Cuid2 (cuid2)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Deltas (sortTransactionDeltas)
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.Identifiers (deconstructBuitenRol)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (getMySystem)
import Perspectives.InvertedQuery.Storable (saveInvertedQueries)
import Perspectives.InvertedQuery (InvertedQuery(..))
import Perspectives.Parsing.Arc (domain) as ARC
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo')
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Persistence.API (addDocument_, deleteDatabase, documentsInRange, getDocument, getDocument_, withDatabase)
import Perspectives.Persistence.CausalStore (CausalInstallationDoc(..), CausalRoleDoc(..), causalDatabaseName, ensureCausalEpoch, getCausalRole, recordCausalDelta, reserveCausalStamp, saveCausalRole)
import Perspectives.Persistence.DeltaStore (getDeltasForResource, pruneDeltasThrough, storeDeltaFromSignedDelta)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.PendingTransactionStore (PendingTransactionRecord(..), blockedStatus, failedStatus, getAllPendingTransactions, maxFailedAttempts, pendingTransactionDatabaseName, recordFailedTransaction)
import Perspectives.Persistence.QuarantineStore (QuarantinedTransaction(..), getQuarantinedTransactions, quarantineDatabaseName)
import Perspectives.Persistence.ResourceVersionStore (getResourceVersion, incrementResourceVersion, resetResourceVersion, setResourceVersion)
import Perspectives.Persistence.Types (withoutResourceRepair)
import Perspectives.Persistent (forceSaveContext, forceSaveRole, getPerspectContext, getPerspectRol, saveEntiteit, tryGetPerspectContext, tryGetPerspectRol)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Query.QueryTypes (RoleInContext(..)) as QT
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getEnumeratedRole)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..), defaultEnumeratedRole)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..))
import Perspectives.Representation.Perspective (Perspective(..), StateSpec(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleKind(..), RoleType(..), StateIdentifier(..))
import Perspectives.Representation.Verbs (RoleVerb(..), RoleVerbList(..))
import Perspectives.ResourceIdentifiers (takeGuid)
import Perspectives.RoleAssignment (filledPointsTo)
import Perspectives.RunMonadPerspectivesTransaction (exitContext, phase1, phase2)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.SaveUserData (removeContextInstance, scheduleContextRemoval, scheduleRoleRemoval, setFirstBinding, synchronise)
import Perspectives.ScheduledAssignment (ScheduledAssignment(..))
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.StrippedDelta (stripResourceSchemes)
import Perspectives.Sync.Causal (CausalStamp, Clock, currentCausalEpoch, readCausalStamp, validateCausalDelta)
import Perspectives.Sync.ConstructionBaseline (sameResource, selectBootstrapContextConstruction, selectRoleBaseline)
import Perspectives.Sync.ConstructionHistory (getRoleConstructionHistory)
import Perspectives.Query.Interpreter.Dependencies (Dependency(..))
import Perspectives.Sync.DeltaInTransaction (DeltaInTransaction(..))
import Perspectives.Sync.HandleTransaction (Delta(..), TransactionOutcome(..), executeDeltas, executeTransaction, executeTransactionWithOutcome, executeUniverseRoleDelta)
import Perspectives.Sync.PropertyHistory (conflictPrecedence)
import Perspectives.Sync.PendingTransactions (DrainMode(..), discardPendingTransactionById, drainPendingTransactions, escalationDelay, isEscalated, pendingTransactionSummaries, restartPendingTransactionById, settleIncomingTransaction)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.Transaction (Transaction(..), createTransaction)
import Perspectives.Sync.TransactionForPeer (TransactionForPeer(..), currentTransactionForPeer, withoutPredefinedContextScaffolding)
import Perspectives.Sync.VersionedDelta (currentUniverseEpoch, DeltaEnvelope(..), parseIncomingDelta, signVersionedDelta)
import Perspectives.TypesForDeltas (ContextDelta(..), RoleBindingDelta(..), RoleBindingDeltaType(..), RolePropertyDelta(..), RolePropertyDeltaType(..), UniverseContextDelta(..), UniverseRoleDelta(..), UniverseRoleDeltaType(..))
import Simple.JSON (class WriteForeign, writeJSON)
import Test.BindingReplacement as Binding
import Test.PropertyHistory as History
import Test.Persistence.Recovery (recoveringDatabase)
import Test.Perspectives.Utils (runP)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)
import Test.VerificationBundles (withSigningFixture)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Causal role deletion and coordinated cutover" do
  for_ [ "TheSocialEnvironment", "TheWorld" ] \name ->
    test ("publication retains compatible bootstrap scaffolding for " <> name) $
      withSigningFixture true \key -> do
        prepare key
        let
          context = ContextInstance $ "def:#" <> name
          external = RoleInstance $ unwrap context <> "$External"
          database = "https://bootstrap.invalid/cw_bootstrap/"
          publicContext = ContextInstance $ "pub:" <> database <> "#" <> name
          publicExternal = RoleInstance $ unwrap publicContext <> "$External"
          publicRole = RoleInstance $ "pub:" <> database <> "#visible"
        histories <- map join $ for [ "local", "remote-old" ] \author -> do
          constructor <- signPayload author
            { deltaFormatVersion: 5
            , universeEpoch: currentUniverseEpoch
            , resourceKey: name
            , resourceVersion: 0
            , deltaType: "ConstructEmptyContext"
            , deltaFamily: "UniverseContextDelta"
            , id: name
            , contextType: unwrap Binding.contextType
            , subject: unwrap Binding.userType
            , subjectKind: "ENR"
            }
          for [ "first", "second" ] \installation -> do
            let actor = author <> "-" <> installation
            creation <- constructionFor external true author (stamp actor 1 [])
            membership <- membershipFor external true author 1 (stamp actor 2 [ dot actor 1 ])
            pure { constructor, creation, membership }
        lift do
          void $ cacheEntity context $ PerspectContext defaultContextRecord
            { id = context, buitenRol = external, pspType = Binding.contextType }
          void $ cacheEntity external $ PerspectRol defaultRolRecord
            { id = external, context = context, pspType = Binding.externalType }
          for_ histories \h ->
            for_ [ h.constructor, h.creation, h.membership ] storeDeltaFromSignedDelta
        records <- lift $ getRoleConstructionHistory external
        let selected = map (\(DeltaStoreRecord r) -> r.signedDelta) records
        liftAff do
          equal 3 (length selected)
          assert "The triple must come from one compatible construction" $
            any (\h -> sort selected == sort [ h.constructor, h.creation, h.membership ]) histories
          equal
            ( selectBootstrapContextConstruction context external Binding.externalType
                (map _.constructor histories)
                (histories >>= \h -> [ h.creation, h.membership ])
            )
            ( selectBootstrapContextConstruction context external Binding.externalType
                (reverse $ map _.constructor histories)
                (reverse $ histories >>= \h -> [ h.creation, h.membership ])
            )
          equal (Right Nothing) $
            selectBootstrapContextConstruction context external Binding.externalType
              []
              (histories >>= \h -> [ h.creation, h.membership ])
          for_ (head histories) \h -> do
            let
              incompatible = SignedDelta $ (unwrap h.constructor) { author = PerspectivesUser "unrelated" }
            equal (Right Nothing) $
              selectBootstrapContextConstruction context external Binding.externalType
                [ incompatible ]
                [ h.creation, h.membership ]
        peerPacket <- packet selected
        liftAff $ equal [] (unwrap $ withoutPredefinedContextScaffolding peerPacket).deltas
        creation <- constructionFor Binding.visibleId false "local" (stamp "local" 1 [])
        membership <- membershipFor Binding.visibleId false "local" 1 (stamp "local" 2 [ dot "local" 1 ])
        let
          publication = mapMaybe
            ( \signed -> case parseIncomingDelta (unwrap signed).encryptedDelta of
                Right (UniverseContextEnvelope (UniverseContextDelta d)) ->
                  Just $ UCD signed $ UniverseContextDelta d { id = publicContext }
                Right (UniverseRoleEnvelope (UniverseRoleDelta d)) ->
                  Just $ URD signed $ UniverseRoleDelta d
                    { id = publicContext
                    , roleInstance = if d.deltaType == ConstructExternalRole then publicExternal else publicRole
                    }
                Right (ContextEnvelope (ContextDelta d)) ->
                  Just $ CDD signed $ ContextDelta d
                    { contextInstance = publicContext
                    , roleInstance = if sameResource (unwrap d.roleInstance) (unwrap external) then publicExternal else publicRole
                    }
                _ -> Nothing
            )
            ( map (\(DeltaInTransaction d) -> d.delta) $ sortTransactionDeltas $
                map (\delta -> DeltaInTransaction { users: [], delta }) (selected <> [ creation, membership ])
            )
        lift $ withDatabase "cw_bootstrap" \db ->
          AA.modify \state -> state { databases = Object.insert database db state.databases }
        executeDeltas publication
        executeDeltas publication
        lift do
          forceSaveContext publicContext
          forceSaveRole publicExternal
          forceSaveRole publicRole
        PerspectContext published <- lift $ getDocument database name
        liftAff $ assert "The public context must contain the newly published role" $
          elem publicRole (join $ Object.values published.rolInContext)
        lift $ deleteDatabase "cw_bootstrap"

  test "construction serialisation excludes obsolete lifecycle removals and memberships" $
    withSigningFixture true \key -> do
      prepare key
      lift $ filledPointsTo Binding.userId Binding.newRemotePeer
      let
        external = RoleInstance $ unwrap Binding.contextId <> "$External"
      context <- signPayload "local"
        { deltaFormatVersion: 5
        , universeEpoch: currentUniverseEpoch
        , resourceKey: takeGuid $ unwrap Binding.contextId
        , resourceVersion: 0
        , deltaType: "ConstructEmptyContext"
        , deltaFamily: "UniverseContextDelta"
        , id: takeGuid $ unwrap Binding.contextId
        , contextType: unwrap Binding.contextType
        , subject: unwrap Binding.userType
        , subjectKind: "ENR"
        }
      oldExternalCreation <- constructionFor external true "local" (stamp "local" 1 [])
      oldExternalMembership <- membershipFor external true "local" 1 (stamp "local" 2 [ dot "local" 1 ])
      oldExternalRemoval <- signPayload "local"
        { deltaFormatVersion: 5
        , universeEpoch: currentUniverseEpoch
        , resourceKey: takeGuid $ unwrap external
        , resourceVersion: 2
        , deltaType: "RemoveExternalRoleInstance"
        , deltaFamily: "UniverseRoleDelta"
        , id: takeGuid $ unwrap Binding.contextId
        , contextType: unwrap Binding.contextType
        , roleType: unwrap Binding.externalType
        , roleInstance: takeGuid $ unwrap external
        , subject: unwrap Binding.userType
        , subjectKind: "ENR"
        , causal: stamp "local" 3 [ dot "local" 2 ]
        }
      externalCreation <- constructionFor external true "local" (stamp "local" 4 [ dot "local" 3 ])
      externalMembership <- membershipFor external true "local" 38 (stamp "local" 5 [ dot "local" 4 ])
      original <- constructionFor Binding.visibleId false "local" (stamp "local" 1 [])
      oldMembership <- membershipFor Binding.visibleId false "local" 1 (stamp "local" 2 [ dot "local" 1 ])
      deletion <- roleDeletion (stamp "local" 3 [ dot "local" 2 ])
      recreated <- constructionFor Binding.visibleId false "local" (stamp "local" 4 [ dot "local" 3 ])
      currentMembership <- membershipFor Binding.visibleId false "local" 38 (stamp "local" 5 [ dot "local" 4 ])
      lift do
        void $ cacheEntity external $ PerspectRol defaultRolRecord
          { id = external, context = Binding.contextId, pspType = Binding.externalType }
        for_ [ context, oldExternalCreation, oldExternalMembership, oldExternalRemoval, externalCreation, externalMembership, original, oldMembership, deletion, recreated, currentMembership ]
          storeDeltaFromSignedDelta
      serialiseDependencies [ Binding.newRemotePeer ] (NonEmptyList.singleton $ R Binding.visibleId)
      Transaction serialized <- AA.get
      let exported = map (\(DeltaInTransaction d) -> d.delta) $ sortTransactionDeltas serialized.deltas
      liftAff do
        assert "Current construction must be exported" $ any (_ == recreated) exported
        assert "Current membership must be exported" $ any (_ == currentMembership) exported
        assert "An old construction must not be exported" $ not $ any (_ == original) exported
        assert "An old membership must not be exported" $ not $ any (_ == oldMembership) exported
        assert "A lifecycle removal must not be exported" $ not $ any (_ == deletion) exported
        assert "An obsolete context removal must not be exported" $ not $ any (_ == oldExternalRemoval) exported
      retained <- lift $ getDeltasForResource (unwrap Binding.visibleId)
      liftAff $ assert "Obsolete deletion evidence must remain stored" $
        any (\(DeltaStoreRecord r) -> r.signedDelta == deletion) retained
      for_
        [ Tuple "perspective assumptions" $
            createDeltasFromAssumption [ Binding.newRemotePeer ] (RoleAssumption Binding.contextId Binding.visibleType)
        , Tuple "first binding" do
            EnumeratedRole hidden <- lift $ getEnumeratedRole Binding.hiddenType
            lift $ cacheInDomeinFile Binding.hiddenType $ EnumeratedRole hidden
              { binding = Just $ ST $ QT.RoleInContext { context: Binding.contextType, role: Binding.visibleType } }
            void $ installPerspectiveQueries $ "domain " <> Binding.model <> "\n"
              <> "  case Context\n"
              <> "    user User\n"
              <> "      perspective on Hidden >> binding\n"
              <> "        props (Value) verbs (Consult)\n"
              <> "    thing Hidden filledBy Visible\n"
              <> "    thing Visible\n"
              <> "      property Value (String)\n"
            void $ setFirstBinding Binding.hiddenId Binding.visibleId Nothing
        , Tuple "calculated-user initialisation" do
            queries <- installPerspectiveQueries $ "domain " <> Binding.model <> "\n"
              <> "  case Context\n"
              <> "    user User\n"
              <> "    user CalculatedUser = Hidden >> binding >> context >> User\n"
              <> "      perspective on Visible\n"
              <> "        props (Value) verbs (Consult)\n"
              <> "    thing Hidden filledBy Visible\n"
              <> "    thing Visible\n"
              <> "      property Value (String)\n"
            calculated <- for queries \(InvertedQuery query) ->
              if isJust query.calculatedUserRoleType then do
                compiled <- lift $ compileBoth $ InvertedQuery query
                handleNewCalculatedUsersForBinding Binding.visibleId Binding.hiddenId compiled
                pure true
              else pure false
            liftAff $ assert "The model must supply calculated-user detection queries" $ elem true calculated
        ]
        \(Tuple path disclose) -> do
          AA.modify \(Transaction transaction) -> Transaction transaction { deltas = [], deltaMembership = Set.empty }
          disclose
          Transaction disclosed <- AA.get
          let selected = map (\(DeltaInTransaction d) -> d.delta) disclosed.deltas
          liftAff do
            let
              expected = [ context, externalCreation, externalMembership ] <>
                if path == "calculated-user initialisation" then [] else [ recreated, currentMembership ]
            for_ expected \current ->
              assert (path <> " must disclose " <> show current) $ elem current selected
            for_ [ oldExternalCreation, oldExternalMembership, oldExternalRemoval, original, oldMembership, deletion ] \obsolete ->
              assert (path <> " must exclude obsolete lifecycle evidence") $ not $ elem obsolete selected
      Transaction bound <- AA.get
      let
        database = "https://construction.invalid/cw_construction_baseline/"
        publicContext = ContextInstance $ "pub:" <> database <> "#replacement-context"
        publicExternal = RoleInstance $ unwrap publicContext <> "$External"
        publication = mapMaybe
          ( \signed -> case parseIncomingDelta (unwrap signed).encryptedDelta of
              Right (UniverseRoleEnvelope (UniverseRoleDelta role)) | sameResource (unwrap role.roleInstance) (unwrap external) ->
                Just $ URD signed (UniverseRoleDelta $ role { id = publicContext, roleInstance = publicExternal })
              Right (UniverseContextEnvelope (UniverseContextDelta creation)) ->
                Just $ UCD signed (UniverseContextDelta $ creation { id = publicContext })
              Right (ContextEnvelope (ContextDelta membership)) | sameResource (unwrap membership.roleInstance) (unwrap external) ->
                Just $ CDD signed (ContextDelta $ membership { contextInstance = publicContext, roleInstance = publicExternal })
              _ -> Nothing
          )
          (map (\(DeltaInTransaction d) -> d.delta) $ sortTransactionDeltas bound.deltas)
      lift $ withDatabase "cw_construction_baseline" \db ->
        AA.modify \state -> state { databases = Object.insert database db state.databases }
      executeDeltas publication
      Transaction published <- AA.get
      liftAff $ assert "Publication must not schedule deletion of the new public representation"
        $ not
        $ any
            ( case _ of
                ContextRemoval contextId _ _ -> contextId == publicContext
                RoleRemoval roleId -> roleId == publicExternal
                _ -> false
            )
            published.scheduledAssignments
      lift do
        forceSaveContext publicContext
        forceSaveRole publicExternal
      PerspectContext publishedContext <- lift $ getDocument database "replacement-context"
      PerspectRol publishedExternal <- lift $ getDocument database "replacement-context$External"
      liftAff do
        equal publicContext publishedContext.id
        equal publicExternal publishedExternal.id
      lift $ deleteDatabase "cw_construction_baseline"
      lift do
        decache Binding.contextId
        decache external
        setResourceVersion (unwrap external) 37
        recordCausalDelta oldExternalRemoval
      receive [ externalMembership, context, externalCreation ]
      restoredContext <- lift $ tryGetPerspectContext Binding.contextId
      restoredExternal <- lift $ tryGetPerspectRol external
      restoredVersion <- lift $ getResourceVersion (unwrap external)
      liftAff do
        assert "An identical stored context template must reconstruct an absent context" $ isJust restoredContext
        assert "Its external role must survive the retained old removal" $ isJust restoredExternal
        equal 38 restoredVersion

  test "concurrent constructions are not arbitrarily selected as a baseline" $
    withSigningFixture true \_ -> do
      local <- constructionFor Binding.visibleId false "local" (stamp "local" 1 [])
      remote <- constructionFor Binding.visibleId false "remote-old" (stamp "remote-old" 1 [])
      liftAff $ assert "Concurrent construction requires explicit reconciliation"
        $ isLeft
        $ selectRoleBaseline Binding.visibleId Binding.visibleType Binding.contextId [ local, remote ]

  test "a fresh peer accepts a signed causal construction baseline above version one" $
    withSigningFixture true \key -> do
      prepare key
      let fresh = RoleInstance "def:#fresh-baseline"
      creation <- constructionFor fresh false "local" (stamp "local" 4 [ dot "local" 3 ])
      membership <- membershipFor fresh false "local" 38 (stamp "local" 5 [ dot "local" 4 ])
      receive [ membership, creation ]
      present <- isJust <$> lift (tryGetPerspectRol fresh)
      version <- lift $ getResourceVersion (unwrap fresh)
      pending <- lift $ pendingTransactionDatabaseName >>= \db -> documentsInRange db "" "\xFFFF"
      liftAff do
        assert "The baseline must construct the fresh role" present
        equal 38 version
        equal 0 (length pending.rows)

  test "a deleted peer accepts a newer version-zero construction without losing its counters" $
    withSigningFixture true \key -> do
      prepare key
      deletion <- roleDeletion (stamp "local" 2 [ dot "local" 1 ])
      receive [ deletion ]
      creation <- constructionFor Binding.visibleId false "local" (stamp "local" 3 [ dot "local" 2 ])
      membership <- membershipFor Binding.visibleId false "local" 38 (stamp "local" 4 [ dot "local" 3 ])
      receive [ creation, membership ]
      present <- isJust <$> lift (tryGetPerspectRol Binding.visibleId)
      version <- lift $ getResourceVersion (unwrap Binding.visibleId)
      liftAff do
        assert "A causally newer baseline must recreate the deleted role" present
        equal 38 version
      receive [ creation, membership ]
      afterReplay <- lift $ getResourceVersion (unwrap Binding.visibleId)
      liftAff $ equal 38 afterReplay

  test "a construction baseline does not bypass unrelated property gaps" $
    withSigningFixture true \key -> do
      prepare key
      creation <- constructionFor Binding.visibleId false "local" (stamp "local" 3 [ dot "local" 2 ])
      membership <- membershipFor Binding.visibleId false "local" 38 (stamp "local" 4 [ dot "local" 3 ])
      modification <- propertyChange "local" 5 (stamp "local" 5 [ dot "local" 4 ])
      incoming <- packet [ creation, membership, modification ]
      executeTransaction incoming
      pending <- lift $ pendingTransactionDatabaseName >>= \db -> documentsInRange db "" "\xFFFF"
      roleVersion <- lift $ getResourceVersion (unwrap Binding.visibleId)
      propertyVersion <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 1 (length pending.rows)
        equal 1 roleVersion
        equal 1 propertyVersion

  test "a blocked transaction is retried and removed once its gap has been filled" $
    withSigningFixture true \key -> do
      prepare key
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      receive [ third ]
      blocked <- lift getAllPendingTransactions
      blockedVersion <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 1 (length blocked)
        equal 1 blockedVersion
      second <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      receive [ second ]
      lift $ drainPendingTransactions AfterIncoming
      remaining <- lift getAllPendingTransactions
      version <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 0 (length remaining)
        equal 3 version

  test "a chain of blocked transactions drains in a single call" $
    withSigningFixture true \key -> do
      prepare key
      fourth <- propertyChange "remote-old" 4 $ stamp "remote-old" 3 [ dot "remote-old" 2 ]
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      receive [ fourth ]
      receive [ third ]
      blocked <- lift getAllPendingTransactions
      liftAff $ equal 2 (length blocked)
      second <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      receive [ second ]
      lift $ drainPendingTransactions AfterIncoming
      remaining <- lift getAllPendingTransactions
      version <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 0 (length remaining)
        equal 4 version

  test "a redelivered blocked transaction keeps a single pending record" $
    withSigningFixture true \key -> do
      prepare key
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      incoming <- packet [ third ]
      executeTransaction incoming
      executeTransaction incoming
      pending <- lift $ pendingTransactionDatabaseName >>= \db -> documentsInRange db "" "\xFFFF"
      liftAff $ equal 1 (length pending.rows)

  test "failed transactions are kept, stop being retried, and are retried at startup" $
    withSigningFixture true \key -> do
      prepare key
      second <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      incoming <- packet [ second ]
      for_ (1 .. maxFailedAttempts) \_ -> lift $ recordFailedTransaction incoming "simulated failure"
      failed <- lift getAllPendingTransactions
      liftAff case failed of
        [ PendingTransactionRecord r ] -> do
          equal maxFailedAttempts r.attempts
          equal failedStatus r.status
          equal (Just "simulated failure") r.lastError
        _ -> assert "Expected exactly one pending record" false
      lift $ drainPendingTransactions AfterIncoming
      notRetried <- lift $ getResourceVersion History.propertyKey
      liftAff $ equal 1 notRetried
      lift $ drainPendingTransactions AtStartup
      remaining <- lift getAllPendingTransactions
      version <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 0 (length remaining)
        equal 2 version

  test "a failed transaction that turns out to be blocked keeps a single pending record" $
    withSigningFixture true \key -> do
      prepare key
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      incoming <- packet [ third ]
      lift $ recordFailedTransaction incoming "simulated failure"
      lift $ drainPendingTransactions AfterIncoming
      records <- lift getAllPendingTransactions
      liftAff case records of
        [ PendingTransactionRecord r ] -> do
          equal blockedStatus r.status
          equal 1 r.attempts
          assert "The retry must record the gap" (not $ null r.missingDeltas)
        _ -> assert "Expected exactly one pending record" false

  test "an execution failure is stored as a pending record instead of being lost" $
    withSigningFixture true \key -> do
      prepare key
      second <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      incoming <- packet [ second ]
      done <- lift $ settleIncomingTransaction incoming (Left $ error "simulated crash")
      stored <- lift getAllPendingTransactions
      liftAff do
        assert "A failed transaction must not be reported as handled" (not done)
        equal 1 (length stored)
      executed <- lift $ settleIncomingTransaction incoming (Right Executed)
      remaining <- lift getAllPendingTransactions
      liftAff do
        assert "An executed transaction is handled" executed
        equal 0 (length remaining)

  test "a cross-author chain of blocked transactions drains completely (§10.8 test 3)" $
    withSigningFixture true \key -> do
      prepare key
      fourth <- propertyChange "local" 4 $ stamp "local" 2 [ dot "local" 1, dot "remote-old" 1 ]
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 1 [ dot "local" 1 ]
      receive [ fourth ]
      receive [ third ]
      blocked <- lift getAllPendingTransactions
      liftAff $ equal 2 (length blocked)
      second <- propertyChange "local" 2 $ stamp "local" 1 []
      receive [ second ]
      lift $ drainPendingTransactions AfterIncoming
      remaining <- lift getAllPendingTransactions
      version <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 0 (length remaining)
        equal 4 version

  test "escalation is derived from a pending record's status, gaps and age (§10.7)" $
    withSigningFixture true \key -> do
      prepare key
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      receive [ third ]
      blocked <- lift getAllPendingTransactions
      liftAff case blocked of
        [ record@(PendingTransactionRecord r) ] -> case r.blockedSince of
          Nothing -> assert "A blocked record must remember when it was first stored" false
          Just since -> do
            assert "A recently blocked record is not escalated" $ not $ isEscalated since record
            assert "A record blocked for a day is escalated" $ isEscalated (since + escalationDelay) record
            assert "A blocked record without known gaps is not escalated"
              $ not
              $ isEscalated (since + escalationDelay) (PendingTransactionRecord r { missingDeltas = [] })
            assert "A failed record is escalated immediately" $ isEscalated since (PendingTransactionRecord r { status = failedStatus })
        _ -> assert "Expected exactly one pending record" false
      summaries <- lift pendingTransactionSummaries
      liftAff case summaries of
        [ summary ] -> do
          equal blockedStatus summary.status
          assert "A fresh blocked record is not reported as escalated" $ not summary.escalated
          assert "The summary lists the missing deltas" $ not $ null summary.missingDeltas
        _ -> assert "Expected exactly one summary" false

  test "a user retry restarts a failed record so that the next drain retries it (§10.7)" $
    withSigningFixture true \key -> do
      prepare key
      second <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      incoming <- packet [ second ]
      for_ (1 .. maxFailedAttempts) \_ -> lift $ recordFailedTransaction incoming "simulated failure"
      failed <- lift getAllPendingTransactions
      docId <- case failed of
        [ PendingTransactionRecord r ] -> pure r._id
        _ -> throwError $ error "Expected exactly one pending record"
      unknown <- lift $ restartPendingTransactionById "no-such-record"
      restarted <- lift $ restartPendingTransactionById docId
      records <- lift getAllPendingTransactions
      liftAff do
        assert "Restarting an unknown record reports false" $ not unknown
        assert "Restarting a known record reports true" restarted
        case records of
          [ PendingTransactionRecord r ] -> do
            equal blockedStatus r.status
            equal 0 r.attempts
            assert "A restart resets the escalation clock" $ isJust r.blockedSince
            equal 0 r.historyRequests
          _ -> assert "Expected exactly one pending record" false
      lift $ drainPendingTransactions AfterIncoming
      remaining <- lift getAllPendingTransactions
      version <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 0 (length remaining)
        equal 2 version

  test "a user discard removes a pending record (§10.7)" $
    withSigningFixture true \key -> do
      prepare key
      third <- propertyChange "remote-old" 3 $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      receive [ third ]
      blocked <- lift getAllPendingTransactions
      docId <- case blocked of
        [ PendingTransactionRecord r ] -> pure r._id
        _ -> throwError $ error "Expected exactly one pending record"
      lift $ discardPendingTransactionById docId
      remaining <- lift getAllPendingTransactions
      version <- lift $ getResourceVersion History.propertyKey
      liftAff do
        equal 0 (length remaining)
        equal 1 version

  test "membership alone cannot establish a high-version construction baseline" $
    withSigningFixture true \key -> do
      prepare key
      let fresh = RoleInstance "def:#membership-without-construction"
      membership <- membershipFor fresh false "local" 38 (stamp "local" 5 [ dot "local" 4 ])
      receive [ membership ]
      pending <- lift $ pendingTransactionDatabaseName >>= \db -> documentsInRange db "" "\xFFFF"
      role <- lift $ tryGetPerspectRol fresh
      version <- lift $ getResourceVersion (unwrap fresh)
      liftAff do
        equal 1 (length pending.rows)
        assert "An incomplete baseline must not create a role" $ isNothing role
        equal 0 version

  test "a missing context constructor cannot bootstrap an external role" $
    withSigningFixture true \key -> do
      prepare key
      let external = RoleInstance "def:#missing-baseline-context$External"
      creation <- constructionFor external true "local" (stamp "local" 4 [ dot "local" 3 ])
      membership <- membershipFor external true "local" 38 (stamp "local" 5 [ dot "local" 4 ])
      receive [ creation, membership ]
      pending <- lift $ pendingTransactionDatabaseName >>= \db -> documentsInRange db "" "\xFFFF"
      role <- lift $ tryGetPerspectRol external
      version <- lift $ getResourceVersion (unwrap external)
      liftAff do
        equal 1 (length pending.rows)
        assert "A context-less baseline must not create its external role" $ isNothing role
        equal 0 version

  test "received membership does not require an outgoing construction baseline" $
    withSigningFixture true \key -> do
      prepare key
      let fresh = RoleInstance "def:#received-membership"
      lift $ void $ cacheEntity fresh $ PerspectRol defaultRolRecord
        { id = fresh, context = Binding.contextId, pspType = Binding.visibleType }
      membership <- membershipFor fresh false "local" 1 (stamp "local" 2 [ dot "local" 1 ])
      receive [ membership ]
      PerspectContext context <- lift $ getPerspectContext Binding.contextId
      version <- lift $ getResourceVersion (unwrap fresh)
      Transaction transaction <- AA.get
      liftAff do
        assert "The received membership must still update the context" $
          case Object.lookup (unwrap Binding.visibleType) context.rolInContext of
            Just roles -> elem fresh roles
            Nothing -> false
        equal 1 version
        assert "Receiving must not echo construction deltas" $ null transaction.deltas

  for_ [ RemoveRoleInstance, RetractRoleInstance ] \operation ->
    test ("receiving " <> show operation <> " does not reserve a local deletion version or causal dot") $
      withSigningFixture true \key -> do
        prepare key
        grantDeletionPermissions
        let target = if operation == RetractRoleInstance then Binding.userId else Binding.visibleId
        beforeVersion <- lift $ getResourceVersion (unwrap target)
        CausalRoleDoc beforeClock <- lift $ getCausalRole (unwrap target)
        signed <- signPayload "remote-old" $ stripResourceSchemes $ removal operation target Binding.contextId
        AA.modify \t -> Transaction (unwrap t) { isExecutingIncomingDeltas = true }
        executeUniverseRoleDelta
          (removal operation target Binding.contextId)
          signed
        afterVersion <- lift $ getResourceVersion (unwrap target)
        CausalRoleDoc afterClock <- lift $ getCausalRole (unwrap target)
        Transaction tr <- AA.get
        liftAff do
          equal beforeVersion afterVersion
          equal beforeClock.clock afterClock.clock
          assert "Received removal must still schedule physical deletion" $
            any
              ( case _ of
                  RoleRemoval rid -> rid == target
                  _ -> false
              )
              tr.scheduledAssignments
          assert "Received removal must still schedule state exits" $ any (_ == target) tr.rolesToExit
          assert "Received removal must not originate deltas" $ null tr.deltas

  for_ [ RemoveExternalRoleInstance, RemoveUnboundExternalRoleInstance ] \operation ->
    test ("receiving " <> show operation <> " preserves local exit effects without echoing the deletion") $
      withSigningFixture true \key -> do
        prepare key
        grantDeletionPermissions
        installExitPerspectiveQueries
        lift do
          PerspectRol remote <- getPerspectRol Binding.oldRemotePeer
          void $ cacheEntity Binding.oldRemotePeer $ PerspectRol remote { isMe = false }
          PerspectContext context <- getPerspectContext Binding.contextId
          void $ cacheEntity Binding.contextId $ PerspectContext context
            { states = [ StateIdentifier $ unwrap Binding.contextType ] }
          for_ [ Binding.userId, Binding.visibleId ] \rid -> do
            PerspectRol role <- getPerspectRol rid
            void $ cacheEntity rid $ PerspectRol role { states = [ StateIdentifier $ unwrap role.pspType ] }
        removed <- Binding.addFilledContext "received-removal" Binding.userType Binding.localPeer true
        reaction <- Binding.addFilledContext "exit-reaction" Binding.userType Binding.oldRemotePeer false
        let
          external = RoleInstance $ unwrap removed.context <> "$External"
          root = StateIdentifier $ unwrap Binding.contextType
          onExit _ = withAuthoringRole (ENR Binding.userType) do
            setProperty [ Binding.visibleId ] Binding.visibleProperty Nothing [ Value "exit reaction" ]
            scheduleContextRemoval (Just $ ENR Binding.userType) [] reaction.context
            void $ scheduleRoleRemoval synchronise Binding.visibleId
          isExitProperty signed = case parseIncomingDelta (unwrap signed).encryptedDelta of
            Right (RolePropertyEnvelope (RolePropertyDelta d)) ->
              d.property == Binding.visibleProperty && d.values == [ Value "exit reaction" ]
                && d.subject == ENR Binding.userType
            _ -> false
          isReactionDeletion signed = case parseIncomingDelta (unwrap signed).encryptedDelta of
            Right (UniverseRoleEnvelope (UniverseRoleDelta d)) ->
              takeGuid (unwrap d.id) == takeGuid (unwrap reaction.context)
                && d.deltaType == RemoveExternalRoleInstance
                && d.subject == ENR Binding.userType
            _ -> false
          isExitRoleDeletion signed = case parseIncomingDelta (unwrap signed).encryptedDelta of
            Right (UniverseRoleEnvelope (UniverseRoleDelta d)) ->
              takeGuid (unwrap d.roleInstance) == takeGuid (unwrap Binding.visibleId)
                && d.deltaType == RemoveRoleInstance
                && d.subject == ENR Binding.userType
            _ -> false
        void $ pure $ cacheCompiledContextState root
          { query: \_ -> pure (Value "true")
          , objectGetter: Nothing
          , automaticOnEntry: Map.empty
          , automaticOnExit: Map.singleton (ENR Binding.userType) onExit
          , notifyOnEntry: Map.empty
          , notifyOnExit: Map.empty
          , perspectivesOnEntry: Map.empty
          }
        result <- try do
          lift do
            PerspectContext context <- getPerspectContext removed.context
            void $ cacheEntity removed.context $ PerspectContext context { states = [ root ] }
          beforeVersion <- lift $ getResourceVersion (unwrap external)
          CausalRoleDoc beforeClock <- lift $ getCausalRole (unwrap external)
          signed <- signPayload "remote-old" $ stripResourceSchemes $ removal operation external removed.context
          AA.modify \t -> Transaction (unwrap t) { isExecutingIncomingDeltas = true }
          executeUniverseRoleDelta (removal operation external removed.context) signed
          Transaction incoming <- AA.get
          assignment <-
            case
              find
                ( case _ of
                    ContextRemoval cid _ _ -> cid == removed.context
                    _ -> false
                )
                incoming.scheduledAssignments
              of
              Nothing -> throwError $ error "Received context removal was not scheduled"
              Just scheduled -> pure scheduled
          sharing <- liftAff $ createTransaction (ENR $ EnumeratedRoleType DEP.sysUser) true >>= new
          -- Exercise the same fresh sharing boundary used by runSharing, without sending to a broker.
          Transaction effects <- lift $ runReaderT
            (unsafePartial (exitContext Set.empty assignment) *> AA.get)
            sharing
          afterVersion <- lift $ getResourceVersion (unwrap external)
          CausalRoleDoc afterClock <- lift $ getCausalRole (unwrap external)
          history <- lift $ getDeltasForResource History.propertyKey
          reactionHistory <- lift $ getDeltasForResource (unwrap reaction.context <> "$External")
          liftAff do
            equal beforeVersion afterVersion
            equal beforeClock.clock afterClock.clock
            assert "Exit property changes must retain their local authorization subject" $
              any (\(DeltaStoreRecord r) -> isExitProperty r.signedDelta) history
            assert "Exit-action deletion of another context must be generated for peers" $
              any (\(DeltaStoreRecord r) -> isReactionDeletion r.signedDelta) reactionHistory
            assert "Exit property changes must remain in the sharing transaction" $
              any (\(DeltaInTransaction d) -> isExitProperty d.delta) effects.deltas
            assert "Exit-action context deletion must remain in the sharing transaction" $
              any (\(DeltaInTransaction d) -> isReactionDeletion d.delta) effects.deltas
            assert "Exit-action role deletion must remain in the sharing transaction" $
              any (\(DeltaInTransaction d) -> isExitRoleDeletion d.delta) effects.deltas
          exited <- lift $ getPerspectContext removed.context
          liftAff $ assert "Received context must exit its active state" $ null (unwrap exited).states
          lift $ removeContextInstance removed.context Nothing
          absent <- isNothing <$> lift (tryGetPerspectContext removed.context)
          liftAff $ assert "Received context must still be physically removable" absent
        void $ pure $ clearModelStates (ModelUri Binding.model)
        case result of
          Left err -> throwError err
          Right _ -> pure unit

  for_ [ "local", "remote-old" ] \writer ->
    test ("deletes a role after observing the earlier property write by " <> writer) $
      withSigningFixture true \key -> do
        prepare key
        modification <- propertyChange writer 2 $ stamp writer 1 []
        receive [ modification ]
        value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
        liftAff $ equal [ Value "changed" ] value
        deletion <- roleDeletion $ stamp "local" 2 [ dot writer 1 ]
        receive [ deletion ]
        absent <- isNothing <$> lift (tryGetPerspectRol Binding.visibleId)
        liftAff $ assert "Historical writes must not prevent physical role deletion" absent

  test "a genuinely concurrent write suppresses deletion" $
    withSigningFixture true \key -> do
      prepare key
      modification <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      deletion <- roleDeletion $ stamp "local" 2 []
      receive [ modification ]
      receive [ deletion ]
      present <- isJust <$> lift (tryGetPerspectRol Binding.visibleId)
      value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff do
        assert "A concurrent edit must retain the role" present
        equal [ Value "changed" ] value

  -- I-4/I-5: "remote-old" wins a conflict at version 2 over "local"; "local" then builds
  -- version 3 (a relative AddProperty) on its own losing write. Every delivery order
  -- must converge on the fold of the winners: remote's v2 followed by local's v3.
  for_
    [ { name: "winner first", order: [ "remote2", "local2", "local3" ] }
    , { name: "late winner after a relative follow-up", order: [ "local2", "local3", "remote2" ] }
    , { name: "late winner between", order: [ "local2", "remote2", "local3" ] }
    ]
    \scenario ->
      test ("property conflicts converge regardless of delivery order (" <> scenario.name <> ")") $
        withSigningFixture true \key -> do
          prepare key
          remote2 <- propertyOperation "remote-old" 2 "SetProperty" [ "x" ] $ stamp "remote-old" 1 []
          local2 <- propertyOperation "local" 2 "SetProperty" [ "y" ] $ stamp "local" 1 []
          local3 <- propertyOperation "local" 3 "AddProperty" [ "z" ] $ stamp "local" 2 [ dot "local" 1 ]
          let
            pick = case _ of
              "remote2" -> remote2
              "local2" -> local2
              _ -> local3
          for_ scenario.order \name -> receive [ pick name ]
          value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
          version <- lift $ getResourceVersion History.propertyKey
          records <- lift $ getDeltasForResource History.propertyKey
          liftAff do
            equal [ Value "x", Value "z" ] (sort value)
            equal 3 version
            assert "The losing write must not stay applied"
              $ isJust
              $ find (\(DeltaStoreRecord r) -> (unwrap r.signedDelta).encryptedDelta == (unwrap local2).encryptedDelta && not r.applied) records
            assert "The winning write must be applied"
              $ isJust
              $ find (\(DeltaStoreRecord r) -> (unwrap r.signedDelta).encryptedDelta == (unwrap remote2).encryptedDelta && r.applied) records

  test "a late conflict loser below the local version stays outdated" $
    withSigningFixture true \key -> do
      prepare key
      remote2 <- propertyOperation "remote-old" 2 "SetProperty" [ "x" ] $ stamp "remote-old" 1 []
      remote3 <- propertyOperation "remote-old" 3 "AddProperty" [ "w" ] $ stamp "remote-old" 2 [ dot "remote-old" 1 ]
      local2 <- propertyOperation "local" 2 "SetProperty" [ "y" ] $ stamp "local" 1 []
      receive [ remote2 ]
      receive [ remote3 ]
      receive [ local2 ]
      value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      records <- lift $ getDeltasForResource History.propertyKey
      liftAff do
        equal [ Value "w", Value "x" ] (sort value)
        assert "A late loser is kept as outdated evidence"
          $ isJust
          $ find (\(DeltaStoreRecord r) -> (unwrap r.signedDelta).encryptedDelta == (unwrap local2).encryptedDelta && not r.applied && r.disposition == Just "Outdated") records

  -- I-13: two different deltas of one author at one version (counter loss) are ordered by
  -- their signed content, so the outcome does not depend on arrival order.
  for_ [ true, false ] \firstX ->
    test ("same-author conflicts at one version are resolved independently of arrival order (" <> (if firstX then "x first" else "y first") <> ")") $
      withSigningFixture true \key -> do
        prepare key
        x <- propertyOperation "remote-old" 2 "SetProperty" [ "x" ] $ stamp "remote-old" 1 []
        y <- propertyOperation "remote-old" 2 "SetProperty" [ "y" ] $ stamp "remote-old" 2 []
        receive [ if firstX then x else y ]
        receive [ if firstX then y else x ]
        value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
        let expected = if conflictPrecedence x y == GT then [ Value "x" ] else [ Value "y" ]
        liftAff $ equal expected value

  test "a concurrent write arriving after deletion restores the role and its property" $
    withSigningFixture true \key -> do
      prepare key
      deletion <- roleDeletion $ stamp "local" 2 []
      receive [ deletion ]
      absent <- isNothing <$> lift (tryGetPerspectRol Binding.visibleId)
      liftAff $ assert "The role must actually have been deleted first" absent
      modification <- propertyChange "remote-old" 2 $ stamp "remote-old" 1 []
      receive [ modification ]
      present <- isJust <$> lift (tryGetPerspectRol Binding.visibleId)
      value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff do
        assert "A concurrent edit must restore the deleted role" present
        equal [ Value "changed" ] value

  test "an observed delayed write neither resurrects a role nor waits for obsolete version gaps" $
    withSigningFixture true \key -> do
      prepare key
      deletion <- roleDeletion $ stamp "local" 2 [ dot "local" 1 ]
      receive [ deletion ]
      modification <- propertyChange "local" 5 $ stamp "local" 1 []
      receive [ modification ]
      absent <- isNothing <$> lift (tryGetPerspectRol Binding.visibleId)
      version <- lift $ getResourceVersion History.propertyKey
      records <- lift $ getDeltasForResource History.propertyKey
      liftAff do
        assert "An observed old write must not resurrect the role" absent
        equal 5 version
        assert "Covered history must remain available for later concurrent restoration"
          $ isJust
          $ find (\(DeltaStoreRecord r) -> r.resourceVersion == 5 && r.applied && r.disposition == Just "CoveredByDeletion") records

  test "an unauthorised deletion cannot establish a causal tombstone" $
    withSigningFixture true \key -> do
      prepare key
      EnumeratedRole metadata <- lift $ getEnumeratedRole Binding.userType
      let revoke (Perspective p) = Perspective p { roleVerbs = EM.empty }
      lift $ cacheInDomeinFile Binding.userType $ EnumeratedRole metadata { perspectives = map revoke metadata.perspectives }
      deletion <- roleDeletion $ stamp "local" 2 []
      result <- try $ receive [ deletion ]
      CausalRoleDoc state <- lift $ getCausalRole (unwrap Binding.visibleId)
      present <- isJust <$> lift (tryGetPerspectRol Binding.visibleId)
      liftAff do
        assert "Rejected deletion must report failure" $ isLeft result
        equal [] state.deletions
        assert "Rejected deletion must leave the role intact" present

  test "an unauthorised role construction fails the transaction and leaves no trace (I-12)" $
    withSigningFixture true \key -> do
      prepare key
      EnumeratedRole metadata <- lift $ getEnumeratedRole Binding.userType
      let revoke (Perspective p) = Perspective p { roleVerbs = EM.empty }
      lift $ cacheInDomeinFile Binding.userType $ EnumeratedRole metadata { perspectives = map revoke metadata.perspectives }
      let
        intruder = RoleInstance "def:#unauthorised-role"
        intruderKey = takeGuid $ unwrap intruder
      construction <- constructionFor intruder false "local" (stamp "local" 1 [])
      result <- try $ receive [ construction ]
      version <- lift $ getResourceVersion intruderKey
      stored <- lift $ getDeltasForResource intruderKey
      present <- isJust <$> lift (tryGetPerspectRol intruder)
      liftAff do
        assert "An unauthorised construction must fail, so the transaction stays pending" $ isLeft result
        equal 0 version
        assert "An unauthorised construction must not be recorded as applied" $ null stored
        assert "An unauthorised construction must not create the role" $ not present

  for_ [ SetFirstBinding, ReplaceBinding ] \deltaType ->
    test ("a missing filler keeps " <> show deltaType <> " pending until it can apply") $
      withSigningFixture true \key -> do
        prepare key
        EnumeratedRole metadata <- lift $ getEnumeratedRole Binding.userType
        let
          grant (Perspective p) = Perspective p
            { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType)
                (Including [ Create, CreateAndFill, Fill, Remove ])
            }
          missing = RoleInstance "def:#late-binding-filler"
          bindingKey = unwrap Binding.visibleId <> "#binding"
          original = if deltaType == ReplaceBinding then Just Binding.localPeer else Nothing
        lift do
          cacheInDomeinFile Binding.userType $ EnumeratedRole metadata { perspectives = map grant metadata.perspectives }
          PerspectRol role <- getPerspectRol Binding.visibleId
          void $ cacheEntity Binding.visibleId $ PerspectRol role { binding = original }
        binding <- signVersionedDelta $ stripResourceSchemes $ RoleBindingDelta
          { filled: Binding.visibleId
          , filledType: Binding.visibleType
          , filler: Just missing
          , fillerType: Just Binding.visibleType
          , oldFiller: original
          , oldFillerType: if deltaType == ReplaceBinding then Just $ EnumeratedRoleType DEP.perspectivesUsers else Nothing
          , deltaType
          , subject: ENR Binding.userType
          , resourceKey: bindingKey
          , resourceVersion: 1
          }
        incoming <- packet [ binding ]
        result <- try $ mapReaderT withoutResourceRepair $ executeTransactionWithOutcome incoming
        done <- lift $ settleIncomingTransaction incoming result
        pending <- lift getAllPendingTransactions
        version <- lift $ getResourceVersion bindingKey
        stored <- lift $ getDeltasForResource bindingKey
        PerspectRol unchanged <- lift $ getPerspectRol Binding.visibleId
        liftAff do
          assert "Missing filler must fail execution" $ isLeft result
          assert "The transaction must remain pending" $ not done
          equal 1 (length pending)
          equal 0 version
          assert "An unapplied binding must not be recorded as Applied" $ null stored
          equal original unchanged.binding
        lift $ void $ cacheEntity missing $ PerspectRol defaultRolRecord
          { id = missing, context = Binding.contextId, pspType = Binding.visibleType }
        outcome <- executeTransactionWithOutcome incoming
        phase1 false (ENR Binding.userType) unit
        handled <- lift $ settleIncomingTransaction incoming (Right outcome)
        remaining <- lift getAllPendingTransactions
        appliedVersion <- lift $ getResourceVersion bindingKey
        PerspectRol applied <- lift $ getPerspectRol Binding.visibleId
        liftAff do
          assert "The retry succeeds once its filler exists" handled
          equal 0 (length remaining)
          equal 1 appliedVersion
          equal (Just missing) applied.binding

  test "the resource version store never lowers a version without an explicit reset (I-11)" $
    Binding.withFixture Binding.localPeer [] [] do
      let key = "def:#monotonic-version"
      lift $ setResourceVersion key 5
      lift $ setResourceVersion key 3
      afterLowering <- lift $ getResourceVersion key
      lift $ setResourceVersion key 7
      afterRaising <- lift $ getResourceVersion key
      lift $ resetResourceVersion key 2
      afterReset <- lift $ getResourceVersion key
      liftAff do
        equal 5 afterLowering
        equal 7 afterRaising
        equal 2 afterReset

  test "reserves persistent installation-specific counters across role storage aliases" $
    Binding.withFixture Binding.localPeer [] [] do
      installation <- lift ensureCausalEpoch
      first <- lift $ reserveCausalStamp (unwrap Binding.visibleId)
      second <- lift $ reserveCausalStamp "visible"
      CausalRoleDoc stored <- lift $ getCausalRole "visible"
      sameInstallation <- lift ensureCausalEpoch
      liftAff do
        equal installation sameInstallation
        equal first.dot.actor second.dot.actor
        equal 2 second.dot.counter
        equal [ first.dot ] second.context
        equal [ second.dot ] stored.clock
        assert "The role clock must be durably stored" $ isJust stored._rev

  test "signs property and binding changes with one causal clock for their role" $
    withSigningFixture true \_ -> do
      property <- signVersionedDelta $ RolePropertyDelta
        { resourceKey: History.propertyKey
        , resourceVersion: 2
        , deltaType: SetProperty
        , id: RoleInstance "visible"
        , roleType: Binding.visibleType
        , property: Binding.visibleProperty
        , values: [ Value "changed" ]
        , subject: ENR Binding.userType
        , provenance: Nothing
        }
      binding <- signVersionedDelta $ RoleBindingDelta
        { resourceKey: unwrap Binding.visibleId <> "#binding"
        , resourceVersion: 1
        , deltaType: SetFirstBinding
        , filled: RoleInstance "visible"
        , filledType: Binding.visibleType
        , filler: Just Binding.localPeer
        , fillerType: Just $ EnumeratedRoleType DEP.perspectivesUsers
        , oldFiller: Nothing
        , oldFillerType: Nothing
        , subject: ENR Binding.userType
        }
      liftAff do
        equal (Right unit) $ validateCausalDelta property
        equal (Right unit) $ validateCausalDelta binding
        case readCausalStamp (unwrap property).encryptedDelta, readCausalStamp (unwrap binding).encryptedDelta of
          Right (Just first), Right (Just second) -> do
            equal first.dot.actor second.dot.actor
            equal (first.dot.counter + 1) second.dot.counter
            equal [ first.dot ] second.context
          _, _ -> assert "Every newly signed role mutation needs causal metadata" false

  test "recovers causal counters after restarting and separates installations of the same author" do
    name <- liftEffect $ cuid2 "causalPersistence"
    first <- runPerspectivesWithoutCouchdb name $ reserveCausalStamp "visible"
    second <- runPerspectivesWithoutCouchdb name $ reserveCausalStamp "visible"
    other <- runPerspectivesWithoutCouchdb (name <> "other") do
      AA.modify \s -> s { perspectivesUser = PerspectivesUser name }
      reserveCausalStamp "visible"
    equal first.dot.actor second.dot.actor
    equal (first.dot.counter + 1) second.dot.counter
    equal [ first.dot ] second.context
    assert "Independent installations of one author need different actors" $ other.dot.actor /= first.dot.actor

  for_ [ false, true ] \rotateInstallation ->
    test ("rewinding stored counters can reuse later versions: rotate installation=" <> show rotateInstallation) $
      Binding.withFixture Binding.localPeer [] [] do
        let
          role = "visible"
          key = "def:#visible#recovery-test"
        void $ lift $ reserveCausalStamp role
        CausalRoleDoc snapshot <- lift $ getCausalRole role
        snapshotVersion <- lift $ incrementResourceVersion key
        later <- lift $ reserveCausalStamp role
        laterVersion <- lift $ incrementResourceVersion key

        -- Model the relevant restored state, not a complete installation restore.
        CausalRoleDoc current <- lift $ getCausalRole role
        lift $ saveCausalRole $ CausalRoleDoc snapshot { _rev = current._rev }
        lift $ resetResourceVersion key snapshotVersion
        when rotateInstallation do
          db <- lift causalDatabaseName
          CausalInstallationDoc installation <- lift $ getDocument_ db "installation"
          void $ lift $ addDocument_ db
            (CausalInstallationDoc installation { installation = installation.installation <> "-restored" })
            "installation"
        restored <- lift $ reserveCausalStamp role
        restoredVersion <- lift $ incrementResourceVersion key
        liftAff do
          equal laterVersion restoredVersion
          if rotateInstallation then
            assert "A new installation changes the causal actor" $ restored.dot.actor /= later.dot.actor
          else
            equal later.dot restored.dot

  test "validates actor ownership, counters and required stamps before mutation" $
    withSigningFixture true \key -> do
      prepare key
      valid <- propertyChange "local" 2 $ stamp "local" 1 []
      wrongAuthor <- propertyChange "local" 2 $ stamp "remote-old" 1 []
      zero <- propertyChange "local" 2 $ stamp "local" 0 []
      selfCovered <- propertyChange "local" 2 $ stamp "local" 1 [ dot "local" 1 ]
      let
        missing = Binding.signed
          { deltaFormatVersion: 5
          , universeEpoch: currentUniverseEpoch
          , id: "visible"
          , property: unwrap Binding.visibleProperty
          }
      liftAff do
        equal (Right unit) $ validateCausalDelta valid
        for_ [ wrongAuthor, zero, selfCovered, missing ] \invalid ->
          assert "Invalid causal metadata must be rejected" $ isLeft $ validateCausalDelta invalid
      receive [ wrongAuthor ]
      value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff $ equal [ Value "visible-value" ] value

  test "missing and unsupported transaction epochs are durably quarantined without side effects" $
    withSigningFixture true \key -> do
      prepare key
      modification <- propertyChange "local" 2 $ stamp "local" 1 []
      incoming <- packet [ modification ]
      for_ [ Nothing, Just "unsupported-epoch" ] \epoch -> do
        let legacy = TransactionForPeer (unwrap incoming) { causalEpoch = epoch }
        executeTransaction legacy
        executeTransaction legacy
      quarantined <- lift getQuarantinedTransactions
      version <- lift $ getResourceVersion History.propertyKey
      value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff do
        equal 2 (length quarantined)
        equal 1 version
        equal [ Value "visible-value" ] value
        for_ quarantined \(QuarantinedTransaction doc) -> do
          assert "Quarantine must be persistent" $ isJust doc._rev
          equal [ modification ] (unwrap doc.transaction).deltas

  test "transactions from another or no Perspectives Universe are rejected without side effects or quarantine" $
    withSigningFixture true \key -> do
      prepare key
      modification <- propertyChange "local" 2 $ stamp "local" 1 []
      incoming <- packet [ modification ]
      outcomes <- for [ Nothing, Just "another-universe" ] \epoch ->
        executeTransactionWithOutcome $ TransactionForPeer (unwrap incoming) { universeEpoch = epoch }
      quarantined <- lift getQuarantinedTransactions
      version <- lift $ getResourceVersion History.propertyKey
      value <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff do
        for_ outcomes \outcome -> assert "A foreign universe must be rejected" $ case outcome of
          Rejected reason -> contains (Pattern "outside the current Perspectives Universe") reason
          _ -> false
        equal 0 (length quarantined)
        equal 1 version
        equal [ Value "visible-value" ] value

  test "a conflicting persisted epoch is an explicit failure, not a successful receive" $
    Binding.withFixture Binding.localPeer [] [] do
      db <- lift causalDatabaseName
      void $ lift $ addDocument_ db
        (CausalInstallationDoc { _id: "installation", _rev: Nothing, epoch: "unsupported", installation: "test-installation" })
        "installation"
      incoming <- packet []
      result <- try $ executeTransaction incoming
      liftAff $ assert "Cutover persistence failures must propagate to the transport" $ isLeft result

  test "quarantine write failures propagate instead of allowing transport acknowledgement" $
    Binding.withFixture Binding.localPeer [] [] do
      void $ lift ensureCausalEpoch
      stub <- liftEffect recoveringDatabase
      db <- lift quarantineDatabaseName
      lift $ AA.modify \s -> s { databases = Object.insert db stub.database s.databases }
      incoming <- packet []
      result <- try $ executeTransaction $ TransactionForPeer (unwrap incoming) { causalEpoch = Nothing }
      liftAff $ case result of
        Left failure -> assert "Expected the actual write failure" $ contains (Pattern "Simulated write failure") (message failure)
        Right _ -> assert "Failed quarantine persistence must not look successful" false

dot :: String -> Int -> { actor :: String, counter :: Int }
dot author counter = { actor: writeJSON [ author, "causal-test-installation" ], counter }

stamp :: String -> Int -> Clock -> CausalStamp
stamp author counter context = { epoch: currentCausalEpoch, dot: dot author counter, context }

signPayload :: forall a. WriteForeign a => String -> a -> MonadPerspectivesTransaction SignedDelta
signPayload author payload = do
  SignedDelta signed <- signDelta $ writeJSON payload
  pure $ SignedDelta signed { author = PerspectivesUser author }

propertyChange :: String -> Int -> CausalStamp -> MonadPerspectivesTransaction SignedDelta
propertyChange author version causal = propertyOperation author version "SetProperty" [ "changed" ] causal

propertyOperation :: String -> Int -> String -> Array String -> CausalStamp -> MonadPerspectivesTransaction SignedDelta
propertyOperation author version deltaType values causal = signPayload author
  { deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , resourceKey: History.propertyKey
  , resourceVersion: version
  , deltaType
  , deltaFamily: "RolePropertyDelta"
  , id: "visible"
  , roleType: unwrap Binding.visibleType
  , property: unwrap Binding.visibleProperty
  , values: map Value values
  , subject: unwrap Binding.otherUserType
  , subjectKind: "ENR"
  , causal
  }

roleDeletion :: CausalStamp -> MonadPerspectivesTransaction SignedDelta
roleDeletion causal = signPayload "local"
  { deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , resourceKey: unwrap Binding.visibleId
  , resourceVersion: 2
  , deltaType: "RemoveRoleInstance"
  , deltaFamily: "UniverseRoleDelta"
  , id: takeGuid $ unwrap Binding.contextId
  , contextType: unwrap Binding.contextType
  , roleType: unwrap Binding.visibleType
  , roleInstance: "visible"
  , subject: unwrap Binding.userType
  , subjectKind: "ENR"
  , causal
  }

constructionFor :: RoleInstance -> Boolean -> String -> CausalStamp -> MonadPerspectivesTransaction SignedDelta
constructionFor role external author causal = signPayload author
  { deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , resourceKey: takeGuid $ unwrap role
  , resourceVersion: 0
  , deltaType: if external then "ConstructExternalRole" else "ConstructEmptyRole"
  , deltaFamily: "UniverseRoleDelta"
  , id: takeGuid $ if external then deconstructBuitenRol $ unwrap role else unwrap Binding.contextId
  , contextType: unwrap Binding.contextType
  , roleType: unwrap $ if external then Binding.externalType else Binding.visibleType
  , roleInstance: takeGuid $ unwrap role
  , authorizedRole: if external then Just $ unwrap Binding.userType else Nothing
  , authorizedRoleKind: if external then Just "ENR" else Nothing
  , subject: unwrap Binding.userType
  , subjectKind: "ENR"
  , causal
  }

membershipFor :: RoleInstance -> Boolean -> String -> Int -> CausalStamp -> MonadPerspectivesTransaction SignedDelta
membershipFor role external author version causal = signPayload author
  { deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , resourceKey: takeGuid $ unwrap role
  , resourceVersion: version
  , deltaType: if external then "AddExternalRole" else "AddRoleInstancesToContext"
  , deltaFamily: "ContextDelta"
  , contextInstance: takeGuid $ if external then deconstructBuitenRol $ unwrap role else unwrap Binding.contextId
  , contextType: unwrap Binding.contextType
  , roleType: unwrap $ if external then Binding.externalType else Binding.visibleType
  , roleInstance: takeGuid $ unwrap role
  , destinationContext: Nothing :: Maybe String
  , destinationContextType: Nothing :: Maybe String
  , subject: unwrap Binding.userType
  , subjectKind: "ENR"
  , causal
  }

packet :: Array SignedDelta -> MonadPerspectivesTransaction TransactionForPeer
packet deltas = do
  Transaction tr <- AA.get
  keys <- for deltas \(SignedDelta { author }) -> do
    values <- lift (Binding.localPeer ##= getProperty (EnumeratedPropertyType DEP.perspectivesUsersPublicKey))
    case head values of
      Just (Value key) -> pure $ Tuple author { key, transportKey: "unused", deltas: [] }
      Nothing -> throwError $ error "Missing signing key in causal test fixture"
  pure $ currentTransactionForPeer
    { author: PerspectivesUser "local"
    , perspectivesSystem: Binding.contextId
    , timeStamp: tr.timeStamp
    , publicKeys: EM.fromFoldable keys
    , deltas
    }

receive :: Array SignedDelta -> MonadPerspectivesTransaction Unit
receive deltas = do
  incoming <- packet deltas
  executeTransaction incoming
  phase2 false (ENR Binding.userType) unit

prepare :: String -> MonadPerspectivesTransaction Unit
prepare key = do
  History.installAuthor (PerspectivesUser "remote-old") key
  History.grantOriginalWriter
  EnumeratedRole metadata <- lift $ getEnumeratedRole Binding.userType
  let
    grant (Perspective p) = Perspective p
      { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType) (Including [ Create, CreateAndFill, Remove ])
      }
  lift $ cacheInDomeinFile Binding.userType $ EnumeratedRole metadata { perspectives = map grant metadata.perspectives }
  mySystem <- lift getMySystem
  void $ lift $ cacheEntity (ContextInstance mySystem) $ PerspectContext defaultContextRecord
    { id = ContextInstance mySystem
    , pspType = Binding.contextType
    }
  for_ [ DEP.itemsOnClipboard, DEP.recentContexts, DEP.pinnedContexts, DEP.notifications ] \role ->
    lift $ cacheInDomeinFile (EnumeratedRoleType role) $
      defaultEnumeratedRole role role RoleInContext (unwrap Binding.contextType) (ArcPosition { line: 1, column: 1 })
  creation <- signPayload "local"
    { resourceKey: unwrap Binding.visibleId
    , resourceVersion: 0
    , deltaType: "ConstructEmptyRole"
    , deltaFamily: "UniverseRoleDelta"
    , deltaFormatVersion: 5
    , universeEpoch: currentUniverseEpoch
    , subjectKind: "ENR"
    , id: ContextInstance $ takeGuid $ unwrap Binding.contextId
    , contextType: Binding.contextType
    , roleType: Binding.visibleType
    , roleInstance: RoleInstance "visible"
    , subject: unwrap Binding.userType
    }
  initial <- signPayload "local"
    { resourceKey: History.propertyKey
    , resourceVersion: 1
    , deltaType: "SetProperty"
    , deltaFamily: "RolePropertyDelta"
    , deltaFormatVersion: 5
    , universeEpoch: currentUniverseEpoch
    , subjectKind: "ENR"
    , id: RoleInstance "visible"
    , roleType: Binding.visibleType
    , property: Binding.visibleProperty
    , values: [ Value "visible-value" ]
    , subject: unwrap Binding.userType
    }
  for_ [ { key: unwrap Binding.visibleId, signed: creation }, { key: History.propertyKey, signed: initial } ] \baseline -> do
    lift $ storeDeltaFromSignedDelta baseline.signed
    records <- lift $ getDeltasForResource baseline.key
    for_ (find (\(DeltaStoreRecord r) -> r.signedDelta == baseline.signed) records) \(DeltaStoreRecord r) ->
      lift $ pruneDeltasThrough baseline.key 1 r._id
    lift $ resetResourceVersion baseline.key 1
  membership <- membershipFor Binding.visibleId false "local" 1 (stamp "local" 1 [])
  lift $ storeDeltaFromSignedDelta membership
  lift $ void $ saveEntiteit Binding.contextId
  lift $ void $ saveEntiteit Binding.visibleId

grantDeletionPermissions :: MonadPerspectivesTransaction Unit
grantDeletionPermissions = do
  EnumeratedRole metadata <- lift $ getEnumeratedRole Binding.userType
  let
    grant (Perspective p) = Perspective p
      { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType)
          (Including [ Create, Remove, RemoveContext, RemoveContextLocally ])
      }
  lift $ cacheInDomeinFile Binding.userType $
    EnumeratedRole metadata { perspectives = map grant metadata.perspectives }

removal :: UniverseRoleDeltaType -> RoleInstance -> ContextInstance -> UniverseRoleDelta
removal deltaType roleInstance id = UniverseRoleDelta
  { id
  , contextType: Binding.contextType
  , roleType:
      if deltaType == RemoveRoleInstance then Binding.visibleType
      else if deltaType == RetractRoleInstance then Binding.userType
      else Binding.externalType
  , roleInstance
  , authorizedRole: Just $ ENR Binding.userType
  , deltaType
  , subject: ENR Binding.userType
  , resourceKey: unwrap roleInstance
  , resourceVersion: 2
  }

installExitPerspectiveQueries :: MonadPerspectivesTransaction Unit
installExitPerspectiveQueries = do
  let
    source = "domain " <> Binding.model <> "\n"
      <> "  case Context\n"
      <> "    user User\n"
      <> "      perspective on Visible\n"
      <> "        only (Remove)\n"
      <> "        props (Value) verbs (Consult, SetPropertyValue)\n"
      <> "    thing Visible\n"
      <> "      property Value (String)\n"
  void $ installPerspectiveQueries source

installPerspectiveQueries :: String -> MonadPerspectivesTransaction (Array InvertedQuery)
installPerspectiveQueries source = do
  parsed <- liftAff $ runIndentParser source ARC.domain
  root <- case parsed of
    Left err -> throwError $ error $ show err
    Right value -> pure value
  Tuple result state <- liftAff $ runPhaseTwo' (traverseDomain root)
  model <- case result of
    Left err -> throwError $ error $ show err
    Right (DomeinFile value) -> pure value
  compiled <- liftAff $ runP $ phaseThree model state.postponedStateQualifiedParts state.screens
  case compiled of
    Left err -> throwError $ error $ show err
    Right (Tuple _ queries) -> do
      lift $ saveInvertedQueries queries
      pure $ map _.query queries
