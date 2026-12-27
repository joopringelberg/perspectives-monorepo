-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.Persistence.Recovery where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Error.Class (throwError)
import Control.Monad.Reader (ask)
import Control.Monad.Trans.Class (lift)
import Control.Parallel (parallel, parTraverse, sequential)
import Data.Array (any, elem, length)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..))
import Decacheable (decache)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), bracket, delay, error, forkAff, killFiber, message, try)
import Effect.Aff.Class (liftAff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Foreign.Object (insert, keys, lookup, singleton)
import Main (backupUserDatabases, forkReferentialIntegrityFixer)
import Perspectives.Assignment.Update (addRoleInstanceToContext)
import Perspectives.ContextAndRole (defaultContextRecord, defaultRolRecord)
import Perspectives.CoreTypes (ResourceToBeStored(..))
import Perspectives.Couchdb.Revision (changeRevision, rev)
import Perspectives.Data.EncodableMap as EM
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.CreateRole (constructEmptyRole)
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Parsing.Arc.PhaseThree (trueCondition)
import Perspectives.Persistence.API (addDocument, addDocumentImpl, databaseInfo, deleteDatabase, getDocument, getDocumentWithConflictsImpl, withDatabase, withDatabaseConnector, withForce)
import Perspectives.Persistence.DeltaStore (getDeltasForResource, storeDeltaFromSignedDelta)
import Perspectives.Persistence.RunEffectAff (runEffectFnAff3)
import Perspectives.Persistence.Types (PouchdbDatabase, runMonadPouchdb, withoutResourceRepair)
import Perspectives.Persistent (entitiesDatabaseName, forceSaveRole, getPerspectContext, getPerspectRol, removeEntiteit, saveEntiteit_, saveMarkedPublicResources, saveMarkedResources, saveMarkedResourcesStrict)
import Perspectives.PerspectivesState (getMissingResource)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), RoleInContext(..))
import Perspectives.ReferentialIntegrity (fixReferences)
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity, tryReadEntiteitFromCache)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getEnumeratedRole)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..))
import Perspectives.Representation.Perspective (Perspective(..), StateSpec(..))
import Perspectives.Representation.State (StateFulObject(..), constructState)
import Perspectives.Representation.Verbs (RoleVerb(..), RoleVerbList(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedRoleType(..), RoleType(..), StateIdentifier(..))
import Perspectives.RunMonadPerspectivesTransaction (computeStateEvaluations, runMonadPerspectivesTransaction')
import Perspectives.RunPerspectives (runPerspectivesWithState, runPerspectivesWithoutCouchdb)
import Perspectives.ScheduledAssignment (StateEvaluation(..))
import Perspectives.Sync.InvertedQueryResult (InvertedQueryResult(..))
import Perspectives.Sync.Transaction (Transaction(..))
import Perspectives.StrippedDelta (stripResourceSchemes)
import Perspectives.Sync.VersionedDelta (signVersionedDelta)
import Perspectives.TypesForDeltas (ContextDelta(..), ContextDeltaType(..), UniverseRoleDelta(..), UniverseRoleDeltaType(..))
import Simple.JSON (read, write)
import Test.BindingReplacement as Binding
import Test.VerificationBundles as Verification
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

foreign import recoveringDatabase :: Effect { database :: PouchdbDatabase, allowWrites :: Effect Unit }

foreign import rejectingBackupServer
  :: EffectFnAff
       { url :: String
       , paths :: Effect (Array String)
       , close :: EffectFnAff Unit
       }

foreign import remoteDatabase
  :: EffectFnAff
       { url :: String
       , counts :: Effect { checks :: Int, creates :: Int, reads :: Int, writes :: Int }
       , removeDatabase :: Effect Unit
       , close :: EffectFnAff Unit
       }

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Persistence recovery" do
  test "automatic remote copy includes runtime and synchronisation databases" $
    runPerspectivesWithoutCouchdb "backup-coverage" do
      let
        prefix = "backup-coveragemacbook"
        targetPrefix = "backup_"
        suffixes =
          [ "_models"
          , "_entities"
          , "_invertedqueries"
          , "_post"
          , "_resourceversions"
          , "_deltastore"
          , "_pendingtransactions"
          , "_peerdelivery"
          , "_causal"
          , "_quarantinedtransactions"
          ]
      for_ suffixes \suffix ->
        void $ addDocument (prefix <> suffix) role "manifest"
      backupUserDatabases targetPrefix
      for_ suffixes \suffix -> do
        copied <- getDocument (targetPrefix <> prefix <> suffix) "manifest"
        liftAff $ equal roleId (unwrap (copied :: PerspectRol)).id
      for_ suffixes \suffix -> do
        deleteDatabase (prefix <> suffix)
        deleteDatabase (targetPrefix <> prefix <> suffix)

  test "automatic copy attempts all databases and reports failed targets" $
    bracket (fromEffectFnAff rejectingBackupServer) (\server -> fromEffectFnAff server.close) \server ->
      runPerspectivesWithoutCouchdb "backup-target-failure" do
        outcome <- try $ backupUserDatabases server.url
        paths <- liftEffect server.paths
        liftAff do
          assert "A failed database copy must fail the overall pass" case outcome of
            Left _ -> true
            Right _ -> false
          for_ [ "_models", "_entities", "_invertedqueries", "_post", "_resourceversions", "_deltastore", "_pendingtransactions", "_peerdelivery", "_causal", "_quarantinedtransactions" ] \suffix ->
            assert ("Backup should attempt " <> suffix) $ any (contains $ Pattern suffix) paths

  for_ [ "persisted", "pending", "new", "absent" ] \mode ->
    test ("repeated publication cache invalidation makes no HTTP requests: " <> mode) $
      bracket (fromEffectFnAff remoteDatabase) (\server -> fromEffectFnAff server.close) \server ->
        runPerspectivesWithoutCouchdb ("publication-decache-" <> mode) do
          let
            database = server.url <> "regression/"
            contextId = ContextInstance $ "pub:" <> publicDatabase <> "#context"
            roleId = RoleInstance $ "pub:" <> publicDatabase <> "#role"
            context = PerspectContext defaultContextRecord { _id = "context", id = contextId }
            role = PerspectRol defaultRolRecord { _id = "role", id = roleId, context = contextId }
          withDatabaseConnector database \db ->
            modify \s -> s { databases = insert publicDatabase db s.databases }
          when (mode == "persisted" || mode == "pending") do
            void $ saveEntiteit_ contextId context
            void $ saveEntiteit_ roleId role
            saveMarkedResources
          when (mode == "pending") do
            void $ saveEntiteit_ contextId context
            void $ saveEntiteit_ roleId role
          when (mode == "new") do
            void $ cacheEntity contextId context
            void $ cacheEntity roleId role
          before <- liftEffect server.counts
          for_ [ 1, 2, 3, 4, 5 ] \_ -> do
            decache contextId
            decache roleId
          after <- liftEffect server.counts
          cachedContext <- tryReadEntiteitFromCache contextId
          cachedRole <- tryReadEntiteitFromCache roleId
          pending <- gets _.entitiesToBeStored
          liftAff do
            equal before after
            equal (mode == "pending" || mode == "new") (isJust cachedContext)
            equal (mode == "pending" || mode == "new") (isJust cachedRole)
            equal (mode == "pending") $ elem (Ctxt contextId) pending
            equal (mode == "pending") $ elem (Rle roleId) pending

  test "publication refetches peer-updated contexts and roles only when next accessed" $
    bracket (fromEffectFnAff remoteDatabase) (\server -> fromEffectFnAff server.close) \server ->
      runPerspectivesWithoutCouchdb "publication-decache-refresh" do
        let
          database = server.url <> "regression/"
          contextId = ContextInstance $ "pub:" <> publicDatabase <> "#context"
          roleId = RoleInstance $ "pub:" <> publicDatabase <> "#role"
          context = PerspectContext defaultContextRecord { _id = "context", id = contextId }
          role = PerspectRol defaultRolRecord { _id = "role", id = roleId, context = contextId }
        withDatabaseConnector database \db ->
          modify \s -> s { databases = insert publicDatabase db s.databases }
        void $ saveEntiteit_ contextId context
        void $ saveEntiteit_ roleId role
        saveMarkedResources
        PerspectContext storedContext <- getPerspectContext contextId
        PerspectRol storedRole <- getPerspectRol roleId
        contextRevision <- addDocument database (PerspectContext storedContext { displayName = "Changed by peer" }) "context"
        roleRevision <- addDocument database (PerspectRol storedRole { occurrence = 42 }) "role"
        before <- liftEffect server.counts
        decache contextId
        decache roleId
        afterInvalidation <- liftEffect server.counts
        freshContext <- getPerspectContext contextId
        freshRole <- getPerspectRol roleId
        _ <- getPerspectContext contextId
        _ <- getPerspectRol roleId
        afterReads <- liftEffect server.counts
        liftAff do
          equal before afterInvalidation
          equal (before.reads + 2) afterReads.reads
          equal contextRevision (rev freshContext)
          equal roleRevision (rev freshRole)
          equal "Changed by peer" (unwrap freshContext).displayName
          equal 42 (unwrap freshRole).occurrence

  for_ [ false, true ] \prefixed -> do
    test ("checks remote existence once across concurrent opens, reads and writes: prefixed=" <> show prefixed) $
      bracket (fromEffectFnAff remoteDatabase) (\server -> fromEffectFnAff server.close) \server ->
        runMonadPouchdb "test" "test" (PerspectivesUser "test") "test" (if prefixed then Just server.url else Nothing) do
          let database = if prefixed then "regression" else server.url <> "regression/"
          withDatabaseConnector database (const $ pure unit)
          void $ parTraverse (\_ -> withDatabase database $ const $ pure unit) [ 1, 2, 3 ]
          first <- addDocument database role "manifest"
          readBack <- getDocument database "manifest"
          second <- addDocument database (changeRevision first role) "manifest"
          saved <- getDocument database "manifest"
          counts <- liftEffect server.counts
          liftAff do
            equal first (rev (readBack :: PerspectRol))
            equal (Just "2-saved") second
            equal second (rev (saved :: PerspectRol))
            equal { checks: 1, creates: 0, reads: 2, writes: 2 } counts
          info <- databaseInfo database
          afterInfo <- liftEffect server.counts
          liftAff do
            equal 1 info.doc_count
            equal 2 afterInfo.checks

    test ("recreates a deleted remote database and clears stale revisions: prefixed=" <> show prefixed) $
      bracket (fromEffectFnAff remoteDatabase) (\server -> fromEffectFnAff server.close) \server ->
        runMonadPouchdb "test" "test" (PerspectivesUser "test") "test" (if prefixed then Just server.url else Nothing) do
          let database = if prefixed then "regression" else server.url <> "regression/"
          first <- addDocument database role "manifest"
          liftEffect server.removeDatabase
          recreated <- addDocument database (changeRevision first role) "manifest"
          saved <- getDocument database "manifest"
          counts <- liftEffect server.counts
          liftAff do
            equal (Just "1-saved") recreated
            equal recreated (rev (saved :: PerspectRol))
            equal roleId (unwrap saved).id
            equal 1 counts.creates
            equal 3 counts.writes

  for_ [ false, true ] \unlinked ->
    test ("replaying persisted public membership produces no PUTs: unlinked=" <> show unlinked) $
      bracket (fromEffectFnAff remoteDatabase) (\server -> fromEffectFnAff server.close) \server ->
        Verification.withSigningFixture true \_ -> do
          let
            publicContextId = ContextInstance $ "pub:" <> publicDatabase <> "#context"
            publicRoleId = RoleInstance $ "pub:" <> publicDatabase <> "#role"
          lift do
            withDatabaseConnector (server.url <> "regression/") \db ->
              modify \s -> s { databases = insert publicDatabase db s.databases }
            EnumeratedRole roleType <- getEnumeratedRole Binding.visibleType
            void $ cacheInDomeinFile Binding.visibleType $ EnumeratedRole roleType { unlinked = unlinked }
            PerspectContext context <- getPerspectContext Binding.contextId
            PerspectRol role <- getPerspectRol Binding.visibleId
            void $ saveEntiteit_ publicContextId $ PerspectContext context
              { id = publicContextId
              , _id = "context"
              , rolInContext = singleton (unwrap Binding.visibleType) (if unlinked then [] else [ publicRoleId ])
              }
            void $ saveEntiteit_ publicRoleId $ PerspectRol role
              { id = publicRoleId, _id = "role", context = publicContextId, isMe = false }
            saveMarkedPublicResources
          modify \(Transaction transaction) -> Transaction transaction { isExecutingIncomingDeltas = true }
          before <- lift $ liftEffect server.counts
          for_ [ 1, 2, 3 ] \_ -> do
            addRoleInstanceToContext publicContextId Binding.visibleType $
              Tuple publicRoleId (Just $ Binding.signed $ unwrap $ Binding.membershipDelta Binding.visibleId)
            lift saveMarkedPublicResources
          after <- lift $ liftEffect server.counts
          pending <- lift $ gets _.entitiesToBeStored
          liftAff do
            equal 2 before.writes
            equal before.writes after.writes
            assert "Unchanged membership must not queue a context save" $ not $ elem (Ctxt publicContextId) pending
            assert "Unchanged membership must not queue a role save" $ not $ elem (Rle publicRoleId) pending
          changed <- lift do
            PerspectRol current <- getPerspectRol publicRoleId
            saveEntiteit_ publicRoleId $ PerspectRol current { occurrence = current.occurrence + 1 }
          addRoleInstanceToContext publicContextId Binding.visibleType $
            Tuple publicRoleId (Just $ Binding.signed $ unwrap $ Binding.membershipDelta Binding.visibleId)
          stillPending <- lift $ gets _.entitiesToBeStored
          liftAff $ assert "Membership replay must preserve a pending role change" $ elem (Rle publicRoleId) stillPending
          lift saveMarkedPublicResources
          saved <- lift $ getDocument publicDatabase "role"
          afterChange <- lift $ liftEffect server.counts
          liftAff do
            equal (before.writes + 1) afterChange.writes
            equal (unwrap changed).occurrence (unwrap (saved :: PerspectRol)).occurrence

  for_
    [ { unlinked: false, existingMembership: false }
    , { unlinked: true, existingMembership: false }
    , { unlinked: false, existingMembership: true }
    ]
    \{ unlinked, existingMembership } ->
      test ("persists a new role without rewriting unchanged public membership: unlinked=" <> show unlinked <> ", existing=" <> show existingMembership) $
        Verification.withSigningFixture true \_ -> do
          let
            publicContextId = ContextInstance "pub:cw_membership_regression#service"
            newRoleId = RoleInstance "def:#new-membership"
          original <- lift do
            EnumeratedRole roleType <- getEnumeratedRole Binding.visibleType
            void $ cacheInDomeinFile Binding.visibleType $ EnumeratedRole roleType { unlinked = unlinked }
            PerspectContext context <- getPerspectContext Binding.contextId
            let
              publicContext = PerspectContext context
                { id = publicContextId
                , _id = "service"
                , rolInContext =
                    if existingMembership then singleton (unwrap Binding.visibleType) [ newRoleId ]
                    else context.rolInContext
                }
            void $ cacheEntity publicContextId publicContext
            pure publicContext
          void $ constructEmptyRole publicContextId Binding.visibleType 0 newRoleId
          lift $ modify \state -> state { entitiesToBeStored = [] }
          addRoleInstanceToContext publicContextId Binding.visibleType (Tuple newRoleId Nothing)
          pending <- lift $ gets _.entitiesToBeStored
          actual <- lift $ getPerspectContext publicContextId
          history <- lift $ getDeltasForResource (unwrap newRoleId)
          liftAff do
            equal (not unlinked && not existingMembership) $ elem (Ctxt publicContextId) pending
            equal (if existingMembership then 1 else 2) $ length history
            equal (not unlinked) $ elem newRoleId
              $ fromMaybe []
              $ lookup (unwrap Binding.visibleType) (unwrap actual).rolInContext
            assert "A newly constructed role must be scheduled for persistence" $ elem (Rle newRoleId) pending
            if unlinked then do
              equal (unwrap original).rolInContext (unwrap actual).rolInContext
              equal (unwrap original).me (unwrap actual).me
              assert "The unlinked role must still be scheduled for persistence" $ elem (Rle newRoleId) pending
            else pure unit

  test "restores a role from retained construction history and emits its navigation warning" $ withinRepairTimeout $
    Verification.withSigningFixture true \_ -> do
      let
        restoredId = RoleInstance "def:#repair-probe"
        rootStateId = StateIdentifier $ unwrap Binding.userType
        rootState = constructState rootStateId "User"
          (Q $ trueCondition $ RDOM $ UET $ RoleInContext { context: Binding.contextType, role: Binding.userType })
          (Srole Binding.userType)
          []
        grantCreation (Perspective perspective) =
          if perspective.roleTypes == [ ENR Binding.userType ] then Perspective perspective
            { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType) (Including [ Create ]) }
          else Perspective perspective
      construction <- signVersionedDelta $ stripResourceSchemes $ UniverseRoleDelta
        { id: Binding.contextId
        , contextType: Binding.contextType
        , roleInstance: restoredId
        , roleType: Binding.userType
        , authorizedRole: Nothing
        , deltaType: ConstructEmptyRole
        , subject: ENR Binding.userType
        , resourceKey: unwrap restoredId
        , resourceVersion: 0
        }
      membership <- signVersionedDelta $ stripResourceSchemes $ ContextDelta
        { contextInstance: Binding.contextId
        , contextType: Binding.contextType
        , roleType: Binding.userType
        , roleInstance: restoredId
        , destinationContext: Nothing
        , destinationContextType: Nothing
        , deltaType: AddRoleInstancesToContext
        , subject: ENR Binding.userType
        , resourceKey: unwrap restoredId
        , resourceVersion: 1
        }
      lift do
        EnumeratedRole subject <- getEnumeratedRole Binding.userType
        void $ cacheInDomeinFile Binding.userType $ EnumeratedRole subject { perspectives = grantCreation <$> subject.perspectives }
        void $ cacheInDomeinFile rootStateId rootState
        for_ [ construction, membership ] storeDeltaFromSignedDelta
      restored <- lift $ fixReferences (Rle restoredId)
      PerspectRol role <- lift $ getPerspectRol restoredId
      warnings <- lift $ gets _.warnings
      liftAff do
        equal true restored
        equal Binding.contextId role.context
        equal Binding.userType role.pspType
        assert "Successful restoration must retain its navigation notification" $
          any (\warning -> warning.message == "RestoredMissingResource" && warning.externalRoleId == unwrap Binding.externalId) warnings

  test "retains roles in a context whose construction has not arrived" $ withinRepairTimeout do
    runPerspectivesWithoutCouchdb "incomplete-context-recovery" do
      let
        missingContext = ContextInstance "def:#not-yet-received"
        orphanId = RoleInstance "def:#waiting-for-context"
        orphan = PerspectRol defaultRolRecord
          { _id = "waiting-for-context", id = orphanId, context = missingContext, binding = Just roleId }
      void $ saveEntiteit_ orphanId orphan
      saveMarkedResources
      restored <- fixReferences (Ctxt missingContext)
      retained <- getPerspectRol orphanId
      liftAff do
        equal false restored
        equal orphan retained
      void $ saveEntiteit_ missingContext $
        PerspectContext defaultContextRecord { _id = "not-yet-received", id = missingContext }
      saveMarkedResources
      retainedAfterDelivery <- getPerspectRol orphanId
      liftAff $ equal orphan retainedAfterDelivery

  test "retains memberships and bindings to a role whose construction has not arrived" $ withinRepairTimeout do
    runPerspectivesWithoutCouchdb "incomplete-role-recovery" do
      let
        contextId = ContextInstance "def:#waiting-context"
        missingRole = RoleInstance "def:#not-yet-received"
        context = PerspectContext defaultContextRecord
          { _id = "waiting-context", id = contextId, rolInContext = singleton "model://test#Role" [ missingRole ] }
        referringRole = PerspectRol defaultRolRecord { _id = "manifest", id = roleId, context = contextId, binding = Just missingRole }
      void $ saveEntiteit_ contextId context
      void $ saveEntiteit_ roleId referringRole
      saveMarkedResources
      restored <- fixReferences (Rle missingRole)
      retainedContext <- getPerspectContext contextId
      retainedRole <- getPerspectRol roleId
      liftAff do
        equal false restored
        equal context retainedContext
        equal referringRole retainedRole

  test "routes concurrent missing-resource requests to their own replies" $ withinRepairTimeout do
    runPerspectivesWithoutCouchdb "concurrent-resource-recovery" do
      state <- ask
      requests <- getMissingResource
      liftAff $ bracket
        (forkAff $ forkReferentialIntegrityFixer requests)
        (killFiber $ error "Integrity-fixer regression test finished")
        \_ -> flip runPerspectivesWithState state do
          let missing = [ ContextInstance "def:#missing-one", ContextInstance "def:#missing-two" ]
          outcomes <- parTraverse
            (\context -> try (getPerspectContext context) <#> \result -> { context, result })
            missing
          liftAff $ for_ outcomes \{ context, result } -> case result of
            Right _ -> assert "Missing resources must not be reported as restored" false
            Left failure -> do
              assert "Each caller must receive its own resource identifier" $ contains (Pattern $ unwrap context) (message failure)
              assert "Unavailable evidence must not be reported as deletion" $ contains (Pattern "references are retained") (message failure)

  test "awaits missing-resource repair inside an owning transaction without deadlock" $ withinRepairTimeout do
    runPerspectivesWithoutCouchdb "transactional-resource-recovery" do
      state <- ask
      requests <- getMissingResource
      liftAff $ bracket
        (forkAff $ forkReferentialIntegrityFixer requests)
        (killFiber $ error "Transactional integrity-fixer regression test finished")
        \_ -> flip runPerspectivesWithState state do
          result <- runMonadPerspectivesTransaction' true (ENR $ EnumeratedRoleType sysUser)
            $ lift
            $ try
            $ getPerspectContext
            $ ContextInstance "def:#missing-inside-transaction"
          liftAff $ case result of
            Right _ -> assert "Missing construction must not be reported as restored" false
            Left failure -> assert "The request must report unavailability rather than wait behind its parent" $
              contains (Pattern "references are retained") (message failure)

  test "fails nested restoration lookups without waiting for another repair request" $ withinRepairTimeout do
    runPerspectivesWithoutCouchdb "nested-resource-recovery" do
      result <- try $ withoutResourceRepair $ getPerspectContext (ContextInstance "def:#missing-during-restoration")
      liftAff $ case result of
        Right _ -> assert "Missing construction must not be reported as restored" false
        Left failure -> assert "Nested lookups must fail explicitly instead of calling the fixer" $
          contains (Pattern "unavailable during restoration") (message failure)

  test "updates stale revisions without creating conflict branches" do
    runMonadPouchdb "test" "test" (PerspectivesUser "test") "test" Nothing do
      let database = "persistence_conflict_regression"
      first <- addDocument database role "manifest"
      second <- addDocument database (changeRevision first role) "manifest"
      third <- addDocument database (changeRevision first role) "manifest"
      liftAff $ assert "A stale write should advance the winning revision" (third /= second)
      withDatabase database \db -> do
        raw <- liftAff $ fromEffectFnAff $ runEffectFnAff3 getDocumentWithConflictsImpl db "manifest" true
        case read raw of
          Left e -> liftAff $ assert (show e) false
          Right (doc :: { _conflicts :: Maybe (Array String) }) ->
            liftAff $ equal [] (fromMaybe [] doc._conflicts)
      deleteDatabase database

  test "removes existing losing branches while updating the winning revision" do
    runMonadPouchdb "test" "test" (PerspectivesUser "test") "test" Nothing do
      let database = "persistence_existing_conflict_regression"
      first <- addDocument database role "manifest"
      void $ addDocument database (changeRevision first role) "manifest"
      withDatabase database \db -> do
        void $ liftAff $ fromEffectFnAff $ runEffectFnAff3 addDocumentImpl db (write $ changeRevision first role) withForce
        before <- liftAff $ fromEffectFnAff $ runEffectFnAff3 getDocumentWithConflictsImpl db "manifest" true
        case read before of
          Left e -> liftAff $ assert (show e) false
          Right (doc :: { _conflicts :: Maybe (Array String) }) ->
            liftAff $ assert "The fixture should contain a losing branch" (fromMaybe [] doc._conflicts /= [])
      void $ addDocument database (changeRevision first role) "manifest"
      withDatabase database \db -> do
        after <- liftAff $ fromEffectFnAff $ runEffectFnAff3 getDocumentWithConflictsImpl db "manifest" true
        case read after of
          Left e -> liftAff $ assert (show e) false
          Right (doc :: { _conflicts :: Maybe (Array String) }) ->
            liftAff $ equal [] (fromMaybe [] doc._conflicts)
      deleteDatabase database

  test "clears a stale revision when the document has not been persisted" do
    runMonadPouchdb "test" "test" (PerspectivesUser "test") "test" Nothing do
      let database = "persistence_missing_revision_regression"
      revision <- addDocument database (changeRevision (Just "9-stale") role) "manifest"
      liftAff $ assert "The document should be stored" (revision /= Nothing)
      deleteDatabase database

  test "retains failed saves and persists them on the next successful pass" do
    runPerspectivesWithoutCouchdb "persistence-recovery" do
      stub <- liftEffect recoveringDatabase
      database <- entitiesDatabaseName
      modify \s -> s { databases = insert database stub.database s.databases }
      void $ saveEntiteit_ roleId role
      saveMarkedResources
      pending <- gets _.entitiesToBeStored
      liftAff $ assert "A failed save must remain queued" (elem (Rle roleId) pending)
      forced <- try $ forceSaveRole roleId
      liftAff $ assert "A forced save must propagate its failure" case forced of
        Left _ -> true
        Right _ -> false
      liftEffect stub.allowWrites
      saveMarkedResources
      pendingAfterRetry <- gets _.entitiesToBeStored
      liftAff $ assert "A successful retry should clear the queue" (not $ elem (Rle roleId) pendingAfterRetry)
      saved <- getPerspectRol roleId
      liftAff $ equal (Just "1-saved") (rev saved)

  test "aborts a backup before copying when a marked resource cannot be saved" $
    runPerspectivesWithoutCouchdb "backup-flush-failure" do
      stub <- liftEffect recoveringDatabase
      database <- entitiesDatabaseName
      modify \s -> s { databases = insert database stub.database s.databases }
      void $ saveEntiteit_ roleId role
      before <- gets (keys <<< _.databases)
      result <- try $ backupUserDatabases "backup_"
      pending <- gets _.entitiesToBeStored
      after <- gets (keys <<< _.databases)
      liftAff do
        assert "A failed flush must fail the backup" case result of
          Left _ -> true
          Right _ -> false
        assert "The failed resource must remain queued" $ elem (Rle roleId) pending
        equal before after
      liftEffect stub.allowWrites
      saveMarkedResourcesStrict
      remaining <- gets _.entitiesToBeStored
      liftAff $ assert "A successful strict retry clears the resource" $ not $ elem (Rle roleId) remaining

  test "a strict flush reports a marked resource missing from the cache" $
    runPerspectivesWithoutCouchdb "strict-flush-missing" do
      modify \s -> s { entitiesToBeStored = [ Rle roleId ] }
      result <- try saveMarkedResourcesStrict
      remaining <- gets _.entitiesToBeStored
      liftAff do
        assert "A missing cached resource must fail the flush" case result of
          Left _ -> true
          Right _ -> false
        assert "The missing resource must remain queued" $ elem (Rle roleId) remaining

  test "evicts previously persisted public contexts when their remote document is missing" do
    runPerspectivesWithoutCouchdb "publication-cache-recovery" do
      withDatabase "publication_cache_regression" \db ->
        modify \s -> s { databases = insert publicDatabase db s.databases }
      void $ cacheEntity publicContextId (changeRevision (Just "1-before-cleanup") publicContext)
      decache publicContextId
      cached <- tryReadEntiteitFromCache publicContextId
      liftAff $ assert "An old public context must not suppress its recreation" (isNothing cached)
      deleteDatabase "publication_cache_regression"

  test "preserves pending public contexts even when their remote document is missing" do
    runPerspectivesWithoutCouchdb "publication-pending-recovery" do
      withDatabase "publication_pending_regression" \db ->
        modify \s -> s { databases = insert publicDatabase db s.databases }
      void $ saveEntiteit_ publicContextId (changeRevision (Just "1-before-cleanup") publicContext)
      decache publicContextId
      cached <- tryReadEntiteitFromCache publicContextId
      pending <- gets _.entitiesToBeStored
      liftAff $ assert "Pending changes must remain cached" (isJust cached)
      liftAff $ assert "Pending changes must remain queued" (elem (Ctxt publicContextId) pending)
      deleteDatabase "publication_pending_regression"

  test "preserves new unpersisted public contexts awaiting their creation deltas" do
    runPerspectivesWithoutCouchdb "publication-new-recovery" do
      withDatabase "publication_new_regression" \db ->
        modify \s -> s { databases = insert publicDatabase db s.databases }
      void $ cacheEntity publicContextId publicContext
      decache publicContextId
      cached <- tryReadEntiteitFromCache publicContextId
      liftAff $ assert "A new unpersisted context must remain cached" (isJust cached)
      deleteDatabase "publication_new_regression"

  test "state evaluation excludes physically deleted subjects without invoking repair" do
    result <- sequential $ parallel (delay (Milliseconds 2000.0) *> pure Nothing) <|> parallel
      ( Just <$> runPerspectivesWithoutCouchdb "deleted-state-subjects" do
          let
            stateId = StateIdentifier "model://test#State"
            survivingContextId = ContextInstance "def:#surviving-context"
            deletedContextId = ContextInstance "def:#deleted-context"
            survivingRoleId = RoleInstance "def:#surviving-role"
            deletedRoleId = RoleInstance "def:#deleted-role"
            contextRecord = defaultContextRecord
              { states = [ stateId ]
              , preferredUserRoleType = Just (ENR $ EnumeratedRoleType "model://test#User")
              }
            roleRecord = defaultRolRecord { states = [ stateId ], context = survivingContextId }
          void $ saveEntiteit_ survivingContextId (PerspectContext contextRecord { _id = "surviving-context", id = survivingContextId })
          void $ saveEntiteit_ deletedContextId (PerspectContext contextRecord { _id = "deleted-context", id = deletedContextId })
          void $ saveEntiteit_ survivingRoleId (PerspectRol roleRecord { _id = "surviving-role", id = survivingRoleId })
          void $ saveEntiteit_ deletedRoleId (PerspectRol roleRecord { _id = "deleted-role", id = deletedRoleId })
          saveMarkedResources
          void $ removeEntiteit deletedRoleId
          void $ removeEntiteit deletedContextId
          contextEvaluations <- computeStateEvaluations (ContextStateQuery stateId [ deletedContextId, survivingContextId ])
          roleEvaluations <- computeStateEvaluations (RoleStateQuery stateId [ deletedRoleId, survivingRoleId ])
          liftAff do
            equal [ ContextStateEvaluation stateId survivingContextId ] contextEvaluations
            equal [ RoleStateEvaluation stateId survivingRoleId ] roleEvaluations
          database <- entitiesDatabaseName
          deleteDatabase database
      )
    assert "Deleted subjects must not block waiting for the absent integrity fixer" (isJust result)

  where
  publicDatabase = "https://publication.invalid/cw_publication_regression/"
  publicContextId = ContextInstance "pub:https://publication.invalid/cw_publication_regression/#publication@2.0"
  publicContext = PerspectContext defaultContextRecord { _id = "publication@2.0", id = publicContextId }
  roleId = RoleInstance "def:#manifest"
  role = PerspectRol defaultRolRecord { _id = "manifest", id = roleId }

withinRepairTimeout :: Aff Unit -> Aff Unit
withinRepairTimeout action = do
  result <- sequential $
    parallel (delay (Milliseconds 3000.0) *> pure Nothing) <|> parallel (Just <$> try action)
  case result of
    Nothing -> assert "Resource restoration must finish without recursive repair or crossed replies" false
    Just (Left failure) -> throwError failure
    Just (Right _) -> pure unit
