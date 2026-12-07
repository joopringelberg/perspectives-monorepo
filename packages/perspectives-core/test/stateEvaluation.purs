-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.StateEvaluation where

import Prelude

import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.Trans.Class (lift)
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Foreign.Object as Object
import Perspectives.Assignment.StateCache (cacheCompiledContextState)
import Perspectives.ContextStateCompiler as ContextState
import Perspectives.CoreTypes ((###=), (##>>))
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.ObjectGetters (getFilledRoles)
import Perspectives.ModelDependencies (socialEnvironment, socialEnvironmentPersons)
import Perspectives.Persistence.Authentication (getCredentials)
import Perspectives.Persistence.Types (Credential(..))
import Perspectives.PerspectivesState (clearQueryCache, defaultRuntimeOptions)
import Perspectives.Persistent (getPerspectContext, getPerspectRol)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getState)
import Perspectives.Representation.InstanceIdentifiers (Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.State (State(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..), StateIdentifier(..))
import Perspectives.RoleStateCompiler as RoleState
import Perspectives.RunMonadPerspectivesTransaction (evaluateStates, runSterileTransaction)
import Perspectives.ScheduledAssignment (StateEvaluation(..))
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.Types.ObjectGetters (roleAspectsClosure)
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.RebootPropertyProvenance (compileModel, linkRole, newContext, newRole, snapshotDirectory, stateCondition)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest stateEvaluationSuite

stateEvaluationSuite :: TestSuite
stateEvaluationSuite = suite "State reevaluation within a transaction" do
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
