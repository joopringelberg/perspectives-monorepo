-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.TransactionOwnership where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Reader (ask, lift)
import Control.Parallel (parallel, sequential)
import Data.Array (filter, length)
import Data.Either (Either(..), isLeft)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, error, forkAff, joinFiber, killFiber, supervise, throwError, try)
import Effect.Aff.AVar (empty, put, take, tryRead)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Effect.Ref as Ref
import Perspectives.CoreTypes (IndexedResource(..), JustInTimeModelLoad(..), MonadPerspectives, MonadPerspectivesTransaction, RepeatingTransaction(..), appendPendingSettled, popPendingSettledFrame, runMonadPerspectives, (##=), (##>))
import Perspectives.DomeinCache (requestModelLoad)
import Perspectives.Instances.ObjectGetters (binding, getEnumeratedRoleInstances, getProperty)
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (getMySystem)
import Perspectives.Persistent (saveMarkedResources)
import Perspectives.PerspectivesState (addBinding, defaultRuntimeOptions, getModelToLoad, lookupVariableBinding, transactionFlag, transactionLevel)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (runEmbeddedIfNecessary, runEmbeddedIfNecessaryAwaitingSettlement, runMonadPerspectivesTransaction')
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sync.Transaction (Transaction(..))
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest do
  ownershipSuite
  indexingSuite

actor :: RoleType
actor = ENR $ EnumeratedRoleType DEP.sysUser

ownershipSuite :: TestSuite
ownershipSuite = suite "Transaction ownership" do
  for_ [ true, false ] \share ->
    test ("independent work waits, then completes without a rescue transaction; sharing=" <> show share) $ withinTimeout $
      runMemory do
        state <- ask
        liftAff do
          entered <- empty
          release <- empty
          attempted <- empty
          childEntered <- empty
          owner <- forkAff $ runMonadPerspectives
            (runMonadPerspectivesTransaction' true actor $ liftAff $ put unit entered *> take release)
            state
          take entered
          child <- forkAff do
            put unit attempted
            runMonadPerspectives
              (runEmbeddedIfNecessary share actor $ liftAff $ put unit childEntered)
              state
          take attempted
          delay $ Milliseconds 0.0
          tryRead childEntered >>= equal Nothing
          put unit release
          joinFiber owner
          joinFiber child
          tryRead childEntered >>= equal (Just unit)

  test "nested transactions and awaited continuations never release their parent's flag" $ withinTimeout $
    runMemory do
      flag <- transactionFlag
      for_ [ true, false ] \share ->
        runMonadPerspectivesTransaction' true actor do
          lift $ runEmbeddedIfNecessaryAwaitingSettlement share actor do
            liftAff $ tryRead flag >>= equal Nothing
            level <- lift transactionLevel
            liftAff $ equal "  " level
            stack <- lift $ gets _.pendingSettledTransactions
            liftEffect $ appendPendingSettled stack $ settled "nested" do
              liftAff $ tryRead flag >>= equal Nothing
          liftAff $ tryRead flag >>= equal Nothing
          level <- lift transactionLevel
          liftAff $ equal "" level

  test "a failed child discards its continuations without discarding the parent's frame" $ withinTimeout $
    runMemory do
      stack <- gets _.pendingSettledTransactions
      timing <- gets _.transactionWithTiming
      runMonadPerspectivesTransaction' true actor do
        liftEffect $ appendPendingSettled stack $ settled "parent" $ pure unit
        failure <- lift $ try $ runEmbeddedIfNecessary true actor do
          liftEffect $ appendPendingSettled stack $ settled "child" $ pure unit
          throwError $ error "expected child failure"
        liftAff $ assert "The child failure must propagate" $ isLeft failure
      entry <- liftAff $ take timing
      case entry of
        SettledTransaction { instanceId } -> liftAff $ equal "parent" instanceId
        _ -> liftAff $ assert "Expected the parent's settled continuation" false
      remaining <- liftEffect $ popPendingSettledFrame stack
      liftAff $ equal 0 $ length remaining

  test "cancelling active nested work releases ownership and discards its frames" $ withinTimeout $
    runMemory do
      state <- ask
      flag <- transactionFlag
      stack <- gets _.pendingSettledTransactions
      liftAff do
        entered <- empty
        never <- empty
        owner <- forkAff $ runMonadPerspectives
          ( runMonadPerspectivesTransaction' true actor do
              lift $ runEmbeddedIfNecessary false actor do
                liftEffect $ appendPendingSettled stack $ settled "cancelled" $ pure unit
                liftAff $ put unit entered *> take never
          )
          state
        take entered
        killFiber (error "cancel owner") owner
        tryRead flag >>= equal (Just true)
      pending <- liftEffect $ popPendingSettledFrame stack
      liftAff $ equal 0 $ length pending
      runMonadPerspectivesTransaction' true actor $ pure unit

  test "cancelling a waiter does not release or strand the active owner's flag" $ withinTimeout $
    runMemory do
      state <- ask
      flag <- transactionFlag
      liftAff do
        entered <- empty
        release <- empty
        attempted <- empty
        owner <- forkAff $ runMonadPerspectives
          (runMonadPerspectivesTransaction' true actor $ liftAff $ put unit entered *> take release)
          state
        take entered
        waiter <- forkAff do
          put unit attempted
          runMonadPerspectives (runEmbeddedIfNecessary true actor $ pure unit) state
        take attempted
        delay $ Milliseconds 0.0
        killFiber (error "cancel waiter") waiter
        tryRead flag >>= equal Nothing
        put unit release
        joinFiber owner
      runMonadPerspectivesTransaction' true actor $ pure unit

  test "awaited JIT requests retain ownership, allow nested requests and isolate variable bindings" $ withinTimeout $
    runMemory do
      requests <- getModelToLoad
      flag <- transactionFlag
      state <- ask
      seen <- liftEffect $ Ref.new []
      liftAff $ void $ forkAff $ for_ [ 1, 2 ] \_ -> do
        request <- take requests
        case request of
          LoadModel model reply -> put
            ( runEmbeddedIfNecessary false actor do
                liftAff $ tryRead flag >>= equal Nothing
                lift $ addBinding "loader" [ "private" ]
                liftEffect $ Ref.modify_ (_ <> [ model ]) seen
                when (model == ModelUri "model://test#Outer")
                  $ lift
                  $ requestModelLoad
                  $ ModelUri "model://test#Inner"
            )
            reply
          Stop -> throwError $ error "Unexpected loader stop"
      runMonadPerspectivesTransaction' true actor
        $ lift
        $ requestModelLoad
        $ ModelUri "model://test#Outer"
      bindings <- lookupVariableBinding "loader"
      liftAff $ equal Nothing bindings
      loaded <- liftEffect $ Ref.read seen
      liftAff $ equal [ ModelUri "model://test#Outer", ModelUri "model://test#Inner" ] loaded
      liftAff $ runMonadPerspectives (runEmbeddedIfNecessary true actor $ pure unit) state

  test "failed and cancelled JIT computations release ownership and leave the dispatcher usable" $ withinTimeout $
    runMemory do
      requests <- getModelToLoad
      state <- ask
      flag <- transactionFlag
      liftAff do
        entered <- empty
        never <- empty
        void $ forkAff $ for_ [ 1, 2, 3 ] \n -> do
          request <- take requests
          case request of
            LoadModel _ reply -> put
              ( runEmbeddedIfNecessary false actor case n of
                  1 -> throwError $ error "expected load failure"
                  2 -> liftAff $ put unit entered *> take never
                  _ -> pure unit
              )
              reply
            Stop -> throwError $ error "Unexpected loader stop"
        failure <- try $ runMonadPerspectives (requestModelLoad $ ModelUri "model://test#Failure") state
        case failure of
          Left err -> equal "expected load failure" $ message err
          Right _ -> assert "Load errors must propagate" false
        loading <- forkAff $ runMonadPerspectives (requestModelLoad $ ModelUri "model://test#Cancelled") state
        take entered
        killFiber (error "cancel load") loading
        tryRead flag >>= equal (Just true)
        runMonadPerspectives (requestModelLoad $ ModelUri "model://test#Success") state

indexingSuite :: TestSuite
indexingSuite = suite "Transaction-scoped index registration" do
  test "registers several roles and contexts before the constructing transaction returns" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus "test/pdr-snapshot/universe/alice" \pdr ->
      runInPDR pdr do
        system <- getMySystem
        let
          context = ContextInstance system
          external = RoleInstance $ system <> "$External"
          entries =
            [ { resource: IndexedContext context "ownership-context-one", roleType: DEP.indexedContext, property: DEP.indexedContextName, name: "ownership-context-one", filler: external }
            , { resource: IndexedRole external "ownership-role", roleType: DEP.indexedRole, property: DEP.indexedRoleName, name: "ownership-role", filler: external }
            , { resource: IndexedContext context "ownership-context-two", roleType: DEP.indexedContext, property: DEP.indexedContextName, name: "ownership-context-two", filler: external }
            ]
        runMonadPerspectivesTransaction' false actor $
          for_ entries \entry ->
            modify \(Transaction transaction) ->
              Transaction transaction { indexedResources = transaction.indexedResources <> [ entry.resource ] }
        saveMarkedResources
        for_ entries \entry -> do
          registrations <- context ##= getEnumeratedRoleInstances (EnumeratedRoleType entry.roleType)
          matches <- for registrations \role -> do
            names <- role ##= getProperty (EnumeratedPropertyType entry.property)
            filler <- role ##> binding
            pure $ names == [ Value entry.name ] && filler == Just entry.filler
          liftAff $ equal 1 $ length $ filter identity matches

settled :: String -> MonadPerspectivesTransaction Unit -> RepeatingTransaction
settled instanceId transaction = SettledTransaction
  { instanceId, transaction, authoringRole: actor, stateId: Nothing, capturedBindings: [] }

runMemory :: forall a. MonadPerspectives a -> Aff a
runMemory = runPerspectivesWithoutCouchdb "transaction-ownership"

withinTimeout :: forall a. Aff a -> Aff a
withinTimeout action = do
  outcome <- sequential $
    parallel (delay (Milliseconds 3000.0) *> pure Nothing) <|> parallel (Just <$> try (supervise action))
  case outcome of
    Nothing -> throwError $ error "Transaction work did not finish without an unrelated transaction."
    Just (Left failure) -> throwError failure
    Just (Right value) -> pure value
