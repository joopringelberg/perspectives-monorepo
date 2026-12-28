-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.PeerDelivery where

import Prelude

import Control.Monad.AvarMonadAsk as AA
import Control.Monad.Error.Class (try)
import Control.Monad.Trans.Class (lift)
import Data.Array (elem, filter, length, range, take)
import Data.Array.NonEmpty as NA
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (over, unwrap)
import Data.Set as Set
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Perspectives.Sync.VersionedDelta (currentUniverseEpoch)
import Perspectives.Assignment.SerialiseAsDeltas (serialiseRoleInstancesAndProperties, serialiseRoleInstancesAndPropertiesForInitialVisibility)
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction)
import Perspectives.Data.EncodableMap as EM
import Perspectives.Deltas (addPublicKeysToTransaction, addStoredDeltas, orderWithinResourceKeys, savePeerTransactionInOutgoingPost, sortTransactionDeltas)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.Persistence.API (PouchdbDatabase, addDocument_, closeCachedDatabaseConnectors, deleteDocument, tryGetDocument_, withDatabase)
import Perspectives.Persistence.DeltaStore (getDeltasForResource, pruneDeltasThrough, safeKey, storeDeltaFromSignedDelta)
import Perspectives.Persistence.PeerDeliveryStore (PeerDeliveryDoc(..), extendContiguousVersion, forgetPeerDeliveryKnowledge, lowerPeerDeliveryKnowledge, maxPeerInventoryPageSize, peerDeliveryDatabaseName, peerDeliveryDocId, peerDeliveryKnowledge, queuedPeerInventoryPage, retainedKnowledge, signedDeltaDeliveryId, unknownToPeer)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.PendingTransactionStore (PendingTransactionRecord(..), blockedStatus)
import Perspectives.Sync.HistoryRequest (answerHistoryRequest, historyRanges, historyRangesForRequest, historyRequestBackoff, historyRequestDue, historyRequestGrace, selectHistory, selectHistoryBatch)
import Perspectives.Persistent (getPerspectRol, postDatabaseName)
import Perspectives.Query.QueryTypes (Domain(..), QueryFunctionDescription(..), RoleInContext(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.InstanceIdentifiers (PerspectivesUser(..), Value(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (PropertyType(..), RoleType(..))
import Perspectives.Sync.DeltaInTransaction (DeltaInTransaction(..))
import Perspectives.Sync.OutgoingTransaction (OutgoingTransaction(..))
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.Transaction (Transaction(..))
import Perspectives.Sync.TransactionForPeer (EncryptedTransactionForPeer(..), TransactionForPeer(..), currentTransactionForPeer, removeUnusedPublicKeys)
import Perspectives.UnschemedIdentifiers (UnschemedResourceIdentifier, unschemePerspectivesUser)
import Simple.JSON (writeJSON)
import Test.BindingReplacement as Binding
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

foreign import failDatabaseCloseOnce :: PouchdbDatabase -> Effect Unit

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Durable incremental peer delivery" do
  test "assembly does not advance knowledge and can be repeated after failure" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId ] records
      first <- transactionDeltas
      unknown <- lift $ signedDeltaDeliveryId Binding.visiblePropertyDelta >>= unknownToPeer destination propertyKey
      liftAff do
        equal [ Binding.visiblePropertyDelta ] first
        assert "Assembling a transaction must not claim delivery" unknown
      clearDeltas
      addStoredDeltas [ Binding.userId ] records
      second <- transactionDeltas
      liftAff $ equal first second

  test "failed outbox persistence leaves the original delta unknown" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      encrypted <- packet
      result <- lift $ try $ savePeerTransactionInOutgoingPost destination "_invalid" encrypted [ Binding.visiblePropertyDelta ]
      unknown <- lift $ signedDeltaDeliveryId Binding.visiblePropertyDelta >>= unknownToPeer destination propertyKey
      liftAff do
        assert "PouchDB must reject a reserved document ID" $ isLeft result
        assert "An unqueued delta must be retried in full" unknown

  test "successful queue persistence records knowledge and preserves the encrypted packet on retry" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "delivery-1" encrypted [ Binding.visiblePropertyDelta ]
      firstDoc <- deliveryDoc
      lift $ savePeerTransactionInOutgoingPost destination "delivery-1" encrypted [ Binding.visiblePropertyDelta ]
      secondDoc <- deliveryDoc
      stored <- lift do
        db <- postDatabaseName
        tryGetDocument_ db "delivery-1"
      unknown <- lift $ signedDeltaDeliveryId Binding.visiblePropertyDelta >>= unknownToPeer destination propertyKey
      liftAff do
        assert "Knowledge may advance after queue persistence" $ not unknown
        equal (writeJSON firstDoc) (writeJSON secondDoc)
        case stored of
          Just (OutgoingTransaction outgoing) -> equal (writeJSON encrypted) (writeJSON outgoing.transaction)
          Nothing -> assert "The original encrypted outbox packet must exist" false
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId ] records
      deltas <- transactionDeltas
      liftAff $ equal [] deltas

  test "a message-ID collision cannot replace a packet or claim delivery of different deltas" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "collision" encrypted [ Binding.visiblePropertyDelta ]
      let
        original = unwrap encrypted
        changed = EncryptedTransactionForPeer original
          { encryptedDeltas = original.encryptedDeltas { ciphertext = "different-ciphertext" } }
        newDelta = propertyChange 2 "SetProperty" "not-queued" (PerspectivesUser "local")
      lift $ storeDeltaFromSignedDelta newDelta
      result <- lift $ try $ savePeerTransactionInOutgoingPost destination "collision" changed [ newDelta ]
      unknown <- lift $ signedDeltaDeliveryId newDelta >>= unknownToPeer destination propertyKey
      stored <- lift do
        db <- postDatabaseName
        tryGetDocument_ db "collision"
      liftAff do
        assert "Different packets must not share an outbox ID" $ isLeft result
        assert "A rejected replacement cannot advance delivery knowledge" unknown
        case stored of
          Just (OutgoingTransaction outgoing) -> equal (writeJSON encrypted) (writeJSON outgoing.transaction)
          Nothing -> assert "The original queued packet must remain intact" false

  test "established peers receive a new version, author conflict and late older delta, not known history" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let
        newest = propertyChange 20 "SetProperty" "newest" (PerspectivesUser "local")
        authorConflict = propertyChange 20 "SetProperty" "conflict" (PerspectivesUser "another-author")
        sameAuthorConflict = propertyChange 20 "SetProperty" "another-payload" (PerspectivesUser "local")
        late = propertyChange 2 "AddProperty" "late" (PerspectivesUser "local")
        next = propertyChange 21 "SetProperty" "next" (PerspectivesUser "local")
      lift $ storeDeltaFromSignedDelta newest
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "known" encrypted [ Binding.visiblePropertyDelta, newest ]
      lift $ for_ [ authorConflict, sameAuthorConflict, late, next ] storeDeltaFromSignedDelta
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId ] records
      deltas <- transactionDeltas
      liftAff do
        equal 4 $ length deltas
        for_ [ authorConflict, sameAuthorConflict, late, next ] \delta ->
          assert "Previously unknown content must not be hidden by a numeric watermark" $ elem delta deltas
        assert "Known retained history must not be retransmitted" $ not $ elem newest deltas

  test "knowledge is isolated by destination and resource" $
    Binding.withFixture Binding.newRemotePeer [ Binding.remoteAlternativeId ] [] do
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "known" encrypted [ Binding.visiblePropertyDelta ]
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId, Binding.remoteAlternativeId ] records
      Transaction { deltas } <- AA.get
      otherResourceUnknown <- lift $ signedDeltaDeliveryId Binding.visiblePropertyDelta >>= unknownToPeer destination "another-resource"
      liftAff do
        equal [ [ Binding.remoteAlternativeId ] ] $ map (\(DeltaInTransaction d) -> d.users) deltas
        assert "Knowledge for one resource cannot suppress another resource" otherResourceUnknown

  test "queued inventory is isolated by destination and retains its entitlement bound" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let
        other = unschemePerspectivesUser $ PerspectivesUser "def:#remote-new2"
        later = propertyChange 20 "SetProperty" "later" (PerspectivesUser "local")
        otherDelta = keyedChange "other-resource#binding" 3 "SetFirstBinding"
      encrypted <- packet
      lift do
        storeDeltaFromSignedDelta later
        storeDeltaFromSignedDelta otherDelta
        savePeerTransactionInOutgoingPost destination "inventory-one" encrypted [ Binding.visiblePropertyDelta, later ]
        savePeerTransactionInOutgoingPost other "inventory-two" encrypted [ otherDelta ]
      first <- lift $ queuedPeerInventoryPage destination Nothing 10
      second <- lift $ queuedPeerInventoryPage other Nothing 10
      lift $ lowerPeerDeliveryKnowledge destination propertyKey 1
      lowered <- lift $ queuedPeerInventoryPage destination Nothing 10
      lift $ forgetPeerDeliveryKnowledge destination
      forgotten <- lift $ queuedPeerInventoryPage destination Nothing 10
      liftAff do
        equal { entries: [ { resourceKey: safeKey propertyKey, maxVersion: 20 } ], next: Nothing } first
        equal { entries: [ { resourceKey: safeKey "other-resource#binding", maxVersion: 3 } ], next: Nothing } second
        equal first lowered
        equal { entries: [], next: Nothing } forgotten

  test "queued inventory pages stay bounded when a cursor document disappears" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let
        insert db resourceKey = do
          let docId = peerDeliveryDocId destination resourceKey
          void $ addDocument_ db
            ( PeerDeliveryDoc
                { _id: docId, _rev: Nothing, knownIds: [], maxVersion: Just 1, contiguousVersion: Nothing }
            )
            docId
      db <- lift peerDeliveryDatabaseName
      lift $ for_ [ "a", "b", "c" ] $ insert db
      first <- lift $ queuedPeerInventoryPage destination Nothing 1
      second <- lift $ queuedPeerInventoryPage destination first.next 1
      lift $ void $ deleteDocument db (peerDeliveryDocId destination "b") Nothing
      third <- lift $ queuedPeerInventoryPage destination second.next 1
      liftAff do
        equal [ { resourceKey: "a", maxVersion: 1 } ] first.entries
        equal [ { resourceKey: "b", maxVersion: 1 } ] second.entries
        equal { entries: [ { resourceKey: "c", maxVersion: 1 } ], next: Nothing } third

  test "queued inventory reads all 101 records across its 100-record limit" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      db <- lift peerDeliveryDatabaseName
      lift $ for_ (range 1 101) \n -> do
        let docId = peerDeliveryDocId destination ("resource-" <> show n)
        void $ addDocument_ db (PeerDeliveryDoc
          { _id: docId, _rev: Nothing, knownIds: [], maxVersion: Just n, contiguousVersion: Nothing }) docId
      first <- lift $ queuedPeerInventoryPage destination Nothing maxPeerInventoryPageSize
      second <- lift $ queuedPeerInventoryPage destination first.next maxPeerInventoryPageSize
      liftAff do
        equal 100 $ length first.entries
        equal 1 $ length second.entries
        equal Nothing second.next
        equal 101 $ Set.size $ Set.fromFoldable $ map _.resourceKey (first.entries <> second.entries)

  test "queued inventory rejects invalid limits and foreign cursors" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let other = unschemePerspectivesUser $ PerspectivesUser "def:#remote-new2"
      zero <- lift $ try $ queuedPeerInventoryPage destination Nothing 0
      oversized <- lift $ try $ queuedPeerInventoryPage destination Nothing (maxPeerInventoryPageSize + 1)
      foreignCursor <- lift $ try $ queuedPeerInventoryPage destination (Just $ peerDeliveryDocId other "a") 1
      liftAff do
        assert "Zero is not a valid page size" $ isLeft zero
        assert "A page cannot exceed the work bound" $ isLeft oversized
        assert "A cursor cannot address a different peer" $ isLeft foreignCursor

  test "queued inventory rejects malformed delivery knowledge" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let docId = peerDeliveryDocId destination "broken"
      lift do
        db <- peerDeliveryDatabaseName
        void $ addDocument_ db
          ( PeerDeliveryDoc
              { _id: docId, _rev: Nothing, knownIds: [], maxVersion: Nothing, contiguousVersion: Nothing }
          )
          docId
      result <- lift $ try $ queuedPeerInventoryPage destination Nothing 10
      liftAff $ assert "An invalid version must not be presented as a complete inventory" $ isLeft result

  test "cached connectors can close and reopen without losing stored records" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "before-close" encrypted [ Binding.visiblePropertyDelta ]
      before <- lift deliveryDoc_
      lift closeCachedDatabaseConnectors
      after <- lift deliveryDoc_
      liftAff $ equal (writeJSON before) (writeJSON after)

  test "a failed close remains cached and can be retried" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      dbName <- lift peerDeliveryDatabaseName
      db <- lift $ withDatabase dbName pure
      liftEffect $ failDatabaseCloseOnce db
      result <- lift $ try closeCachedDatabaseConnectors
      cached <- lift $ AA.gets _.databases
      liftAff do
        assert "The shutdown must report a close failure" $ isLeft result
        assert "The failed connector must remain available for retry" $ Object.member dbName cached
      lift closeCachedDatabaseConnectors
      remaining <- lift $ AA.gets _.databases
      liftAff $ assert "A successful retry must clear the cache" $ Object.isEmpty remaining

  test "new visibility receives full retained history, even after earlier visibility" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "previous-visibility" encrypted [ Binding.visiblePropertyDelta ]
      serialiseRoleInstancesAndProperties Binding.contextId (NA.singleton Binding.userId)
        visibleObject
        [ ENP Binding.visibleProperty ]
        false
        false
      ordinary <- transactionDeltas
      liftAff $ assert "Ordinary dependency updates must remain incremental" $ not $ elem Binding.visiblePropertyDelta ordinary
      clearDeltas
      serialiseRoleInstancesAndPropertiesForInitialVisibility Binding.contextId (NA.singleton Binding.userId)
        visibleObject
        [ ENP Binding.visibleProperty ]
        false
        false
      initial <- transactionDeltas
      liftAff $ assert "Re-gaining visibility must explicitly send the retained baseline" $ elem Binding.visiblePropertyDelta initial

  test "new destinations receive every retained historical delta" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let older = propertyChange 2 "AddProperty" "older" (PerspectivesUser "local")
      lift $ storeDeltaFromSignedDelta older
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId ] records
      deltas <- transactionDeltas
      liftAff do
        equal 2 $ length deltas
        assert "The entire retained history is the initial baseline" $ elem older deltas && elem Binding.visiblePropertyDelta deltas

  test "new visibility includes retained history for an empty/deleted property" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let deletion = propertyChange 2 "DeleteProperty" "deleted" (PerspectivesUser "local")
      lift do
        storeDeltaFromSignedDelta deletion
        PerspectRol role <- getPerspectRol Binding.visibleId
        void $ cacheEntity Binding.visibleId $ PerspectRol role { properties = Object.empty }
      serialiseRoleInstancesAndPropertiesForInitialVisibility Binding.contextId (NA.singleton Binding.userId)
        visibleObject
        [ ENP Binding.visibleProperty ]
        false
        false
      deltas <- transactionDeltas
      liftAff do
        assert "No current value must not erase the retained historical baseline" $ elem Binding.visiblePropertyDelta deltas
        assert "The retained deletion must accompany its history" $ elem deletion deltas

  test "a moving checkpoint is redundant for established peers, but ordinary unknown historical deltas are not" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let
        newest = propertyChange 20 "SetProperty" "newest" (PerspectivesUser "local")
        originalWinner = propertyChange 2 "SetProperty" "boundary" (PerspectivesUser "remote-old")
        baseline = checkpointChange originalWinner
        lateConflict = propertyChange 2 "AddProperty" "late-conflict" (PerspectivesUser "local")
      lift $ storeDeltaFromSignedDelta newest
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "known-latest" encrypted [ Binding.visiblePropertyDelta, newest ]
      lift $ for_ [ baseline, lateConflict ] storeDeltaFromSignedDelta
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId ] records
      deltas <- transactionDeltas
      liftAff do
        equal [ lateConflict ] deltas
        assert "A checkpoint older than queued state is redundant" $ not $ elem baseline deltas
      clearDeltas
      serialiseRoleInstancesAndPropertiesForInitialVisibility Binding.contextId (NA.singleton Binding.userId)
        visibleObject
        [ ENP Binding.visibleProperty ]
        false
        false
      initial <- transactionDeltas
      liftAff $ assert "Explicit initialisation overrides the checkpoint watermark" $ elem baseline initial

  test "knowledge drops pruned IDs after the next durable delivery" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let newer = propertyChange 3 "SetProperty" "newer" (PerspectivesUser "local")
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "before-pruning" encrypted [ Binding.visiblePropertyDelta ]
      lift $ storeDeltaFromSignedDelta newer
      lift $ pruneDeltasThrough propertyKey 1 "no-checkpoint"
      lift $ savePeerTransactionInOutgoingPost destination "after-pruning" encrypted [ newer ]
      doc <- deliveryDoc
      expected <- lift $ signedDeltaDeliveryId newer
      liftAff case doc of
        Just (PeerDeliveryDoc { knownIds }) -> equal [ expected ] knownIds
        Nothing -> assert "Delivery knowledge must be persisted" false

  test "retained knowledge has no fixed cap for fullhistory and preserves late IDs" do
    let ids = show <$> (Set.toUnfoldable $ Set.fromFoldable [ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12 ] :: Array Int)
    equal ids $ retainedKnowledge ids ids []
    equal [ "old", "new", "late" ] $ retainedKnowledge [ "old", "new", "late" ] [ "gone", "old", "new" ] [ "late", "late" ]

  test "checkpoint verification keeps both signer and embedded winner evidence" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      transaction <- AA.get
      let
        winner = propertyChange 2 "SetProperty" "winner" (PerspectivesUser "remote-old")
        baseline = checkpointChange winner
      Transaction assembled <- lift $ addPublicKeysToTransaction $
        over Transaction (\t -> t { deltas = [ DeltaInTransaction { users: [ Binding.userId ], delta: baseline } ] }) transaction
      let
        TransactionForPeer kept = removeUnusedPublicKeys $ currentTransactionForPeer
          { author: PerspectivesUser "local"
          , perspectivesSystem: Binding.contextId
          , timeStamp: assembled.timeStamp
          , deltas: [ baseline ]
          , publicKeys: assembled.publicKeys
          }
      liftAff do
        equal 2 $ Map.size $ unwrap kept.publicKeys
        assert "The winner's original verification bundle must survive filtering" $
          EM.lookup (PerspectivesUser "remote-old") kept.publicKeys /= Nothing

  test "property operations replay numerically with the checkpoint, between creation and role deletion" do
    let
      winner = propertyChange 2 "SetProperty" "baseline" (PerspectivesUser "local")
      baseline = checkpointChange winner
      change version operation = propertyChange version operation "v" (PerspectivesUser "local")
      creation = Binding.roleDelta Binding.visibleId
      deletion = keyedChange (unwrap Binding.visibleId) 1 "RemoveRoleInstance"
      expected =
        [ creation
        , baseline
        , change 3 "RemoveProperty"
        , change 4 "AddProperty"
        , change 5 "DeleteProperty"
        , change 10 "SetProperty"
        , deletion
        ]
      unsorted = [ deletion, change 10 "SetProperty", change 5 "DeleteProperty", change 4 "AddProperty", baseline, creation, change 3 "RemoveProperty" ]
      sorted = sortTransactionDeltas $ map (\delta -> DeltaInTransaction { users: [], delta }) unsorted
    equal expected $ map (\(DeltaInTransaction d) -> d.delta) sorted

  test "within one resource key, deltas replay in version order regardless of type priority (I-6)" do
    let
      bindingKey = unwrap Binding.visibleId <> "#binding"
      bind1 = keyedChange bindingKey 1 "SetFirstBinding"
      unbind2 = keyedChange bindingKey 2 "RemoveBinding"
      bind3 = keyedChange bindingKey 3 "SetFirstBinding"
      creation = Binding.roleDelta Binding.visibleId
      property = propertyChange 1 "SetProperty" "v" (PerspectivesUser "local")
      -- Between keys, the type priority still decides: the constructor first, the property
      -- (priority 5) after the bindings that occupy the earlier (priority 4) positions.
      unsorted = [ unbind2, property, bind3, creation, bind1 ]
      sorted = sortTransactionDeltas $ map (\delta -> DeltaInTransaction { users: [], delta }) unsorted

      item :: String -> String -> Int -> { label :: String, slot :: Maybe { key :: String, checkpoint :: Boolean, version :: Int } }
      item label key version = { label, slot: Just { key, checkpoint: false, version } }
    equal [ creation, bind1, unbind2, property, bind3 ] $ map (\(DeltaInTransaction d) -> d.delta) sorted
    -- The pure regrouping keeps foreign keys and keyless items in place.
    equal [ "a0", "x", "b1", "a1", "-", "b2", "a2" ]
      $ map _.label
      $ orderWithinResourceKeys _.slot
          [ item "a2" "a" 2
          , item "x" "x" 0
          , item "b2" "b" 2
          , item "a0" "a" 0
          , { label: "-", slot: Nothing }
          , item "b1" "b" 1
          , item "a1" "a" 1
          ]

  test "the contiguous watermark only advances through versions the peer has" do
    let
      plain version known = { version, checkpoint: false, known }
      checkpointAt version known = { version, checkpoint: true, known }
    equal 3 $ extendContiguousVersion 0 [ plain 1 true, plain 2 true, plain 3 true ]
    equal 1 $ extendContiguousVersion 0 [ plain 1 true, plain 2 false, plain 3 true ]
    equal 0 $ extendContiguousVersion 0 [ plain 1 false, plain 20 true ]
    -- Versions never retained locally do not exist and are skipped.
    equal 20 $ extendContiguousVersion 0 [ plain 1 true, plain 20 true ]
    -- Two records at one version (a conflict): one known record suffices.
    equal 2 $ extendContiguousVersion 0 [ plain 1 true, plain 2 false, plain 2 true ]
    -- A known checkpoint carries the complete state at its version.
    equal 5 $ extendContiguousVersion 0 [ checkpointAt 4 true, plain 5 true, plain 7 false ]
    -- An unknown checkpoint stands for pruned versions the peer may lack.
    equal 0 $ extendContiguousVersion 0 [ checkpointAt 4 false, plain 5 true ]
    equal 5 $ extendContiguousVersion 0 [ checkpointAt 4 false, plain 4 true, plain 5 true ]
    -- Constructors (version 0) never count, and the watermark never decreases.
    equal 6 $ extendContiguousVersion 6 [ plain 0 true, plain 1 false ]

  test "a checkpoint is shipped when the peer was only queued a newer version (I-9)" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let
        newest = propertyChange 20 "SetProperty" "newest" (PerspectivesUser "local")
        originalWinner = propertyChange 2 "SetProperty" "boundary" (PerspectivesUser "remote-old")
        baseline = checkpointChange originalWinner
      lift $ storeDeltaFromSignedDelta newest
      encrypted <- packet
      -- Only the newest version was queued: version 1 was withheld from this peer.
      lift $ savePeerTransactionInOutgoingPost destination "only-newest" encrypted [ newest ]
      lift $ storeDeltaFromSignedDelta baseline
      knowledge <- lift $ peerDeliveryKnowledge destination propertyKey
      records <- lift $ getDeltasForResource propertyKey
      addStoredDeltas [ Binding.userId ] records
      deltas <- transactionDeltas
      liftAff do
        equal (Just 20) knowledge.maxVersion
        equal (Just 0) knowledge.contiguousVersion
        assert "A checkpoint below an unknown version is not redundant" $ elem baseline deltas
        assert "Known retained history must not be retransmitted" $ not $ elem newest deltas

  test "a key change forgets, and a history request lowers, delivery knowledge (I-7)" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let newest = propertyChange 20 "SetProperty" "newest" (PerspectivesUser "local")
      lift $ storeDeltaFromSignedDelta newest
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "both" encrypted [ Binding.visiblePropertyDelta, newest ]
      lift $ lowerPeerDeliveryKnowledge destination propertyKey 20
      lowered <- lift $ peerDeliveryKnowledge destination propertyKey
      visibleId <- lift $ signedDeltaDeliveryId Binding.visiblePropertyDelta
      newestId <- lift $ signedDeltaDeliveryId newest
      liftAff do
        assert "Knowledge below the requested version is kept" $ Set.member visibleId lowered.knownIds
        assert "Knowledge from the requested version on is dropped" $ not $ Set.member newestId lowered.knownIds
        equal (Just 19) lowered.contiguousVersion
        equal (Just 20) lowered.maxVersion
      -- Unsigned history requests are ignored and leave knowledge intact.
      lift $ answerHistoryRequest $ SignedDelta { author: PerspectivesUser "remote-new", signature: Nothing, encryptedDelta: "{}" }
      unchanged <- lift $ peerDeliveryKnowledge destination propertyKey
      liftAff $ assert "An unsigned request changes nothing" $ Set.member visibleId unchanged.knownIds
      lift $ forgetPeerDeliveryKnowledge destination
      forgotten <- lift $ peerDeliveryKnowledge destination propertyKey
      liftAff do
        equal Nothing forgotten.maxVersion
        assert "A forgotten peer knows nothing" $ Set.isEmpty forgotten.knownIds

  test "a lost retained delta is repaired when delivery knowledge is claimed and a history request is answered" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let
        missing = propertyChange 2 "SetProperty" "missing" (PerspectivesUser "remote-new")
        later = propertyChange 5 "SetProperty" "later" (PerspectivesUser "remote-new")
        checkpoint = checkpointChange missing
      lift $ storeDeltaFromSignedDelta missing
      lift $ storeDeltaFromSignedDelta later
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "claimed-lost-delta" encrypted [ missing, later ]
      lift $ lowerPeerDeliveryKnowledge destination propertyKey 2
      knowledge <- lift $ peerDeliveryKnowledge destination propertyKey
      missingId <- lift $ signedDeltaDeliveryId missing
      loweredMissing <- lift $ unknownToPeer destination propertyKey missingId
      lift $ pruneDeltasThrough propertyKey 1 "no-checkpoint"
      records <- lift $ getDeltasForResource propertyKey
      liftAff do
        assert "The author keeps the delivery bound after lowering" $ knowledge.maxVersion == Just 5
        assert "The missing record is no longer claimed by peer delivery knowledge" loweredMissing
      let
        selected = map (\(DeltaStoreRecord r) -> r.signedDelta) $
          selectHistory 2 5 records
      liftAff do
        assert "The history answer supplies the missing delta or a covering checkpoint" $
          elem missing selected || elem checkpoint selected
        assert "The answer does not include versions above the delivery bound"
          $ not
          $ elem (propertyChange 6 "SetProperty" "above-bound" (PerspectivesUser "remote-new")) selected

  test "bounded history requests do not back off records whose ranges were omitted" do
    let
      makeRange n = { resourceKey: "key-" <> show n, fromVersion: 1, toVersion: 1 }
      first = { docId: "first", ranges: map makeRange (range 1 100) }
      shared = { docId: "shared", ranges: [ makeRange 1 ] }
      partial = { docId: "partial", ranges: [ makeRange 1, makeRange 101 ] }
      omitted = { docId: "omitted", ranges: [ makeRange 101 ] }
      batch = selectHistoryBatch [ first, shared, partial, omitted ]
      next = selectHistoryBatch [ partial, omitted ]
    equal 100 $ length batch.ranges
    equal [ "first", "shared" ] batch.requestedDocuments
    equal [ makeRange 1, makeRange 101 ] next.ranges
    equal [ "partial", "omitted" ] next.requestedDocuments

  test "history requests: missing ranges, back-off and selection" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      Transaction { timeStamp } <- AA.get
      let
        v2 = propertyChange 2 "AddProperty" "two" (PerspectivesUser "local")
        v3 = propertyChange 3 "SetProperty" "three" (PerspectivesUser "local")
        v5 = propertyChange 5 "SetProperty" "five" (PerspectivesUser "local")
        v7 = propertyChange 7 "SetProperty" "seven" (PerspectivesUser "local")
        baseline = checkpointChange v2
        record = PendingTransactionRecord
          { _id: "pending"
          , _rev: Nothing
          , transaction: currentTransactionForPeer
              { author: PerspectivesUser "remote-new"
              , perspectivesSystem: Binding.contextId
              , timeStamp
              , deltas: [ v7, v5 ]
              , publicKeys: EM.empty
              }
          , missingDeltas: [ { author: PerspectivesUser "remote-new", resourceKey: propertyKey, expectedVersion: 2 } ]
          , status: blockedStatus
          , attempts: 1
          , lastError: Nothing
          , blockedSince: Just 0.0
          , historyRequestedAt: Nothing
          , historyRequests: 0
          }
        requested n at = modifyRecord (_ { historyRequestedAt = Just at, historyRequests = n }) record
        large = modifyRecord (_ { missingDeltas = map (\n -> { author: PerspectivesUser "remote-new", resourceKey: "key-" <> show n, expectedVersion: 1 }) (range 1 101) }) record
        firstPage = take 100 $ historyRangesForRequest large
        secondPage = take 100 $ historyRangesForRequest $ modifyRecord (_ { historyRequests = 1 }) large
        hour = 3600000.0
        modifyRecord f (PendingTransactionRecord r) = PendingTransactionRecord (f r)
      liftAff do
        equal [ { resourceKey: safeKey propertyKey, fromVersion: 2, toVersion: 4 } ] $ historyRanges record
        assert "Wait for the grace period" $ not $ historyRequestDue (historyRequestGrace - 1.0) record
        assert "Ask after the grace period" $ historyRequestDue historyRequestGrace record
        assert "Back off for an hour after the first request" $ not $ historyRequestDue (hour - 1.0) (requested 1 0.0)
        assert "Ask again after an hour" $ historyRequestDue hour (requested 1 0.0)
        assert "The back-off doubles" $ not $ historyRequestDue (3.0 * hour) (requested 3 0.0)
        equal (24.0 * hour) $ historyRequestBackoff 10
        equal (24.0 * hour) $ historyRequestBackoff 33
        equal 100 $ length firstPage
        assert "The first request does not yet include the final gap"
          $ not
          $ elem { resourceKey: safeKey "key-101", fromVersion: 1, toVersion: 1 } firstPage
        assert "The next request reaches the final gap even without an answer" $
          elem { resourceKey: safeKey "key-101", fromVersion: 1, toVersion: 1 } secondPage
        assert "A failed record has nothing to ask" $ not $ historyRequestDue hour
          (modifyRecord (_ { missingDeltas = [] }) record)
      lift $ for_ [ v2, v3, v5, baseline ] storeDeltaFromSignedDelta
      records <- lift $ getDeltasForResource propertyKey
      let
        selected from cap rs = map (\(DeltaStoreRecord r) -> r.signedDelta) $ selectHistory from cap rs
        pruned = filter (\(DeltaStoreRecord r) -> r.signedDelta /= v2) records
      liftAff do
        equal 2 $ length $ selected 2 3 records
        assert "Retained versions are sent as they are" $ elem v2 (selected 2 3 records) && elem v3 (selected 2 3 records)
        assert "Nothing above the cap is sent" $ not $ elem v5 (selected 2 3 records)
        equal 3 $ length $ selected 2 5 pruned
        assert "A pruned start is covered by the newest checkpoint" $ elem baseline (selected 2 5 pruned)
        equal [] $ selected 4 3 records

destination :: UnschemedResourceIdentifier
destination = unschemePerspectivesUser $ PerspectivesUser "def:#remote-new"

propertyKey :: String
propertyKey = unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty

propertyChange :: Int -> String -> String -> PerspectivesUser -> SignedDelta
propertyChange resourceVersion deltaType value author = SignedDelta
  { author
  , signature: Just $ "signature-" <> value
  , encryptedDelta: writeJSON
      { resourceKey: propertyKey
      , resourceVersion
      , deltaType
      , deltaFamily: "RolePropertyDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , id: Binding.visibleId
      , property: Binding.visibleProperty
      , values: [ Value value ]
      }
  }

keyedChange :: String -> Int -> String -> SignedDelta
keyedChange resourceKey resourceVersion deltaType = SignedDelta
  { author: PerspectivesUser "local"
  , signature: Just $ "signature-" <> deltaType <> show resourceVersion
  , encryptedDelta: writeJSON
      { resourceKey
      , resourceVersion
      , deltaType
      , deltaFamily: "RoleBindingDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , id: Binding.visibleId
      }
  }

checkpointChange :: SignedDelta -> SignedDelta
checkpointChange winner = SignedDelta
  { author: PerspectivesUser "local"
  , signature: Just "checkpoint-signature"
  , encryptedDelta: writeJSON
      { resourceKey: propertyKey
      , resourceVersion: 2
      , deltaType: "SetProperty"
      , deltaFamily: "RolePropertyDelta"
      , deltaFormatVersion: 3
      , universeEpoch: currentUniverseEpoch
      , id: Binding.visibleId
      , property: Binding.visibleProperty
      , values: [ Value "winner" ]
      , historyCheckpoint: { beforeValues: [] :: Array Value, winner }
      }
  }

visibleObject :: QueryFunctionDescription
visibleObject = SQD (CDOM $ ST Binding.contextType) (RolGetter $ ENR Binding.visibleType)
  (RDOM $ ST $ RoleInContext { context: Binding.contextType, role: Binding.visibleType })
  False
  False

transactionDeltas :: MonadPerspectivesTransaction (Array SignedDelta)
transactionDeltas = do
  Transaction { deltas } <- AA.get
  pure $ map (\(DeltaInTransaction d) -> d.delta) deltas

clearDeltas :: MonadPerspectivesTransaction Unit
clearDeltas = AA.modify $ over Transaction \t -> t { deltas = [], deltaMembership = Set.empty }

deliveryDoc :: MonadPerspectivesTransaction (Maybe PeerDeliveryDoc)
deliveryDoc = lift deliveryDoc_

deliveryDoc_ :: MonadPerspectives (Maybe PeerDeliveryDoc)
deliveryDoc_ = do
  db <- peerDeliveryDatabaseName
  tryGetDocument_ db (peerDeliveryDocId destination propertyKey)

packet :: MonadPerspectivesTransaction EncryptedTransactionForPeer
packet = do
  Transaction { timeStamp } <- AA.get
  pure $ EncryptedTransactionForPeer
    { author: PerspectivesUser "local"
    , perspectivesSystem: Binding.contextId
    , timeStamp
    , publicKeys: EM.empty
    , encryptedDeltas:
        { ciphertext: "the-original-ciphertext"
        , iv: "the-original-iv"
        , wrappedKeys: [ { recipient: destination, wrappedKey: "the-original-wrapped-key" } ]
        }
    }
