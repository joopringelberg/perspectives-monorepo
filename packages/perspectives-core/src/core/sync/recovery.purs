-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

-- | Going on with a restored copy after the computer was lost: docsources/recovery.md describes the protocol.
-- | The messages travel like history requests: signed, and in the encrypted payload that otherwise holds a
-- | transaction. All functions run outside any transaction.
module Perspectives.Sync.Recovery
  ( RecoveryMessage(..)
  , RecoveryStatus
  , Change
  , beginRecovery
  , continueWithoutUnanswered
  , handleRecoveryMessage
  , isFromReplacedInstallation
  , recoveryStatus
  , reportReplaced
  , recoveryStep
  , refuseReplacedInstallation
  , resumeRecovery
  , retryRecovered
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad (unlessM)
import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.AvarMonadAsk (modify) as AA
import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Writer (lift, runWriterT)
import Data.Array (catMaybes, concat, difference, elem, filter, find, foldM, head, last, length, null, nub, nubByEq, snoc, splitAt, takeWhile, union, (:))
import Data.Array (filterA) as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..), either, hush)
import Data.Foldable (all, any, for_, maximum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Newtype (over, unwrap)
import Data.String (Pattern(..), joinWith, stripPrefix) as String
import Data.Traversable (for)
import Data.Tuple (fst)
import Effect (Effect)
import Effect.Aff.AVar (AVar, put)
import Effect.Aff.AVar (take) as AVar
import Effect.AVar (new) as AVar
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Now (now)
import Effect.Unsafe (unsafePerformEffect)
import Perspectives.Authenticate (signDeltaMP, verifyDelta)
import Perspectives.CoreTypes (MonadPerspectives, (##=), (##>))
import Perspectives.Deltas (historyForPeer, sendToPeer)
import Perspectives.Identifiers (buitenRol, typeUri2LocalName_)
import Perspectives.Instances.ObjectGetters (deltaAuthor2ResourceIdentifier, getProperty, roleType_)
import Perspectives.Logging (infoSync, warnSync)
import Perspectives.ModelDependencies (connectedToAMQPBroker, identifiableFirstName, identifiableLastName, perspectivesUsers, perspectivesUsersCancelled, sysUser)
import Perspectives.Names (getMySystem)
import Perspectives.Persistence.API (documentsInDatabase, documentsInRangeLimited, excludeDocs)
import Perspectives.Persistence.DeltaStore (deltaStoreDatabaseName, deltaStoreDocIdWithDeltaId, extractDeltaInfo, getDelta, getDeltasForResource, safeKey)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.PeerDeliveryStore (peerDeliveryDatabaseName, peerDeliveryKnowledge)
import Perspectives.Persistence.PendingTransactionStore (PendingTransactionRecord(..), getAllPendingTransactions, getPendingTransactionsForResource, pendingTransactionDocId, removePendingTransactionById)
import Perspectives.Persistence.QuarantineStore (QuarantinedTransaction(..), getQuarantinedTransactions, quarantineTransaction)
import Perspectives.Persistence.RecoveryStore (Decision, InventoryItem, PeerProgress, Recovery(..), competitors, getDecisions, getInstallation, getRecovery, isRetired, knownDecisions, lockResources, readDecision, rememberDecision, renewInstallation, retiredBy, saveRecovery)
import Perspectives.Persistence.ResourceVersionStore (getResourceVersion)
import Perspectives.Persistent (entityExists, postDatabaseName)
import Perspectives.PerspectivesState (getPerspectivesUser, withTransactionPriority)
import Perspectives.Representation.InstanceIdentifiers (PerspectivesUser(..), RoleInstance(..), Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.ResourceIdentifiers (createCuid, takeGuid)
import Perspectives.RunMonadPerspectivesTransaction (runMonadPerspectivesTransaction')
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.StrippedDelta (addResourceSchemes)
import Perspectives.Sync.CanonicalJson (computeDeltaId)
import Perspectives.Sync.Causal (readCausalStamp)
import Perspectives.Sync.HandleTransaction (TransactionOutcome(..), executeTransactionWithOutcome)
import Perspectives.Sync.PendingTransactions (settleIncomingTransaction)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.Transaction (Transaction(..))
import Perspectives.Sync.TransactionForPeer (TransactionForPeer(..))
import Perspectives.Sync.VersionedDelta (DeltaEnvelope(..), parseIncomingDelta)
import Perspectives.TypePersistence.PerspectiveSerialisation (getReadableName)
import Perspectives.TransactionQueue (TransactionPriority(..))
import Perspectives.TypesForDeltas (RolePropertyDelta(..), UniverseContextDelta(..), UniverseRoleDelta(..))
import Perspectives.UnschemedIdentifiers (UnschemedResourceIdentifier(..), unschemePerspectivesUser)
import Simple.JSON (class ReadForeign, class WriteForeign, read, readJSON, writeJSON)

-----------------------------------------------------------
-- MESSAGES
-----------------------------------------------------------

-- | The signed delta holds a RecoveryContent. The deltas in the transactions have signatures of their own.
newtype RecoveryMessage = RecoveryMessage { recoveryMessage :: SignedDelta, transactions :: Array TransactionForPeer }

derive newtype instance WriteForeign RecoveryMessage
derive newtype instance ReadForeign RecoveryMessage

-- | One record for all messages, so that a reader finds every field.
-- | * "request", from the restored copy: the page of the inventory after `after`, or the `wanted` records from `offset`.
-- | * "answer", from a peer: `items` and `next` for a page; `more` when there are more wanted records.
-- |   Not `served` means that another decision stands in the way; it is among the `decisions`.
-- | * "notice": the decisions, and possibly a transaction that has been refused because of them.
-- | A request has all decisions of its sender that it knows; the last one is its own. Answers reach all
-- | installations of a user, but only the one that made that decision may use them.
type RecoveryContent =
  { kind :: String
  , to :: String
  -- The decision that a request and its answer are about.
  , decision :: Maybe String
  , decisions :: Array SignedDelta
  , sequence :: Int
  , after :: Maybe String
  , wanted :: Array String
  , offset :: Int
  , items :: Array InventoryItem
  , next :: Maybe String
  , more :: Boolean
  , served :: Boolean
  }

content :: String -> UnschemedResourceIdentifier -> Array SignedDelta -> RecoveryContent
content kind to decisions =
  { kind, to: unwrap to, decision: Nothing, decisions, sequence: 0, after: Nothing, wanted: [], offset: 0, items: [], next: Nothing, more: false, served: true }

-- | The transactions are returned to whoever sent them, or come with `history`. Only what is in the latter
-- | is recorded as delivered, because that entitles the addressee to it.
send :: UnschemedResourceIdentifier -> RecoveryContent -> Array TransactionForPeer -> Maybe TransactionForPeer -> MonadPerspectives Boolean
send addressee message returned history = do
  signed <- signDeltaMP $ writeJSON message
  sendToPeer addressee
    (writeJSON $ RecoveryMessage { recoveryMessage: signed, transactions: returned <> maybe [] pure history })
    -- What he made himself does not entitle him to what others made.
    (filter (\(SignedDelta { author }) -> unschemePerspectivesUser author /= addressee) $ maybe [] (_.deltas <<< unwrap) history)

itemsPerPage :: Int
itemsPerPage = 1000

recordsPerAnswer :: Int
recordsPerAnswer = 500

-- | Messages, the regular step and the user can come together. Not to be nested.
exclusively :: forall a. MonadPerspectives a -> MonadPerspectives a
exclusively action = do
  liftAff $ AVar.take recoveryLock
  result <- try action
  liftAff $ put unit recoveryLock
  either throwError pure result

recoveryLock :: AVar Unit
recoveryLock = unsafePerformEffect $ AVar.new unit

handleRecoveryMessage :: RecoveryMessage -> MonadPerspectives Unit
handleRecoveryMessage (RecoveryMessage { recoveryMessage: signed@(SignedDelta { author }), transactions }) = do
  me <- unschemePerspectivesUser <$> getPerspectivesUser
  verified <- verifyKnown signed
  let from = unschemePerspectivesUser author
  case verified >>= (hush <<< readJSON) of
    Just (message :: RecoveryContent) | message.to == unwrap me -> exclusively case message.kind of
      "request" | from /= me -> answerRequest from message
      "answer" | from /= me -> try (handleAnswer from message transactions) >>= case _ of
        Right _ -> pure unit
        Left e -> do
          warnSync $ "Could not handle what " <> show from <> " knows, asking again: " <> show e
          time <- currentMillis
          updatePeer (unwrap from) _ { requestedAt = Just $ time - repeatAfter + 60000.0 }
      "notice" -> handleNotice me message transactions
      _ -> pure unit
    _ -> warnSync $ "Ignoring a message about recovery that cannot be verified or read, from " <> show author

-- | Decisions that this user has really made.
verifiedDecisions :: UnschemedResourceIdentifier -> Array SignedDelta -> MonadPerspectives (Array SignedDelta)
verifiedDecisions user = Array.filterA \signed@(SignedDelta { author }) ->
  if unschemePerspectivesUser author /= user || (_.user <$> readDecision signed) /= Just (unwrap user) then pure false
  else isJust <$> verifyKnown signed

-- | Verify with the key that we know of this user. A public author would bring a key of its own.
verifyKnown :: SignedDelta -> MonadPerspectives (Maybe String)
verifyKnown signed@(SignedDelta { author, signature }) =
  if isNothing signature || unwrap author /= takeGuid (unwrap author) then pure Nothing
  else verifyDelta signed

-----------------------------------------------------------
-- THE PEER
-----------------------------------------------------------

waitingReason :: Decision -> String
waitingReason { id } = "Waiting when its installation was replaced: " <> id

replacedReason :: String
replacedReason = "Sent by an installation that has been replaced"

answerRequest :: UnschemedResourceIdentifier -> RecoveryContent -> MonadPerspectives Unit
answerRequest from request = do
  decisions <- verifiedDecisions from request.decisions
  case last decisions >>= \own -> { own, decision: _ } <$> readDecision own of
    Nothing -> warnSync $ "Ignoring a request for recovery without a valid decision, from " <> show from
    Just { own, decision } -> do
      known <- knownDecisions from
      let earlier = takeWhile (\other -> other.id /= decision.id) known
      -- From here on the replaced installations are refused. So everything that was ever accepted from them
      -- will be in the inventory. The one that is served comes first.
      rememberDecision from own
      for_ decisions (rememberDecision from)
      all' <- getDecisions from
      let
        answer = (content "answer" from all') { decision = Just decision.id, sequence = request.sequence }
        refuse = void $ send from answer { served = false } [] Nothing
      if isRetired known decision.successor then refuse
      else if not (null $ competitors earlier decision) then do
        when (length earlier == length known) do
          infoSync $ show from <> " tries to go on with two restored copies"
          void $ send from (content "notice" from all') [] Nothing
        refuse
      else if null request.wanted then do
        { items, next } <- inventoryPage from request.after
        waiting <- if isNothing request.after then setAside from decision else pure []
        void $ send from answer { items = items, next = next } waiting Nothing
      else do
        records <- catMaybes <$> for request.wanted getDelta
        entitled <- entitledRecords from records
        transaction <- historyForPeer request.offset recordsPerAnswer entitled
        void $ send from answer { more = request.offset + recordsPerAnswer < length entitled } [] (Just transaction)

-- | Transactions of the lost installation that this peer could not execute yet. They go to the restored
-- | copy: other peers may have what is missing. Here they have to make room for what that will send.
setAside :: UnschemedResourceIdentifier -> Decision -> MonadPerspectives (Array TransactionForPeer)
setAside from decision = do
  pending <- filter (\(PendingTransactionRecord { transaction }) -> unschemePerspectivesUser (unwrap transaction).author == from) <$> getAllPendingTransactions
  for_ pending \(PendingTransactionRecord { _id, transaction }) -> do
    replaced <- isFromReplacedInstallation transaction
    when replaced do
      void $ quarantineTransaction (waitingReason decision) transaction
      removePendingTransactionById _id
  quarantined <- getQuarantinedTransactions
  pure $ map (\(QuarantinedTransaction { transaction }) -> transaction)
    $ filter (\(QuarantinedTransaction { reason }) -> reason == waitingReason decision) quarantined

-- | The records after this id that the peer made himself or was entitled to receive.
inventoryPage :: UnschemedResourceIdentifier -> Maybe String -> MonadPerspectives { items :: Array InventoryItem, next :: Maybe String }
inventoryPage peer = collect []
  where
  collect items after = do
    db <- deltaStoreDatabaseName
    { rows } <- documentsInRangeLimited db (fromMaybe "" after) "\xFFFF" (itemsPerPage + 1)
    let
      new = filter (\{ id } -> Just id /= after) rows
      next = if length rows > itemsPerPage then _.id <$> last new else Nothing
      records = catMaybes $ map (\{ doc } -> doc >>= hush <<< read) new
    entitled <- entitledRecords peer records
    let items' = items <> map item entitled
    if isJust next && length items' < itemsPerPage then collect items' next
    else pure { items: items', next }

  item (DeltaStoreRecord r) = { id: r._id, resourceKey: r.resourceKey, version: r.resourceVersion, checkpoint: r.deltaType == "PropertyCheckpoint", own: unschemePerspectivesUser r.author == peer }

entitledRecords :: UnschemedResourceIdentifier -> Array DeltaStoreRecord -> MonadPerspectives (Array DeltaStoreRecord)
entitledRecords peer records = _.entitled <$> foldM check { entitled: [], key: Nothing, bound: Nothing } records
  where
  check state record@(DeltaStoreRecord r) =
    if unschemePerspectivesUser r.author == peer then pure state { entitled = snoc state.entitled record }
    else do
      -- Records of one key follow each other.
      bound <- if state.key == Just r.resourceKey then pure state.bound else _.maxVersion <$> peerDeliveryKnowledge peer r.resourceKey
      pure
        { entitled: if maybe false (r.resourceVersion <= _) bound then snoc state.entitled record else state.entitled
        , key: Just r.resourceKey
        , bound
        }

-- | Whether the sender of this transaction has replaced the installation that sent it.
isFromReplacedInstallation :: TransactionForPeer -> MonadPerspectives Boolean
isFromReplacedInstallation (TransactionForPeer { author, deltas, installation }) = do
  let user = unschemePerspectivesUser author
  decisions <- knownDecisions user
  if null decisions then pure false
  else case installation of
    Just sender -> pure $ isRetired decisions sender
    -- An older runtime does not tell. Then something new from a replaced installation gives it away.
    Nothing -> any identity <$> for deltas \signed@(SignedDelta { author: deltaAuthor, encryptedDelta }) ->
      if unschemePerspectivesUser deltaAuthor /= user || not (any (retiredActor user (retiredBy decisions)) (hush $ readCausalStamp encryptedDelta)) then pure false
      else isNothing <$> (storedId signed >>= maybe (pure Nothing) getDelta)
  where
  retiredActor user retired stamp = any (\{ dot } -> elem dot.actor $ map (\nonce -> writeJSON [ unwrap user, nonce ]) retired) stamp

-- | Keep it, and let the user know on the installations that he uses now. It may also be something from the outbox
-- | of a backup, that has been received long ago.
refuseReplacedInstallation :: TransactionForPeer -> MonadPerspectives Unit
refuseReplacedInstallation transaction@(TransactionForPeer { author, deltas }) = unlessM (isForged transaction) $ unlessM (null <$> unknownDeltas deltas) do
  let user = unschemePerspectivesUser author
  warnSync $ "Refused a transaction from an installation that " <> show user <> " has replaced"
  void $ quarantineTransaction replacedReason transaction
  decisions <- getDecisions user
  void $ send user (content "notice" user decisions) [ transaction ] Nothing

-- | Anyone can say that a transaction comes from an installation of this user; the user must have made its changes.
isForged :: TransactionForPeer -> MonadPerspectives Boolean
isForged (TransactionForPeer { author, deltas }) = any isNothing <$> for own verifyKnown
  where
  own = filter (\(SignedDelta { author: deltaAuthor }) -> unschemePerspectivesUser deltaAuthor == unschemePerspectivesUser author) deltas

unknownDeltas :: Array SignedDelta -> MonadPerspectives (Array SignedDelta)
unknownDeltas = Array.filterA \signed -> storedId signed >>= maybe (pure Nothing) getDelta <#> isNothing

-- | The id under which this delta is or would be in the DeltaStore.
storedId :: SignedDelta -> MonadPerspectives (Maybe String)
storedId (SignedDelta { author, encryptedDelta }) = for (extractDeltaInfo encryptedDelta) \{ resourceKey, resourceVersion } ->
  deltaStoreDocIdWithDeltaId resourceKey resourceVersion author <$> liftAff (computeDeltaId (unwrap author) encryptedDelta)

-----------------------------------------------------------
-- THE RESTORED COPY
-----------------------------------------------------------

foreign import reportRecovery :: String -> Effect Unit

-- | The user goes on with this copy. It replaces the installation that it is a copy of and, if he made
-- | such a decision before, the copies that he went on with then.
beginRecovery :: Maybe String -> MonadPerspectives Unit
beginRecovery openedBackup = do
  me <- unschemePerspectivesUser <$> getPerspectivesUser
  previous <- getInstallation
  known <- knownDecisions me
  before <- getRecovery
  let
    -- When the user chooses between copies, this one has not become something else.
    backupMade = openedBackup <|> case before of
      Just (Recovery { finished, decision: earlier }) | not finished -> readDecision earlier >>= _.backupMade
      _ -> Nothing
  successor <- createCuid
  id <- createCuid
  decidedAt <- currentMillis
  decision <- signDeltaMP $ writeJSON
    ( { id
      , user: unwrap me
      , successor
      , retired: nub $ (previous : retiredBy known) <> map _.successor known
      , backupMade
      , decidedAt
      } :: Decision
    )
  -- In this order: if this gets interrupted in between, the next decision retires both installations.
  rememberDecision me decision
  renewInstallation successor
  peers <- contactedPeers me
  let
    kept = case before of
      Just (Recovery { waiting, lost, contexts, queue, previousQueues }) -> { waiting, lost, contexts, previousQueues: snoc previousQueues queue }
      Nothing -> { waiting: [], lost: [], contexts: [], previousQueues: [ "" ] }
  saveRecovery $ Recovery
    { _id: "recovery"
    , _rev: Nothing
    , decision
    , queue: "_" <> successor
    , previousQueues: kept.previousQueues
    , peers: map newPeer peers
    , waiting: kept.waiting
    , lost: kept.lost
    , offered: []
    , contexts: kept.contexts
    , finished: false
    , announced: 0
    }

newPeer :: String -> PeerProgress
newPeer user = { user, sequence: 1, round: 1, after: Nothing, collected: false, missing: [], offset: 0, requestedAt: Nothing, answered: false }

maxRounds :: Int
maxRounds = 3

-- | Everyone to whom this user has ever sent something, except programs that only collect transactions.
contactedPeers :: UnschemedResourceIdentifier -> MonadPerspectives (Array String)
contactedPeers me = do
  db <- peerDeliveryDatabaseName
  destinations <- nextDestination db "["
  Array.filterA isPeer $ filter (_ /= unwrap me) destinations
  where
  -- Ids are JSON arrays of a peer and a resource key.
  nextDestination :: String -> String -> MonadPerspectives (Array String)
  nextDestination db start = do
    { rows } <- documentsInRangeLimited db start "[\xFFFF" 1
    case head rows >>= \{ id } -> hush (readJSON id) >>= head of
      Nothing -> pure []
      Just peer -> (peer : _) <$> nextDestination db ("[" <> writeJSON peer <> ",\xFFFF")

  isPeer user = do
    let role = userRole user
    exists <- entityExists role
    if not exists then pure false
    else do
      EnumeratedRoleType roleType <- roleType_ role
      cancelled <- role ##> getProperty (EnumeratedPropertyType perspectivesUsersCancelled)
      pure $ roleType == perspectivesUsers && cancelled /= Just (Value "true")

userRole :: String -> RoleInstance
userRole = perspectivesUser2RoleInstance <<< deltaAuthor2ResourceIdentifier <<< PerspectivesUser

-- | To be called at every start. A last request may have been lost, so repeat it.
resumeRecovery :: MonadPerspectives Unit
resumeRecovery = getRecovery >>= case _ of
  Just (Recovery recovery) -> do
    -- The host may not have heard this.
    when recovery.finished $ liftEffect $ reportRecovery "finished"
    saveRecovery $ Recovery recovery { peers = map (\peer -> if peer.answered then peer else peer { requestedAt = Nothing }) recovery.peers }
    lockResources $ Recovery recovery
  Nothing -> pure unit

-- | To be called at every start, because the host may not have heard it.
reportReplaced :: MonadPerspectives Unit
reportReplaced = do
  me <- unschemePerspectivesUser <$> getPerspectivesUser
  replaced <- isRetired <$> knownDecisions me <*> getInstallation
  when replaced $ liftEffect $ reportRecovery "superseded"

-- | Peers can be offline for long. Their message waits for them, but queues are limited.
repeatAfter :: Number
repeatAfter = 6.0 * 60.0 * 60000.0

-- | To be called regularly: does what has to be done next, if there is a connection.
-- | Returns whether there will be more to do.
recoveryStep :: MonadPerspectives Boolean
recoveryStep = exclusively $ getRecovery >>= case _ of
  Just recovery@(Recovery { peers, finished, announced }) | not finished || announced < 2 || not (all _.answered peers) -> do
    system <- getMySystem
    connected <- RoleInstance (buitenRol system) ##> getProperty (EnumeratedPropertyType connectedToAMQPBroker)
    time <- currentMillis
    let due = filter (\peer -> not peer.answered && maybe true (\requested -> time - requested > repeatAfter) peer.requestedAt) peers
    when (connected == Just (Value "true")) do
      -- What the lost installation still had to send goes first: after the request it would be refused.
      { rows } <- postDatabaseName >>= \db -> documentsInDatabase db excludeDocs
      when (null rows) do
        for_ due \peer -> sendRequest peer.user
        -- Again at the end, because until then this copy takes the messages for the lost computer.
        let announcement = if finished then 2 else 1
        when (announced < announcement) do
          tellOwnInstallations
          updateRecovery _ { announced = announcement }
    when (all _.answered peers && not finished) $ finish recovery
    pure true
  _ -> pure false

-- | The lost computer, or another copy, may still work. Then it hears that it has been replaced.
tellOwnInstallations :: MonadPerspectives Unit
tellOwnInstallations = do
  me <- unschemePerspectivesUser <$> getPerspectivesUser
  decisions <- getDecisions me
  void $ send me (content "notice" me decisions) [] Nothing

updateRecovery :: ({ | RecoveryFields } -> { | RecoveryFields }) -> MonadPerspectives Unit
updateRecovery change = getRecovery >>= case _ of
  Just recovery -> saveRecovery $ over Recovery change recovery
  Nothing -> pure unit

type RecoveryFields =
  ( _id :: String
  , _rev :: Maybe String
  , decision :: SignedDelta
  , queue :: String
  , previousQueues :: Array String
  , peers :: Array PeerProgress
  , waiting :: Array String
  , lost :: Array SignedDelta
  , offered :: Array InventoryItem
  , contexts :: Array String
  , finished :: Boolean
  , announced :: Int
  )

updatePeer :: String -> (PeerProgress -> PeerProgress) -> MonadPerspectives Unit
updatePeer user change = updateRecovery \r -> r { peers = map (\peer -> if peer.user == user then change peer else peer) r.peers }

sendRequest :: String -> MonadPerspectives Unit
sendRequest user = getRecovery >>= case _ of
  Just (Recovery { peers, decision }) -> for_ (find (\peer -> peer.user == user) peers) \peer -> do
    me <- unschemePerspectivesUser <$> getPerspectivesUser
    decisions <- flip snoc decision <<< filter (_ /= decision) <$> getDecisions me
    time <- currentMillis
    let addressee = UnschemedResourceIdentifier user
    sent <- try $ send addressee
      (content "request" addressee decisions)
        { decision = _.id <$> readDecision decision, sequence = peer.sequence, after = peer.after, wanted = if peer.collected then peer.missing else [], offset = peer.offset }
      []
      Nothing
    case sent of
      Left e -> warnSync $ "Could not ask " <> user <> " what it knows: " <> show e
      Right _ -> updatePeer user _ { requestedAt = Just time }
  Nothing -> pure unit

handleAnswer :: UnschemedResourceIdentifier -> RecoveryContent -> Array TransactionForPeer -> MonadPerspectives Unit
handleAnswer (UnschemedResourceIdentifier from) answer transactions = getRecovery >>= case _ of
  Just (Recovery { peers, decision }) | Just peer <- find (\p -> p.user == from) peers, not peer.answered, peer.sequence == answer.sequence, answer.decision == (_.id <$> readDecision decision) -> do
    me <- unschemePerspectivesUser <$> getPerspectivesUser
    learnDecisions me answer.decisions
    when answer.served do
      for_ transactions replay
      next <-
        if peer.collected && answer.more then pure $ peer { offset = peer.offset + recordsPerAnswer }
        else if peer.collected then do
          -- Meanwhile the peer may have replaced records by a checkpoint.
          absent <- Array.filterA (map isNothing <<< getDelta) peer.missing
          received <- receivedDeltas
          pure
            if null (difference absent received) || peer.round == maxRounds then peer { answered = true }
            else (newPeer from) { round = peer.round + 1 }
        else do
          needed <- missingItems answer.items
          updateRecovery \r -> r { offered = nubByEq (\a b -> a.id == b.id) $ r.offered <> needed }
          let
            missing = union peer.missing $ map _.id needed
            collected = isNothing answer.next
          pure $ peer { after = answer.next, missing = missing, collected = collected, answered = collected && null missing }
      updatePeer from $ const next { sequence = peer.sequence + 1 }
      if next.answered then do
        infoSync $ from <> " has told what it knows"
        retryWaiting
        getRecovery >>= case _ of
          Just recovery@(Recovery r) | all _.answered r.peers -> finish recovery
          Just recovery@(Recovery r) | r.finished -> lockResources recovery
          _ -> pure unit
      else sendRequest from
  _ -> pure unit

-- | Which of these records we do not have and can still use.
missingItems :: Array InventoryItem -> MonadPerspectives (Array InventoryItem)
missingItems items = do
  received <- receivedDeltas
  Array.filterA (isMissing received) items
  where
  isMissing received { id, resourceKey, version, checkpoint } =
    if elem id received then pure false
    else getDelta id >>= case _ of
      Just _ -> pure false
      Nothing
        | checkpoint -> (version > _) <$> getResourceVersion resourceKey
        | otherwise -> do
            history <- getDeltasForResource resourceKey
            -- Property changes up to our checkpoint have been removed on purpose.
            let boundary = maximum $ map (\(DeltaStoreRecord r) -> r.resourceVersion) $ filter (\(DeltaStoreRecord r) -> r.deltaType == "PropertyCheckpoint") history
            pure $ maybe true (version > _) boundary

-- | The ids of what has been received but could not be executed yet.
receivedDeltas :: MonadPerspectives (Array String)
receivedDeltas = do
  pending <- getAllPendingTransactions
  concat <$> for pending \(PendingTransactionRecord { transaction }) -> catMaybes <$> for (unwrap transaction).deltas storedId

-- | Execute recovered changes. The lost installation has already carried out the actions that follow from them.
-- | Returns whether they have been executed; otherwise they are kept as a pending transaction.
replay :: TransactionForPeer -> MonadPerspectives Boolean
replay transaction@(TransactionForPeer { deltas }) =
  if null deltas then pure true
  else do
    storageSchemes <- gets _.typeToStorage
    newContexts <- catMaybes <$> for deltas (createdContext storageSchemes) >>= Array.filterA (map not <<< entityExists)
    outcome <- try $ withTransactionPriority BackgroundTransaction
      $ runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) do
          AA.modify $ over Transaction _ { isReplaying = true }
          executeTransactionWithOutcome transaction
    id <- pendingTransactionDocId transaction
    let isTogether = length deltas > 1
    done <- case outcome of
      -- The others may be all right.
      Right (Rejected _) | isTogether -> separate id
      Left _ | isTogether -> separate id
      Right (Rejected reason) -> do
        warnSync $ "A recovered change cannot be accepted: " <> reason
        updateRecovery \r -> r { lost = union r.lost deltas }
        removePendingTransactionById id
        pure true
      _ -> settleIncomingTransaction transaction outcome
    created <- Array.filterA entityExists newContexts
    updateRecovery \r -> r
      { waiting = case done, outcome of
          true, _ -> filter (_ /= id) r.waiting
          -- The parts have been stored.
          _, Right (Rejected _) -> filter (_ /= id) r.waiting
          _, Left _ | isTogether -> filter (_ /= id) r.waiting
          _, _ -> union r.waiting [ id ]
      , contexts = union r.contexts $ map unwrap created
      }
    pure done
  where
  separate id = do
    let half = splitAt (length deltas / 2) deltas
    first <- replay $ over TransactionForPeer _ { deltas = half.before } transaction
    second <- replay $ over TransactionForPeer _ { deltas = half.after } transaction
    -- Only now: each part is saved separately, and this can be interrupted in between.
    removePendingTransactionById id
    pure $ first && second

  createdContext storageSchemes (SignedDelta { encryptedDelta }) = case parseIncomingDelta encryptedDelta of
    Right (UniverseContextEnvelope delta) -> addResourceSchemes storageSchemes delta <#> \(UniverseContextDelta { id }) -> Just id
    _ -> pure Nothing

-- | To be called once after the start: a newer PDR may be able to execute what an older one could not.
retryRecovered :: MonadPerspectives Unit
retryRecovered = exclusively $ getRecovery >>= case _ of
  Just (Recovery { finished }) | finished -> retryWaiting
  _ -> pure unit

-- | What one peer sent can depend on what another one knows.
retryWaiting :: MonadPerspectives Unit
retryWaiting = getRecovery >>= case _ of
  Just (Recovery { waiting }) -> do
    results <- for waiting \id -> getPendingTransactionsForResource id >>= case _ of
      Just (PendingTransactionRecord { transaction }) -> replay transaction
      Nothing -> updateRecovery (\r -> r { waiting = filter (_ /= id) r.waiting }) *> pure false
    when (any identity results) retryWaiting
  Nothing -> pure unit

-- | The user can change things again. If all peers have answered, what is still waiting will never fit.
finish :: Recovery -> MonadPerspectives Unit
finish (Recovery { finished, decision }) = do
  me <- unschemePerspectivesUser <$> getPerspectivesUser
  known <- knownDecisions me
  replaced <- isRetired known <$> getInstallation
  -- First the user has to choose with which copy he goes on.
  when (not replaced && null (maybe [] (competitors known) $ readDecision decision)) do
    retryWaiting
    getRecovery >>= case _ of
      Just (Recovery { peers }) -> do
        when (all _.answered peers) $ separateWaiting *> declareLost
        updateRecovery _ { finished = true }
        getRecovery >>= maybe (pure unit) lockResources
        unless finished $ liftEffect $ reportRecovery "finished"
      Nothing -> pure unit

-- | One change that cannot be executed must not hold back others.
separateWaiting :: MonadPerspectives Unit
separateWaiting = do
  waiting <- maybe [] (\(Recovery r) -> r.waiting) <$> getRecovery
  for_ waiting \id -> getPendingTransactionsForResource id >>= case _ of
    Just (PendingTransactionRecord { transaction: transaction@(TransactionForPeer { deltas }) }) | length deltas > 1 -> do
      for_ deltas \delta -> replay $ over TransactionForPeer _ { deltas = [ delta ] } transaction
      removePendingTransactionById id
      updateRecovery \r -> r { waiting = filter (_ /= id) r.waiting }
    _ -> pure unit
  retryWaiting

-- | What still waits, single changes by now, depends on something that nobody knows. It is lost, unless a peer
-- | could use it or this PDR cannot execute it. Then it keeps waiting and nothing can be changed on top of it.
declareLost :: MonadPerspectives Unit
declareLost = getRecovery >>= case _ of
  Just (Recovery { waiting, offered }) -> for_ waiting \id -> getPendingTransactionsForResource id >>= case _ of
    Just (PendingTransactionRecord { transaction: TransactionForPeer { deltas }, missingDeltas }) | not (null missingDeltas) -> do
      ids <- catMaybes <$> for deltas storedId
      received <- receivedKeys id
      let
        isOffered = any (\item -> elem item.id ids) offered
        -- An ordinary message that will be executed later can still bring what is missing.
        canWait = any (flip elem received <<< safeKey <<< _.resourceKey) missingDeltas
      unless isOffered do
        updateRecovery \r -> r { waiting = filter (_ /= id) r.waiting, lost = if canWait then r.lost else union r.lost deltas }
        unless canWait $ removePendingTransactionById id
    _ -> pure unit
  Nothing -> pure unit

-- | The resources that other pending transactions are about, except those that are waiting for recovery too.
receivedKeys :: String -> MonadPerspectives (Array String)
receivedKeys except = do
  waiting <- maybe [] (\(Recovery r) -> r.waiting) <$> getRecovery
  pending <- filter (\(PendingTransactionRecord { _id }) -> _id /= except && not (elem _id waiting)) <$> getAllPendingTransactions
  pure $ pending >>= \(PendingTransactionRecord { transaction }) ->
    catMaybes $ map (\(SignedDelta { encryptedDelta }) -> safeKey <<< _.resourceKey <$> extractDeltaInfo encryptedDelta) (unwrap transaction).deltas

-- | The user does not want to wait any longer. What he shares with those who have not answered stays locked.
continueWithoutUnanswered :: MonadPerspectives Unit
continueWithoutUnanswered = exclusively $ getRecovery >>= case _ of
  Just recovery@(Recovery { finished }) | not finished -> finish recovery
  _ -> pure unit

handleNotice :: UnschemedResourceIdentifier -> RecoveryContent -> Array TransactionForPeer -> MonadPerspectives Unit
handleNotice me message transactions = do
  learnDecisions me message.decisions
  -- The replaced installation keeps its own changes; the others have to show them.
  installation <- getInstallation
  decisions <- knownDecisions me
  when (not $ isRetired decisions installation) $ for_ transactions \transaction -> do
    replaced <- isFromReplacedInstallation transaction
    forged <- isForged transaction
    when (replaced && not forged && unschemePerspectivesUser (unwrap transaction).author == me) $ void $ quarantineTransaction replacedReason transaction

learnDecisions :: UnschemedResourceIdentifier -> Array SignedDelta -> MonadPerspectives Unit
learnDecisions me decisions = do
  verified <- verifiedDecisions me decisions
  for_ verified (rememberDecision me)
  reportReplaced

-----------------------------------------------------------
-- STATUS
-----------------------------------------------------------

type Change = { what :: String, value :: String }

type RecoveryStatus =
  { finished :: Boolean
  , superseded :: Boolean
  -- When the decision was made by which this copy goes on or, if it is superseded, by which it was replaced.
  , decidedAt :: Maybe Number
  , backupMade :: Maybe String
  , peers :: Array { name :: String, answered :: Boolean }
  , competing :: Array Number
  , lost :: Array Change
  , refused :: Array Change
  -- What this version of the PDR cannot execute. What it is about stays locked.
  , stuck :: Array Change
  , contexts :: Array { role :: String, name :: String }
  }

-- | Nothing if this installation has nothing to do with recovery.
recoveryStatus :: MonadPerspectives (Maybe RecoveryStatus)
recoveryStatus = do
  me <- unschemePerspectivesUser <$> getPerspectivesUser
  known <- knownDecisions me
  installation <- getInstallation
  recovery <- getRecovery
  case recovery, find (elem installation <<< _.retired) known of
    _, Just decision -> pure $ Just
      { finished: false, superseded: true, decidedAt: Just decision.decidedAt, backupMade: decision.backupMade, peers: [], competing: [], lost: [], refused: [], stuck: [], contexts: [] }
    Nothing, Nothing -> pure Nothing
    Just (Recovery r), Nothing -> do
      let decision = readDecision r.decision
      peers <- for r.peers \{ user, answered } -> { name: _, answered } <$> userName user
      quarantined <- filter (\(QuarantinedTransaction { reason }) -> reason == replacedReason) <$> getQuarantinedTransactions
      refused <- concat <$> for quarantined \(QuarantinedTransaction { transaction }) ->
        describe =<< unknownDeltas (filter (\(SignedDelta { author }) -> unschemePerspectivesUser author == me) (unwrap transaction).deltas)
      lost <- describe r.lost
      unexecuted <- catMaybes <$> for r.waiting getPendingTransactionsForResource
      stuck <- if r.finished && all _.answered r.peers then describe $ unexecuted >>= \(PendingTransactionRecord { transaction }) -> (unwrap transaction).deltas else pure []
      contexts <- for r.contexts contextName
      pure $ Just
        { finished: r.finished
        , superseded: false
        , decidedAt: _.decidedAt <$> decision
        , backupMade: decision >>= _.backupMade
        , peers
        , competing: map _.decidedAt $ maybe [] (competitors known) decision
        , lost
        , refused
        , stuck
        , contexts: catMaybes contexts
        }
  where
  userName user = do
    names <- for [ identifiableFirstName, identifiableLastName ] \property -> userRole user ##= getProperty (EnumeratedPropertyType property)
    pure case map unwrap $ concat names of
      [] -> user
      parts -> String.joinWith " " parts

  contextName id = do
    let role = buitenRol id
    name <- try $ fst <$> runWriterT (roleType_ (RoleInstance role) # lift >>= flip getReadableName (RoleInstance role))
    pure $ hush name <#> { role, name: _ }

  -- Changes of properties say enough; the others belong to creating and connecting things.
  describe deltas = catMaybes <$> for deltas \(SignedDelta { encryptedDelta }) -> case parseIncomingDelta encryptedDelta of
    Right (RolePropertyEnvelope (RolePropertyDelta { property, values })) -> do
      name <- try $ toReadable property
      pure $ Just { what: typeUri2LocalName_ $ either (const $ unwrap property) unwrap name, value: String.joinWith ", " $ map unwrap values }
    Right (UniverseRoleEnvelope (UniverseRoleDelta { roleType, deltaType })) -> do
      name <- try $ toReadable roleType
      pure $ Just { what: typeUri2LocalName_ $ either (const $ unwrap roleType) unwrap name, value: show deltaType }
    _ -> pure Nothing

currentMillis :: MonadPerspectives Number
currentMillis = liftEffect $ unwrap <<< unInstant <$> now
