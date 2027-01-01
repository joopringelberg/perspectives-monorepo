-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

-- | What an installation remembers about the replacement of lost installations; see docsources/recovery.md.
-- | It is kept in the causal database, next to the installation nonce that it is about.
module Perspectives.Persistence.RecoveryStore
  ( Decision
  , InventoryItem
  , PeerProgress
  , Recovery(..)
  , activeSuccessors
  , competitors
  , getDecisions
  , getInstallation
  , getRecovery
  , isRefusal
  , isRetired
  , knownDecisions
  , lockResources
  , queueInUse
  , queuesInUseBefore
  , readDecision
  , rememberDecision
  , refuseLockedResource
  , renewInstallation
  , retiredBy
  , saveRecovery
  , unanswered
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array (any, catMaybes, concatMap, elem, filter, intersect, nub, null, snoc)
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, unwrap)
import Data.String (take)
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Exception (Error, error, message)
import Perspectives.CoreTypes (MonadPerspectives)
import Perspectives.Persistence.API (addDocument_, documentsInRangeLimited, tryGetDocument_)
import Perspectives.Persistence.CausalStore (CausalInstallationDoc(..), causalDatabaseName, ensureCausalEpoch)
import Perspectives.Persistence.DeltaStore (baseRoleInstanceSafeKey, safeKey)
import Perspectives.Persistence.State (getSystemIdentifier)
import Perspectives.PerspectivesState (getCurrentLanguage)
import Perspectives.Sync.Causal (currentCausalEpoch)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.UnschemedIdentifiers (UnschemedResourceIdentifier(..))
import Simple.JSON (class ReadForeign, class WriteForeign, readJSON, writeJSON)

-----------------------------------------------------------
-- DECISIONS
-----------------------------------------------------------

-- | The signed content by which a user replaces installations. `successor` and `retired` are installation
-- | nonces, as in causal stamps.
type Decision =
  { id :: String
  , user :: String
  , successor :: String
  , retired :: Array String
  , backupMade :: Maybe String
  , decidedAt :: Number
  }

newtype DecisionsDoc = DecisionsDoc { _id :: String, _rev :: Maybe String, decisions :: Array SignedDelta }

derive newtype instance ReadForeign DecisionsDoc
derive newtype instance WriteForeign DecisionsDoc

-- | The caller must have verified the signature.
readDecision :: SignedDelta -> Maybe Decision
readDecision (SignedDelta { encryptedDelta }) = hush $ readJSON encryptedDelta

decisionsId :: UnschemedResourceIdentifier -> String
decisionsId (UnschemedResourceIdentifier user) = "replaced:" <> safeKey user

-- | The decisions of this user, as he signed them.
getDecisions :: UnschemedResourceIdentifier -> MonadPerspectives (Array SignedDelta)
getDecisions user = do
  db <- causalDatabaseName
  existing <- tryGetDocument_ db (decisionsId user)
  pure $ maybe [] (\(DecisionsDoc { decisions }) -> decisions) existing

knownDecisions :: UnschemedResourceIdentifier -> MonadPerspectives (Array Decision)
knownDecisions user = catMaybes <<< map readDecision <$> getDecisions user

rememberDecision :: UnschemedResourceIdentifier -> SignedDelta -> MonadPerspectives Unit
rememberDecision user decision = do
  db <- causalDatabaseName
  existing <- tryGetDocument_ db (decisionsId user)
  let
    DecisionsDoc doc = case existing of
      Just found -> found
      Nothing -> DecisionsDoc { _id: decisionsId user, _rev: Nothing, decisions: [] }
  when (not $ elem decision doc.decisions)
    $ void
    $ addDocument_ db (DecisionsDoc doc { decisions = snoc doc.decisions decision }) doc._id

retiredBy :: Array Decision -> Array String
retiredBy = nub <<< concatMap _.retired

isRetired :: Array Decision -> String -> Boolean
isRetired decisions installation = elem installation (retiredBy decisions)

activeSuccessors :: Array Decision -> Array String
activeSuccessors decisions = nub $ filter (not <<< isRetired decisions) $ map _.successor decisions

-- | The other decisions that replace the same installation, as long as no decision settles which one holds.
competitors :: Array Decision -> Decision -> Array Decision
competitors decisions decision =
  if isRetired decisions decision.successor then []
  else filter
    ( \other -> other.successor /= decision.successor
        && not (isRetired (snoc decisions decision) other.successor)
        && not (null $ intersect other.retired decision.retired)
    )
    decisions

-----------------------------------------------------------
-- THIS INSTALLATION
-----------------------------------------------------------

getInstallation :: MonadPerspectives String
getInstallation = ensureCausalEpoch

-- | From now on this is another installation: it signs with a new nonce, so that it cannot repeat a causal
-- | counter of the installation that it was copied from.
renewInstallation :: String -> MonadPerspectives Unit
renewInstallation installation = do
  db <- causalDatabaseName
  existing <- tryGetDocument_ db "installation"
  let
    revision = case existing of
      Just (CausalInstallationDoc { _rev }) -> _rev
      Nothing -> Nothing
  void $ addDocument_ db (CausalInstallationDoc { _id: "installation", _rev: revision, epoch: currentCausalEpoch, installation }) "installation"

-- | How far a peer has told what he knows. First the pages of his inventory are collected (`after` is the
-- | last id of the previous page); then the `missing` records are fetched, from `offset`.
-- | If some of them have not come, everything starts again in a next `round`.
-- | `sequence` numbers the requests: an answer to an earlier one is ignored.
type PeerProgress =
  { user :: String
  , sequence :: Int
  , round :: Int
  , after :: Maybe String
  , collected :: Boolean
  , missing :: Array String
  , offset :: Int
  , requestedAt :: Maybe Number
  , answered :: Boolean
  }

-- | A record in the DeltaStore of a peer. `own` tells that the user made it himself.
type InventoryItem = { id :: String, resourceKey :: String, version :: Int, checkpoint :: Boolean, own :: Boolean }

newtype Recovery = Recovery
  { _id :: String
  , _rev :: Maybe String
  , decision :: SignedDelta
  -- What this copy adds to the name of the queue, so that it does not share one with the lost computer.
  , queue :: String
  -- What was added to the names of the queues that it used before.
  , previousQueues :: Array String
  , peers :: Array PeerProgress
  -- Pending transactions with recovered changes that could not be executed yet.
  , waiting :: Array String
  -- Recovered changes that can never be executed.
  , lost :: Array SignedDelta
  -- What peers knew and this copy did not.
  , offered :: Array InventoryItem
  -- The contexts that came back.
  , contexts :: Array String
  -- The user can change things again, except for what he shares with peers who have not answered.
  , finished :: Boolean
  -- How often the other installations of the user have been told.
  , announced :: Int
  }

derive instance Newtype Recovery _
derive newtype instance ReadForeign Recovery
derive newtype instance WriteForeign Recovery

getRecovery :: MonadPerspectives (Maybe Recovery)
getRecovery = do
  db <- causalDatabaseName
  tryGetDocument_ db "recovery"

saveRecovery :: Recovery -> MonadPerspectives Unit
saveRecovery (Recovery recovery) = do
  db <- causalDatabaseName
  existing <- getRecovery
  void $ addDocument_ db (Recovery recovery { _id = "recovery", _rev = existing >>= _._rev <<< unwrap }) "recovery"

unanswered :: Recovery -> Array String
unanswered (Recovery { peers }) = map _.user $ filter (not <<< _.answered) peers

-- | The queue that this installation listens to.
queueInUse :: String -> MonadPerspectives String
queueInUse queueId = maybe queueId (\(Recovery { queue }) -> queueId <> queue) <$> getRecovery

-- | The queues that may still have messages for this installation.
queuesInUseBefore :: String -> MonadPerspectives (Array String)
queuesInUseBefore queueId = maybe [] (\(Recovery { previousQueues }) -> map (queueId <> _) previousQueues) <$> getRecovery

type Locks = { peers :: Array String, items :: Array InventoryItem }

foreign import setLocks :: Locks -> Effect Unit
foreign import getLocks :: Effect Locks

-- | After a recovery, no new version can be made of
-- | * what is shared with peers who have not answered, because they can know versions that we do not know;
-- | * a resource of which a peer has a later version by this user that could not be executed here.
lockResources :: Recovery -> MonadPerspectives Unit
lockResources recovery@(Recovery { finished, offered }) = liftEffect $ setLocks
  if finished then { peers: unanswered recovery, items: filter _.own offered }
  else { peers: [], items: [] }

-- | Throws if no new version can be made of this resource, of which we have the given version.
refuseLockedResource :: String -> Int -> MonadPerspectives Unit
refuseLockedResource resourceKey version = liftEffect getLocks >>= \{ peers, items } -> do
  when (any (\item -> item.version > version && item.resourceKey == safeKey resourceKey) items)
    $ refuse unusableText
  unless (null peers) do
    db <- (_ <> "_peerdelivery") <$> getSystemIdentifier
    let role = baseRoleInstanceSafeKey (safeKey resourceKey)
    for_ peers \user -> do
      -- Ids are JSON arrays of a peer and a resource key; see PeerDeliveryStore.
      let prefix = "[" <> writeJSON (safeKey user) <> ",\"" <> role
      { rows } <- documentsInRangeLimited db prefix (prefix <> "#\xFFFF") 50
      when (any (\{ id } -> id == prefix <> "\"]" || startsWithRole prefix id) rows)
        $ refuse unansweredText
  where
  startsWithRole prefix id = id > prefix <> "#" && id < prefix <> "#\xFFFF"

  refuse text = do
    language <- getCurrentLanguage
    throwError $ error $ if take 2 language == "nl" then text.nl else text.en

type Text = { nl :: String, en :: String }

unansweredText :: Text
unansweredText =
  { nl: "Dit deelt u met iemand die nog niet heeft verteld wat er is gebeurd sinds u uw computer kwijtraakte. Tot dan kunt u het niet wijzigen."
  , en: "This is shared with someone who has not yet told what has happened since you lost your computer. Until then, it cannot be changed."
  }

unusableText :: Text
unusableText =
  { nl: "U hebt dit gewijzigd voordat u uw computer kwijtraakte, maar deze versie van MyContexts kan die wijziging niet terugzetten. Daarom kunt u het nu niet wijzigen."
  , en: "You changed this before you lost your computer, but this version of MyContexts cannot put that change back. Therefore, it cannot be changed now."
  }

-- | Whether something was refused by refuseLockedResource.
isRefusal :: Error -> Boolean
isRefusal e = elem (message e) [ unansweredText.nl, unansweredText.en, unusableText.nl, unusableText.en ]
