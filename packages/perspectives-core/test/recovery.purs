-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

-- | The rules of docsources/recovery.md that decide which installation may change what. The whole
-- | protocol is tested by test:m7 of mycontexts-desktop.
module Test.Recovery where

import Prelude

import Control.Monad.Error.Class (try)
import Control.Monad.Trans.Class (lift)
import Data.Array (null)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (over, unwrap)
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Perspectives.Deltas (historyForPeer, savePeerTransactionInOutgoingPost)
import Perspectives.Persistence.DeltaStore (safeKey)
import Perspectives.Persistence.RecoveryStore (Decision, Recovery(..), activeSuccessors, competitors, isRetired, lockResources, rememberDecision)
import Perspectives.Persistence.ResourceVersionStore (incrementResourceVersion, setResourceVersion)
import Perspectives.Representation.InstanceIdentifiers (PerspectivesUser(..))
import Perspectives.Sync.Recovery (isFromReplacedInstallation)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.TransactionForPeer (TransactionForPeer(..))
import Perspectives.UnschemedIdentifiers (UnschemedResourceIdentifier(..))
import Simple.JSON (writeJSON)
import Test.BindingReplacement as Binding
import Test.PeerDelivery (destination, packet, propertyKey)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

decision :: String -> String -> Array String -> Decision
decision id successor retired = { id, user: "dora", successor, retired, backupMade: Nothing, decidedAt: 0.0 }

recovery :: Recovery
recovery = Recovery
  { _id: "recovery"
  , _rev: Nothing
  , decision: SignedDelta { author: PerspectivesUser "dora", encryptedDelta: "", signature: Nothing }
  , queue: ""
  , previousQueues: []
  , peers: []
  , waiting: []
  , lost: []
  , offered: []
  , contexts: []
  , finished: true
  , announced: 2
  }

theSuite :: TestSuite
theSuite = suite "Recovery after losing a computer" do
  test "decisions compete until one of them settles which copy goes on" do
    let
      first = decision "1" "b" [ "a" ]
      second = decision "2" "c" [ "a" ]
      choice = decision "3" "d" [ "a", "b", "c" ]
      later = decision "4" "e" [ "d" ]
    equal [ second ] $ competitors [ first, second ] first
    equal [ first ] $ competitors [ second, first ] second
    equal [ "b", "c" ] $ activeSuccessors [ first, second ]
    for_ [ first, second, choice ] \one -> assert "The choice has settled it" $ null $ competitors [ choice, second, first ] one
    equal [ "e" ] $ activeSuccessors [ later, first, choice, second ]
    assert "It does not matter in which order decisions arrive" $ isRetired [ later, first ] "d" && isRetired [ first, later ] "d"

  test "no new version is made of what a silent peer was sent" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      encrypted <- packet
      lift $ savePeerTransactionInOutgoingPost destination "sent" encrypted [ Binding.visiblePropertyDelta ]
      let peer = { user: safeKey $ unwrap destination, sequence: 1, round: 1, after: Nothing, collected: false, missing: [], offset: 0, requestedAt: Nothing, answered: false }
      lift $ lockResources $ over Recovery _ { peers = [ peer ] } recovery
      shared <- lift $ try $ incrementResourceVersion propertyKey
      other <- lift $ try $ incrementResourceVersion "another#property"
      lift $ lockResources $ over Recovery _ { peers = [ peer { answered = true } ] } recovery
      later <- lift $ try $ incrementResourceVersion propertyKey
      liftAff do
        assert "It is shared with the peer" $ isLeft shared
        assert "The peer knows nothing of this" $ not $ isLeft other
        assert "The peer has answered" $ not $ isLeft later

  test "no version is used again that a peer has seen but that cannot be executed here" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let item own = { id: "record", resourceKey: safeKey propertyKey, version: 7, checkpoint: false, own }
      lift $ setResourceVersion propertyKey 5
      lift $ lockResources $ over Recovery _ { offered = [ item true ] } recovery
      unknown <- lift $ try $ incrementResourceVersion propertyKey
      lift $ setResourceVersion propertyKey 7
      executed <- lift $ try $ incrementResourceVersion propertyKey
      lift $ setResourceVersion "another#property" 1
      lift $ lockResources $ over Recovery _ { offered = [] } recovery
      liftAff do
        assert "Version 6 and 7 may have been used by the lost computer" $ isLeft unknown
        assert "Version 8 is new" $ not $ isLeft executed

  test "transactions of a replaced installation are recognised, also from an older runtime" $
    Binding.withFixture Binding.newRemotePeer [] [] do
      let dora = UnschemedResourceIdentifier "dora"
      template <- lift $ historyForPeer 0 0 []
      let
        from installation deltas = over TransactionForPeer _ { author = PerspectivesUser "dora", installation = installation, deltas = deltas } template
        stamped nonce = SignedDelta
          { author: PerspectivesUser "dora"
          , signature: Nothing
          , encryptedDelta: writeJSON
              { resourceKey: "a#b"
              , resourceVersion: 1
              , deltaType: "SetProperty"
              , causal: { epoch: "perspectives-causal-1", dot: { actor: writeJSON [ "dora", nonce ], counter: 1 }, context: [] :: Array { actor :: String, counter :: Int } }
              }
          }
      before <- lift $ isFromReplacedInstallation $ from (Just "a") []
      lift $ rememberDecision dora $ SignedDelta { author: PerspectivesUser "dora", signature: Nothing, encryptedDelta: writeJSON $ decision "1" "b" [ "a" ] }
      after <- lift $ isFromReplacedInstallation $ from (Just "a") []
      successor <- lift $ isFromReplacedInstallation $ from (Just "b") [ stamped "a" ]
      older <- lift $ isFromReplacedInstallation $ from Nothing [ stamped "a" ]
      current <- lift $ isFromReplacedInstallation $ from Nothing [ stamped "b" ]
      liftAff $ equal [ false, true, false, true, false ] [ before, after, successor, older, current ]
