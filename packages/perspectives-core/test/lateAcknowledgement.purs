-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.LateAcknowledgement where

import Prelude

import Control.Promise (Promise, fromAff, toAffE)
import Data.Array (filter, length)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff (bracket, supervise)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, throwException)
import Perspectives.AMQP.Stomp (StompClient)
import Perspectives.Authenticate (encryptForRecipients, getMyPublicKey, getMyTransportPublicKey, signDeltaMP)
import Perspectives.CoreTypes (BrokerService, MonadPerspectives, (##=))
import Perspectives.Data.EncodableMap as EM
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.ModelDependencies (identifiableLastName, perspectivesUsers, sysUser, theSystem)
import Perspectives.Names (getMySystem, getUserIdentifier)
import Perspectives.Persistence.API (PouchdbDatabase, withDatabase)
import Perspectives.Persistence.DeltaStore (getDeltasForResource, safeKey)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.PendingTransactionStore (pendingTransactionDatabaseName, pendingTransactionDocId)
import Perspectives.Persistence.ResourceVersionStore (getResourceVersion, resourceVersionDatabaseName)
import Perspectives.PerspectivesState (defaultRuntimeOptions, getPerspectivesUser, setBrokerService, setStompClientFactory)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..))
import Perspectives.ResourceIdentifiers (takeGuid)
import Perspectives.Sync.Causal (currentCausalEpoch)
import Perspectives.Sync.DateTime (SerializableDateTime(..))
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.TransactionForPeer (EncryptedTransactionForPeer(..), currentTransactionForPeer)
import Perspectives.Sync.VersionedDelta (currentDeltaFormatVersion, currentMinReaderVersion, currentUniverseEpoch)
import Perspectives.UnschemedIdentifiers (UnschemedResourceIdentifier(..))
import Simple.JSON (writeJSON)
import Test.PDRInstance (startPDRInstanceFromSnapshotWithHook, testPouchdbUser)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (suite, test)
import Test.Unit.Main (runTest)

foreign import data BrokerHarness :: Type

type Packets =
  { executed :: String
  , blocked :: String
  , storageFailure :: String
  , delayedKey :: String
  , badPayload :: String
  , blockedId :: String
  , failureId :: String
  , versionId :: String
  , initialVersion :: Int
  , executedDelta :: String
  }

type AppliedState =
  { version :: Int
  , values :: Array String
  , executedCopies :: Int
  }

foreign import openBroker :: Effect (Promise BrokerHarness)
foreign import closeBroker :: BrokerHarness -> Effect (Promise Unit)
foreign import brokerService :: BrokerHarness -> BrokerService
foreign import clientFactory :: BrokerHarness -> String -> Effect StompClient
foreign import attachDatabase :: BrokerHarness -> String -> PouchdbDatabase -> Effect Unit
foreign import checkDeliveries :: BrokerHarness -> Packets -> Effect (Promise AppliedState) -> Effect (Promise Unit)

main :: Effect Unit
main = runTest $ suite "Real PDR late AMQP acknowledgement" do
  test "settles before individual acknowledgement and safely redelivers unsettled messages" $
    bracket (toAffE openBroker) (toAffE <<< closeBroker) \harness -> supervise $
      bracket
        ( startPDRInstanceFromSnapshotWithHook (testPouchdbUser "bob")
            defaultRuntimeOptions
            Nothing
            Nothing
            "test/pdr-snapshot/universe/bob"
            do
              setBrokerService $ Just $ brokerService harness
              setStompClientFactory $ clientFactory harness
        )
        _.shutdown
        \pdr -> do
          packets <- runInPDR pdr do
            pendingTransactionDatabaseName >>= \db ->
              withDatabase db $ liftEffect <<< attachDatabase harness "pending"
            resourceVersionDatabaseName >>= \db ->
              withDatabase db $ liftEffect <<< attachDatabase harness "versions"
            makePackets
          let
            readState = fromAff $ runInPDR pdr do
              role <- RoleInstance <<< unwrap <$> getPerspectivesUser
              values <- role ##= getProperty (EnumeratedPropertyType identifiableLastName)
              let resourceKey = unwrap role <> "#" <> identifiableLastName
              version <- getResourceVersion resourceKey
              history <- getDeltasForResource resourceKey
              pure
                { version
                , values: unwrap <$> values
                , executedCopies: length $ filter
                    (\(DeltaStoreRecord r) -> (unwrap r.signedDelta).encryptedDelta == packets.executedDelta)
                    history
                }
          toAffE $ checkDeliveries harness packets readState

makePackets :: MonadPerspectives Packets
makePackets = do
  role <- getUserIdentifier
  storageRole <- unwrap <$> getPerspectivesUser
  system <- getMySystem
  let resourceKey = storageRole <> "#" <> identifiableLastName
  initialVersion <- getResourceVersion resourceKey
  mkey <- getMyTransportPublicKey
  key <- case mkey of
    Nothing -> liftEffect $ throwException $ error "The Bob snapshot needs a transport key"
    Just key -> pure key
  msigningKey <- getMyPublicKey
  signingKey <- case msigningKey of
    Nothing -> liftEffect $ throwException $ error "The Bob snapshot needs a signing key"
    Just key -> pure key
  let
    recipients = [ { recipient: "bob", transportKey: key } ]
    make version value = do
      signed@(SignedDelta { author }) <- signDeltaMP $ writeJSON
        { deltaFamily: "RolePropertyDelta"
        , deltaFormatVersion: currentDeltaFormatVersion
        , minReaderVersion: currentMinReaderVersion
        , universeEpoch: currentUniverseEpoch
        , id: takeGuid storageRole
        , roleType: perspectivesUsers
        , property: identifiableLastName
        , values: [ Value value ]
        , subject: sysUser
        , subjectKind: "ENR"
        , deltaType: "SetProperty"
        , resourceKey
        , resourceVersion: version
        , provenance:
            { subjectInstance: takeGuid role
            , subjectInstanceType: sysUser
            , evaluationContext: takeGuid system
            , evaluationContextType: theSystem
            , objectInstance: takeGuid role
            , objectInstanceType: sysUser
            }
        , causal:
            { epoch: currentCausalEpoch
            , dot: { actor: writeJSON [ "bob", "late-ack-" <> value ], counter: 1 }
            , context: ([] :: Array { actor :: String, counter :: Int })
            }
        }
      let
        publicKeys = EM.singleton author { key: signingKey, transportKey: key, deltas: [] }
        transaction = currentTransactionForPeer
          { author
          , perspectivesSystem: ContextInstance system
          , timeStamp: SerializableDateTime bottom
          , deltas: [ signed ]
          , publicKeys
          }
        envelope payload = do
          encrypted <- liftAff $ encryptForRecipients payload recipients
          let
            encryptedDeltas = encrypted
              { wrappedKeys = encrypted.wrappedKeys <#> \wrapped ->
                  wrapped { recipient = UnschemedResourceIdentifier wrapped.recipient }
              }
          pure $ writeJSON $ EncryptedTransactionForPeer
            { author
            , perspectivesSystem: ContextInstance system
            , timeStamp: SerializableDateTime bottom
            , encryptedDeltas
            , publicKeys
            }
      packet <- envelope $ writeJSON transaction
      badPayload <- envelope "not a transaction"
      pendingId <- pendingTransactionDocId transaction
      pure { packet, badPayload, pendingId, signed }
  executed <- make (initialVersion + 1) "late-ack-executed"
  blocked <- make (initialVersion + 4) "late-ack-blocked"
  storageFailure <- make (initialVersion + 6) "late-ack-storage-failure"
  delayedKey <- make (initialVersion + 2) "late-ack-key-restored"
  pure
    { executed: executed.packet
    , blocked: blocked.packet
    , storageFailure: storageFailure.packet
    , delayedKey: delayedKey.packet
    , badPayload: executed.badPayload
    , blockedId: blocked.pendingId
    , failureId: storageFailure.pendingId
    , versionId: safeKey resourceKey
    , initialVersion
    , executedDelta: (unwrap executed.signed).encryptedDelta
    }
