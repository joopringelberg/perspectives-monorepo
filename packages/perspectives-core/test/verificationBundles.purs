-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.VerificationBundles where

import Prelude

import Control.Monad.AvarMonadAsk as AA
import Control.Monad.Error.Class (try)
import Control.Monad.Reader (mapReaderT)
import Control.Monad.Trans.Class (lift)
import Crypto.Subtle.Constants.EC (ecdsa, p384)
import Crypto.Subtle.Key.Generate (ec, generateKeyPair)
import Crypto.Subtle.Key.Types (CryptoKeyPair(..), exportKey, jwk, sign, verify)
import Data.Either (Either(..), isLeft)
import Data.Array (concat, elem, filter, reverse)
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (over, unwrap)
import Data.String (Pattern(..), Replacement(..), contains)
import Data.String as String
import Data.Tuple (Tuple(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception as Exception
import Foreign.Object as Object
import Perspectives.Authenticate (signDelta)
import Perspectives.Assignment.Update (shipPropertyDelta)
import Perspectives.Assignment.SerialiseAsDeltas (serialisedAsDeltasFor_)
import Perspectives.Checking.PropertyProvenance (findPropertyProvenance)
import Perspectives.CoreTypes (MonadPerspectivesTransaction, (##=))
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.Data.EncodableMap as EM
import Perspectives.Deltas (addPropertyAuthorityBundle, addPublicKeysToTransaction, addStoredDeltas, addStoredDeltaForInitialVisibility)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.ModelDependencies as DEP
import Perspectives.Persistence.ResourceVersionStore (resetResourceVersion)
import Perspectives.Persistence.DeltaStore (getDeltasForResource, storeDeltaFromSignedDelta)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.Types (withoutResourceRepair)
import Perspectives.Persistent (entityExists, getPerspectRol)
import Perspectives.PerspectivesState (defaultRuntimeOptions, getPerspectivesUser)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getEnumeratedRole)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), StateSpec(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..), StateIdentifier(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Sync.Causal (currentCausalEpoch)
import Perspectives.Sync.ConstructionHistory (getRoleBaselineHistory)
import Perspectives.Sync.DateTime (SerializableDateTime(..))
import Perspectives.Sync.DeltaInTransaction (DeltaInTransaction(..))
import Perspectives.Sync.HandleTransaction (TransactionOutcome(..), executeTransaction, executeTransactionWithOutcome, verifyTransaction)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.StrippedDelta (stripResourceSchemes)
import Perspectives.Sync.VersionedDelta (DeltaEnvelope(..), currentMinReaderVersion, currentUniverseEpoch, parseIncomingDelta, signVersionedDelta)
import Perspectives.TypesForDeltas (ContextDelta(..), ContextDeltaType(..), RoleBindingDelta(..), RoleBindingDeltaType(..), RolePropertyDelta(..), RolePropertyDeltaType(..), UniverseRoleDelta(..), UniverseRoleDeltaType(..))
import Perspectives.Sync.Transaction (PublicKeyInfo, Transaction(..))
import Perspectives.Sync.TransactionForPeer (TransactionForPeer(..), currentTransactionForPeer, deduplicatePublicKeys, removeUnusedPublicKeys, withoutPredefinedContextScaffolding)
import Perspectives.RunMonadPerspectivesTransaction (runSterileTransaction)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.UnschemedIdentifiers (unschemePerspectivesUser)
import Simple.JSON (readJSON, unsafeStringify, write, writeJSON)
import Test.BindingReplacement as Binding
import Test.PDRInstance (noBus, snapshotExists, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)
import Unsafe.Coerce (unsafeCoerce)

main :: Effect Unit
main = runTest do
  theSuite
  keyBootstrapSuite

keyBootstrapSuite :: TestSuite
keyBootstrapSuite = suite "Signed identity-key bootstrap" do
  test "requires and replays Initializer=me evidence before keys, even in reversed wire order" do
    let snapshot user = "test/pdr-snapshot/universe/" <> user
    for_ [ "alice", "bob" ] \user -> do
      exists <- snapshotExists (snapshot user)
      assert ("The isolated " <> user <> " snapshot is required") exists
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus (snapshot "alice") \alice ->
      withPDRCached (testPouchdbUser "bob") defaultRuntimeOptions Nothing noBus (snapshot "bob") \bob -> do
        { complete, incomplete, proof, identity, expected } <- runInPDR alice $ runSterileTransaction do
          author <- lift getPerspectivesUser
          let
            identity = perspectivesUser2RoleInstance author
            properties = map EnumeratedPropertyType [ DEP.perspectivesUsersPublicKey, DEP.perspectivesUsersTransportPublicKey ]
          initializer <- lift $ CR <$> toStable (CalculatedRoleType "model://perspectives.domains#System$TheWorld$Initializer")
          expected <- lift $ for properties \property -> do
            values <- identity ##= getProperty property
            pure { property, values }
          signed <- for expected \{ property, values } -> do
            provenance <- lift $ findPropertyProvenance author initializer identity property [ SetPropertyValue ]
            liftAff $ assert "The actual Initializer=me key write must have signed provenance" $ isJust provenance
            let resourceKey = unwrap identity <> "#" <> unwrap property
            delta <- signVersionedDelta $ stripResourceSchemes $ RolePropertyDelta
              { id: identity
              , roleType: EnumeratedRoleType DEP.perspectivesUsers
              , property
              , deltaType: SetProperty
              , values
              , subject: initializer
              , resourceKey
              , resourceVersion: 1
              , provenance
              }
            lift $ storeDeltaFromSignedDelta delta
            pure { delta, provenance }
          proof <- case signed of
            [ { provenance: Just witness }, _ ] -> pure witness
            _ -> liftEffect $ Exception.throwException $ Exception.error "Missing key-write witness"
          baseline <- lift $ getRoleBaselineHistory identity
          keyHistory <- lift $ concat <$> for properties (\property -> getDeltasForResource $ unwrap identity <> "#" <> unwrap property)
          input <- AA.get
          Transaction output <- lift $ addPublicKeysToTransaction $
            over Transaction (\t -> t { deltas = map (\{ delta } -> DeltaInTransaction { users: [], delta }) signed }) input
          let
            packet = currentTransactionForPeer
              { author
              , perspectivesSystem: ContextInstance "def:#key-bootstrap-test"
              , timeStamp: SerializableDateTime bottom
              , deltas: map _.delta signed
              , publicKeys: output.publicKeys
              }
            complete = withoutPredefinedContextScaffolding $ over TransactionForPeer
              (\t -> t { publicKeys = map (\info -> info { deltas = reverse info.deltas }) t.publicKeys })
              packet
            incomplete = over TransactionForPeer
              ( \t -> t
                  { publicKeys = map
                      (\info -> info { deltas = map (\(DeltaStoreRecord r) -> r.signedDelta) (baseline <> keyHistory) })
                      t.publicKeys
                  }
              )
              packet
          pure { complete, incomplete, proof, identity, expected }
        runInPDR bob do
          exists <- entityExists proof.subjectInstance
          liftAff $ assert "The receiver must initially lack the sender's Persons witness" $ not exists
          failure <- try $ withoutResourceRepair $ runSterileTransaction $ executeTransactionWithOutcome incomplete
          liftAff case failure of
            Left err -> assert "Missing signed authority must still fail authorization" $
              contains (Pattern "Signed property provenance could not be established") (Exception.message err)
            Right outcome -> assert ("An incomplete bundle must not execute: " <> show outcome) false
          outcome <- withoutResourceRepair $ runSterileTransaction $ executeTransactionWithOutcome complete
          liftAff case outcome of
            Executed -> pure unit
            _ -> assert ("The complete key bundle must execute: " <> show outcome) false
          restored <- entityExists proof.subjectInstance
          liftAff $ assert "The key bundle must construct the missing Persons witness" restored
          for_ expected \{ property, values } -> do
            received <- identity ##= getProperty property
            liftAff $ equal values received

theSuite :: TestSuite
theSuite = suite "Verification bundle identities" do
  for_ [ false, true ] \authorOnly ->
    test ("snapshot export respects perspective authoronly=" <> show authorOnly) $
      withSigningFixture true \_ -> do
        lift do
          EnumeratedRole subject <- getEnumeratedRole Binding.userType
          let
            setAuthorOnly (Perspective p) = Perspective p
              { authorOnly = if p.id == unwrap Binding.visibleType then authorOnly else p.authorOnly }
          void $ cacheInDomeinFile Binding.userType $ EnumeratedRole subject
            { perspectives = map setAuthorOnly subject.perspectives }
        serialisedAsDeltasFor_ Binding.contextId Binding.userId (ENR Binding.userType) false
        Transaction { deltas } <- AA.get
        let sent = map (_.delta <<< unwrap) deltas
        liftAff do
          assert "The visible object baseline must follow perspective exportability" $
            elem (Binding.roleDelta Binding.visibleId) sent == not authorOnly
          assert "The visible property baseline must follow perspective exportability" $
            elem Binding.visiblePropertyDelta sent == not authorOnly

  test "captures provenance without recipients and preserves it when history is exported later" $
    withSigningFixture true \_ -> do
      grantVisibleProperty
      lift do
        AA.modify \state -> state { perspectivesUser = PerspectivesUser $ unwrap Binding.localPeer }
        PerspectRol actor <- getPerspectRol Binding.userId
        void $ cacheEntity Binding.userId $ PerspectRol actor { binding = Just Binding.localPeer }
      filling <- signAuthorityBinding Binding.userId Binding.localPeer
      lift $ storeDeltaFromSignedDelta filling
      AA.modify $ over Transaction \t -> t { deltas = [] }
      shipPropertyDelta [] $ Left $ RolePropertyDelta
        { id: Binding.visibleId
        , roleType: Binding.visibleType
        , property: Binding.visibleProperty
        , deltaType: SetProperty
        , values: [ Value "updated" ]
        , subject: ENR Binding.userType
        , resourceKey: unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty
        , resourceVersion: 2
        , provenance: Nothing
        }
      Transaction { deltas: immediate } <- AA.get
      liftAff $ equal [] immediate
      records <- lift $ getDeltasForResource (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty)
      case filter (\(DeltaStoreRecord record) -> record.resourceVersion == 2) records of
        [ record@(DeltaStoreRecord { signedDelta }) ] -> do
          case parseIncomingDelta (unwrap signedDelta).encryptedDelta of
            Right (RolePropertyEnvelope (RolePropertyDelta property)) -> do
              let
                RolePropertyDelta expected = stripResourceSchemes $ RolePropertyDelta property
                  { provenance = Just
                      { subjectInstance: Binding.userId
                      , subjectInstanceType: Binding.userType
                      , evaluationContext: Binding.contextId
                      , evaluationContextType: Binding.contextType
                      , objectInstance: Binding.visibleId
                      , objectInstanceType: Binding.visibleType
                      }
                  }
              liftAff $ equal expected.provenance property.provenance
            _ -> liftAff $ assert "The stored write must be a property delta" false
          addStoredDeltas [ Binding.newRemotePeer ] [ record ]
          Transaction { deltas } <- AA.get
          let sent = map (_.delta <<< unwrap) deltas
          liftAff do
            assert "Export must preserve the original signed write" $ elem signedDelta sent
            assert "The original write must be signed" $ isJust (unwrap signedDelta).signature
            assert "Export must include the deferred authority evidence" $ elem filling sent
        _ -> liftAff $ assert "The write must be stored even without recipients" false

  for_ [ "stored export", "initial visibility", "forwarding", "checkpoint" ] \mode ->
    test ("includes signed property authority for " <> mode) $
      withSigningFixture true \_ -> do
        lift do
          PerspectRol actor <- getPerspectRol Binding.userId
          void $ cacheEntity Binding.userId $ PerspectRol actor { binding = Just Binding.localPeer }
          PerspectRol storage <- getPerspectRol Binding.visibleId
          void $ cacheEntity Binding.visibleId $ PerspectRol storage { binding = Just Binding.hiddenId }
        filling <- signAuthorityBinding Binding.userId Binding.localPeer
        unrelatedBinding <- signAuthorityBinding Binding.visibleId Binding.hiddenId
        signed <- signPropertyWithProvenance Binding.userId
        outgoing <-
          if mode /= "checkpoint" then pure signed
          else do
            payload <- case readJSON (unwrap signed).encryptedDelta of
              Left errors -> liftEffect $ Exception.throwException $ Exception.error $ show errors
              Right object -> pure object
            signDelta $ writeJSON $
              Object.insert "historyCheckpoint"
                (write { beforeValues: ([] :: Array Value), winner: signed })
                (Object.insert "deltaFormatVersion" (write 3) payload)
        lift $ for_ [ filling, unrelatedBinding, outgoing ] storeDeltaFromSignedDelta
        records <- lift $ getDeltasForResource (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty)
        AA.modify $ over Transaction \t -> t { deltas = [] }
        let recipients = [ Binding.newRemotePeer ]
        case mode of
          "stored export" -> addStoredDeltas recipients records
          "initial visibility" -> for_ records $ addStoredDeltaForInitialVisibility recipients
          "checkpoint" -> for_ records $ addStoredDeltaForInitialVisibility recipients
          _ -> shipPropertyDelta recipients (Right outgoing)
        Transaction { deltas } <- AA.get
        let
          sent = map (_.delta <<< unwrap) deltas
          expected =
            [ outgoing
            , filling
            , Binding.contextDelta
            , Binding.externalLinkDelta
            , Binding.roleDelta Binding.externalId
            , Binding.roleDelta Binding.userId
            , Binding.membershipDelta Binding.userId
            , Binding.roleDelta Binding.localPeer
            , Binding.membershipDelta Binding.localPeer
            , Binding.roleDelta Binding.visibleId
            , Binding.membershipDelta Binding.visibleId
            ]
        liftAff do
          for_ expected \delta -> assert ("Missing authority record for " <> mode) $ elem delta sent
          assert "The property delta must retain its signature" $ isJust (unwrap outgoing).signature
          for_ deltas \(DeltaInTransaction delta) -> equal recipients delta.users
          assert "The storage role's unused outgoing binding must not be disclosed" $ not $ elem unrelatedBinding sent
          assert "Unrelated private roles must not be disclosed" $ not $ elem (Binding.roleDelta Binding.hiddenId) sent

  test "includes traversed object bindings but stops at the property storage" $
    withSigningFixture true \_ -> do
      lift do
        PerspectRol object <- getPerspectRol Binding.hiddenId
        void $ cacheEntity Binding.hiddenId $ PerspectRol object { binding = Just Binding.visibleId }
        PerspectRol storage <- getPerspectRol Binding.visibleId
        void $ cacheEntity Binding.visibleId $ PerspectRol storage { binding = Just Binding.externalId }
      traversed <- signAuthorityBinding Binding.hiddenId Binding.visibleId
      unused <- signAuthorityBinding Binding.visibleId Binding.externalId
      lift $ for_ [ traversed, unused ] storeDeltaFromSignedDelta
      AA.modify $ over Transaction \t -> t { deltas = [] }
      addPropertyAuthorityBundle [ Binding.newRemotePeer ] Binding.visibleId
        { subjectInstance: Binding.userId
        , subjectInstanceType: Binding.userType
        , evaluationContext: Binding.contextId
        , evaluationContextType: Binding.contextType
        , objectInstance: Binding.hiddenId
        , objectInstanceType: Binding.hiddenType
        }
      Transaction { deltas } <- AA.get
      let sent = map (_.delta <<< unwrap) deltas
      liftAff do
        assert "The object-to-storage binding is required evidence" $ elem traversed sent
        assert "The binding beyond storage is not required evidence" $ not $ elem unused sent

  test "keeps a subject binding when that subject is also the object's storage endpoint" $
    withSigningFixture true \_ -> do
      filling <- signAuthorityBinding Binding.userId Binding.oldRemotePeer
      lift $ storeDeltaFromSignedDelta filling
      AA.modify $ over Transaction \t -> t { deltas = [] }
      addPropertyAuthorityBundle [ Binding.newRemotePeer ] Binding.userId
        { subjectInstance: Binding.userId
        , subjectInstanceType: Binding.userType
        , evaluationContext: Binding.contextId
        , evaluationContextType: Binding.contextType
        , objectInstance: Binding.userId
        , objectInstanceType: Binding.userType
        }
      Transaction { deltas } <- AA.get
      liftAff $ assert "Stopping the object chain must not truncate the author-to-subject evidence" $
        elem filling (map (_.delta <<< unwrap) deltas)

  test "fails stored export explicitly when the signed provenance evidence is missing" $
    withSigningFixture true \_ -> do
      signed <- signPropertyWithProvenance (RoleInstance "def:#missing-subject")
      lift $ storeDeltaFromSignedDelta signed
      records <- lift $ getDeltasForResource (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty)
      result <- try $ mapReaderT withoutResourceRepair $ addStoredDeltas [ Binding.newRemotePeer ] records
      liftAff $ assert "Missing subject history must not silently produce an incomplete export" $ isLeft result

  test "combines aliases while preserving public lookup, distinct identities and signed evidence" do
    let
      first = Binding.visiblePropertyDelta
      second = Binding.roleDelta Binding.localPeer
      info = bundle { deltas = [ first ] }
      otherInfo = bundle { deltas = [ first, second ] }
    keys <- liftEffect $ deduplicatePublicKeys $ EM.fromFoldable
      [ Tuple localAuthor info
      , Tuple publicAuthor otherInfo
      , Tuple (PerspectivesUser "def:#local") info
      , Tuple (PerspectivesUser "other") bundle
      ]
    equal 2 $ Map.size $ unwrap keys
    equal (Just otherInfo) $ EM.lookup publicAuthor keys
    equal (Just bundle) $ EM.lookup (PerspectivesUser "other") keys
    let
      TransactionForPeer retained = removeUnusedPublicKeys $ transaction
        [ over SignedDelta (\d -> d { author = localAuthor }) first ]
        keys
    equal 1 $ Map.size $ unwrap retained.publicKeys
    equal (Just otherInfo) $ EM.lookup publicAuthor retained.publicKeys

  test "compares key material independently of JSON formatting" do
    keys <- liftEffect $ deduplicatePublicKeys $ EM.fromFoldable
      [ Tuple localAuthor bundle
      , Tuple publicAuthor bundle { key = "{ \"x\": \"same\", \"kty\": \"EC\" }" }
      ]
    equal 1 $ Map.size $ unwrap keys

  for_
    [ Tuple "signing" $ bundle { key = "{\"kty\":\"EC\",\"x\":\"different\"}" }
    , Tuple "transport" $ bundle { transportKey = "{\"kty\":\"RSA\",\"n\":\"different\"}" }
    ]
    \(Tuple kind conflicting) ->
      test ("rejects conflicting " <> kind <> " keys for aliases of one identity") do
        result <- liftEffect $ Exception.try $ deduplicatePublicKeys $ EM.fromFoldable
          [ Tuple localAuthor bundle, Tuple publicAuthor conflicting ]
        assert "Conflicting aliases must not silently select a key" $ isLeft result

  test "collects one outgoing bundle for mixed public and ordinary delta authors" $
    withSigningFixture true \_ -> do
      lift do
        PerspectRol role <- getPerspectRol Binding.localPeer
        void $ cacheEntity (RoleInstance $ unwrap publicAuthor) $
          PerspectRol role { id = RoleInstance $ unwrap publicAuthor }
      let
        role = UniverseRoleDelta
          { id: Binding.contextId
          , contextType: Binding.contextType
          , roleType: EnumeratedRoleType DEP.perspectivesUsers
          , roleInstance: Binding.localPeer
          , authorizedRole: Nothing
          , deltaType: RemoveRoleInstance
          , subject: ENR Binding.userType
          , resourceKey: unwrap Binding.localPeer
          , resourceVersion: 2
          }
      removed <- signVersionedDelta $ stripResourceSchemes role
      recreated <- signVersionedDelta $ stripResourceSchemes $
        UniverseRoleDelta (unwrap role) { deltaType = ConstructEmptyRole, resourceVersion = 0 }
      membership <- signVersionedDelta $ stripResourceSchemes $ ContextDelta
        { contextInstance: Binding.contextId
        , contextType: Binding.contextType
        , roleType: EnumeratedRoleType DEP.perspectivesUsers
        , roleInstance: Binding.localPeer
        , destinationContext: Nothing
        , destinationContextType: Nothing
        , deltaType: AddRoleInstancesToContext
        , subject: ENR Binding.userType
        , resourceKey: unwrap Binding.localPeer
        , resourceVersion: 38
        }
      lift $ for_ [ removed, recreated, membership ] storeDeltaFromSignedDelta
      input <- AA.get
      let
        deltas = map
          ( \author -> DeltaInTransaction
              { users: [ Binding.userId ]
              , delta: over SignedDelta (\d -> d { author = author }) Binding.visiblePropertyDelta
              }
          )
          [ localAuthor, publicAuthor ]
      Transaction output <- lift $ addPublicKeysToTransaction $
        over Transaction (\t -> t { deltas = deltas }) input
      liftAff do
        equal deltas output.deltas
        equal 1 $ Map.size $ unwrap output.publicKeys
        assert "The public locator must remain available" $ isJust $ EM.lookup publicAuthor output.publicKeys
        case EM.lookup publicAuthor output.publicKeys of
          Nothing -> assert "The author needs a verification bundle" false
          Just info -> do
            assert "The bundle must include the current constructor" $ elem recreated info.deltas
            assert "The bundle must include the current membership" $ elem membership info.deltas
            assert "The bundle must exclude historical removal" $ not $ elem removed info.deltas
            assert "The bundle must exclude the obsolete constructor" $ not $ elem (Binding.roleDelta Binding.localPeer) info.deltas

  for_ [ false, true ] \checkpointed ->
    test ("exports signing and transport key authority, checkpoint=" <> show checkpointed) $
      withSigningFixture true \key -> mapReaderT withoutResourceRepair do
        lift do
          AA.modify \state -> state { perspectivesUser = PerspectivesUser $ unwrap Binding.localPeer }
          PerspectRol actor <- getPerspectRol Binding.userId
          void $ cacheEntity Binding.userId $ PerspectRol actor { binding = Just Binding.localPeer }
        filling <- signAuthorityBinding Binding.userId Binding.localPeer
        transportFilling <- signAuthorityBinding Binding.localAlternativeId Binding.localPeer
        let
          keyWrite property value actor = signVersionedDelta $ stripResourceSchemes $ RolePropertyDelta
            { id: Binding.localPeer
            , roleType: EnumeratedRoleType DEP.perspectivesUsers
            , property: EnumeratedPropertyType property
            , deltaType: SetProperty
            , values: [ Value value ]
            , subject: ENR Binding.userType
            , resourceKey: unwrap Binding.localPeer <> "#" <> property
            , resourceVersion: 1
            , provenance: Just
                { subjectInstance: actor
                , subjectInstanceType: Binding.userType
                , evaluationContext: Binding.contextId
                , evaluationContextType: Binding.contextType
                , objectInstance: Binding.localPeer
                , objectInstanceType: EnumeratedRoleType DEP.perspectivesUsers
                }
            }
        signing <- keyWrite DEP.perspectivesUsersPublicKey key Binding.userId
        transport <- keyWrite DEP.perspectivesUsersTransportPublicKey "test-transport-key" Binding.localAlternativeId
        signingHistory <-
          if not checkpointed then pure signing
          else do
            payload <- case readJSON (unwrap signing).encryptedDelta of
              Left errors -> liftEffect $ Exception.throwException $ Exception.error $ show errors
              Right object -> pure object
            signDelta $ writeJSON $
              Object.insert "historyCheckpoint"
                (write { beforeValues: ([] :: Array Value), winner: signing })
                (Object.insert "deltaFormatVersion" (write 3) payload)
        lift $ for_ [ filling, transportFilling, signingHistory, transport ] storeDeltaFromSignedDelta
        input <- AA.get
        Transaction output <- lift $ addPublicKeysToTransaction $
          over Transaction (\t -> t { deltas = [ DeltaInTransaction { users: [], delta: transport } ] }) input
        liftAff case EM.lookup localAuthor output.publicKeys of
          Nothing -> assert "The author needs a verification bundle" false
          Just info -> do
            for_ [ signingHistory, transport, filling, transportFilling, Binding.roleDelta Binding.userId, Binding.membershipDelta Binding.userId, Binding.roleDelta Binding.localAlternativeId, Binding.membershipDelta Binding.localAlternativeId ] \delta ->
              assert "Both key histories must retain their signatures and authority evidence" $ elem delta info.deltas
            assert "Unrelated private properties must not be disclosed" $ not $ elem Binding.visiblePropertyDelta info.deltas
            assert "Unrelated private roles must not be disclosed" $ not $ elem (Binding.roleDelta Binding.hiddenId) info.deltas

  for_ [ false, true ] \known ->
    for_ [ localAuthor, publicAuthor ] \bundleAuthor ->
      test ("verifies mixed signed authors using one bundle at " <> show bundleAuthor <> ", known=" <> show known) $
        withSigningFixture known \key -> do
          ordinary <- signAs localAuthor
          published <- signAs publicAuthor
          keys <- verifyTransaction $ transaction [ ordinary, published ] $
            EM.singleton bundleAuthor { key, transportKey: "unused", deltas: [ ordinary ] }
          liftAff do
            equal 1 $ Map.size keys
            assert "Both aliases must resolve to the verified identity" $
              Map.member (unschemePerspectivesUser localAuthor) keys
            assert "This test must exercise actual signatures" $
              isJust (unwrap ordinary).signature && isJust (unwrap published).signature

  test "uses the public locator when only the published identity key is known" $
    withSigningFixture true \key -> do
      lift do
        PerspectRol role <- getPerspectRol Binding.localPeer
        void $ cacheEntity Binding.localPeer $
          PerspectRol role { properties = Object.delete DEP.perspectivesUsersPublicKey role.properties }
      signed <- signAs localAuthor
      keys <- verifyTransaction $ transaction [ signed ] $
        EM.singleton publicAuthor { key, transportKey: "unused", deltas: [] }
      liftAff $ equal 1 $ Map.size keys

  test "does not replace a known local identity key with a public alias" $
    withSigningFixture true \key -> do
      CryptoKeyPair other <- liftAff $ generateKeyPair (ec ecdsa p384) true [ sign, verify ]
      localKey <- liftAff $ unsafeStringify <$> exportKey jwk other.publicKey
      lift do
        PerspectRol role <- getPerspectRol Binding.localPeer
        void $ cacheEntity Binding.localPeer $
          PerspectRol role { properties = Object.insert DEP.perspectivesUsersPublicKey [ Value localKey ] role.properties }
      signed <- signAs publicAuthor
      result <- try $ verifyTransaction $ transaction [ signed ] $
        EM.singleton publicAuthor { key, transportKey: "unused", deltas: [] }
      liftAff $ assert "A public alias must not displace the locally known key" $ isLeft result

  test "still rejects a tampered signed delta using a public author alias" $
    withSigningFixture true \key -> do
      signed <- signAs publicAuthor
      let tampered = over SignedDelta (\d -> d { encryptedDelta = "{}" }) signed
      result <- try $ verifyTransaction $ transaction [ tampered ] $
        EM.singleton localAuthor { key, transportKey: "unused", deltas: [] }
      liftAff $ assert "Alias lookup must not bypass signature verification" $ isLeft result

  test "executes a signed ordinary-author update with only a public-alias bundle" $
    withSigningFixture true \key -> do
      EnumeratedRole subject <- lift $ getEnumeratedRole Binding.userType
      let
        grant (Perspective p) = Perspective p
          { propertyVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType)
              [ PropertyVerbs (PSet [ ENP Binding.visibleProperty ]) (PSet [ Consult, SetPropertyValue ]) ]
          }
      lift do
        cacheInDomeinFile Binding.userType $ EnumeratedRole subject { perspectives = map grant subject.perspectives }
        resetResourceVersion (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty) 0
      signed <- signAs localAuthor
      executeTransaction $ transaction [ signed ] $
        EM.singleton publicAuthor { key, transportKey: "unused", deltas: [] }
      PerspectRol role <- lift $ getPerspectRol Binding.visibleId
      liftAff $ equal (Just [ Value "updated" ]) $ Object.lookup (unwrap Binding.visibleProperty) role.properties

  test "every signed delta carries the universe, the minimal reader version and its transaction slot" $
    withSigningFixture true \_ -> do
      let
        membership = ContextDelta
          { contextInstance: Binding.contextId
          , contextType: Binding.contextType
          , roleType: EnumeratedRoleType DEP.perspectivesUsers
          , roleInstance: Binding.localPeer
          , destinationContext: Nothing
          , destinationContextType: Nothing
          , deltaType: AddRoleInstancesToContext
          , subject: ENR Binding.userType
          , resourceKey: unwrap Binding.localPeer
          , resourceVersion: 1
          }
      first <- signVersionedDelta $ stripResourceSchemes membership
      second <- signVersionedDelta $ stripResourceSchemes membership
      liftAff case readJSON (unwrap first).encryptedDelta, readJSON (unwrap second).encryptedDelta of
        Right (a :: SlotFields), Right (b :: SlotFields) -> do
          equal currentUniverseEpoch a.universeEpoch
          equal currentMinReaderVersion a.minReaderVersion
          equal a.transactionId b.transactionId
          equal 0 a.transactionPosition
          equal 1 b.transactionPosition
        _, _ -> assert "Signed deltas must carry the transaction-level fields" false

  test "rejects a delta signed into another universe, or without a universe" $
    for_ [ replace "\"universeEpoch\":\"" "\"universeEpoch\":\"other-", replace ("\"universeEpoch\":\"" <> currentUniverseEpoch <> "\"") "\"other\":0" ] \rewrite ->
      withSigningFixture true \key -> do
        grantVisibleProperty
        signed <- signAsWith rewrite localAuthor
        outcome <- executeTransactionWithOutcome $ transaction [ signed ] $
          EM.singleton publicAuthor { key, transportKey: "unused", deltas: [] }
        PerspectRol role <- lift $ getPerspectRol Binding.visibleId
        liftAff do
          assert "A delta outside the current universe must be rejected" case outcome of
            Rejected reason -> contains (Pattern "outside the current Perspectives Universe") reason
            _ -> false
          equal (Just [ Value "visible-value" ]) $ Object.lookup (unwrap Binding.visibleProperty) role.properties

  test "keeps a transaction pending when a delta requires a newer reader or has an unknown family" $
    for_
      [ replace "\"deltaFormatVersion\":5" "\"deltaFormatVersion\":6,\"minReaderVersion\":6"
      , replace "\"deltaFormatVersion\":5" "\"deltaFormatVersion\":6"
      , replace "\"deltaFamily\":\"RolePropertyDelta\"" "\"deltaFamily\":\"FutureDelta\""
      ]
      \rewrite -> withSigningFixture true \key -> do
        grantVisibleProperty
        signed <- signAsWith rewrite localAuthor
        result <- try $ executeTransactionWithOutcome $ transaction [ signed ] $
          EM.singleton publicAuthor { key, transportKey: "unused", deltas: [] }
        PerspectRol role <- lift $ getPerspectRol Binding.visibleId
        liftAff do
          assert "A delta for a newer reader must throw, so that the transaction stays pending" $ isLeft result
          equal (Just [ Value "visible-value" ]) $ Object.lookup (unwrap Binding.visibleProperty) role.properties

  test "applies a newer format that older readers may read, ignoring its unknown fields" $
    withSigningFixture true \key -> do
      grantVisibleProperty
      signed <- signAsWith (replace "\"deltaFormatVersion\":5" "\"deltaFormatVersion\":6,\"minReaderVersion\":5,\"futureField\":{\"x\":1}") localAuthor
      outcome <- executeTransactionWithOutcome $ transaction [ signed ] $
        EM.singleton publicAuthor { key, transportKey: "unused", deltas: [] }
      PerspectRol role <- lift $ getPerspectRol Binding.visibleId
      liftAff do
        assert ("A readable newer format must execute, got " <> show outcome) case outcome of
          Executed -> true
          _ -> false
        equal (Just [ Value "updated" ]) $ Object.lookup (unwrap Binding.visibleProperty) role.properties

type SlotFields = { universeEpoch :: String, minReaderVersion :: Int, transactionId :: String, transactionPosition :: Int }

replace :: String -> String -> String -> String
replace pattern replacement = String.replace (Pattern pattern) (Replacement replacement)

grantVisibleProperty :: MonadPerspectivesTransaction Unit
grantVisibleProperty = do
  EnumeratedRole subject <- lift $ getEnumeratedRole Binding.userType
  let
    grant (Perspective p) = Perspective p
      { propertyVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType)
          [ PropertyVerbs (PSet [ ENP Binding.visibleProperty ]) (PSet [ Consult, SetPropertyValue ]) ]
      }
  lift do
    cacheInDomeinFile Binding.userType $ EnumeratedRole subject { perspectives = map grant subject.perspectives }
    resetResourceVersion (unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty) 0

localAuthor :: PerspectivesUser
localAuthor = PerspectivesUser "local"

publicAuthor :: PerspectivesUser
publicAuthor = PerspectivesUser "pub:https://example.org/public/#local"

bundle :: PublicKeyInfo
bundle =
  { key: "{\"kty\":\"EC\",\"x\":\"same\"}"
  , transportKey: "{\"kty\":\"RSA\",\"n\":\"same\"}"
  , deltas: []
  }

transaction :: Array SignedDelta -> EM.EncodableMap PerspectivesUser PublicKeyInfo -> TransactionForPeer
transaction deltas publicKeys = currentTransactionForPeer
  { author: localAuthor
  , perspectivesSystem: ContextInstance "def:#test-system"
  , timeStamp: SerializableDateTime bottom
  , deltas
  , publicKeys
  }

signAs :: PerspectivesUser -> MonadPerspectivesTransaction SignedDelta
signAs = signAsWith identity

signAuthorityBinding :: RoleInstance -> RoleInstance -> MonadPerspectivesTransaction SignedDelta
signAuthorityBinding filled filler = do
  PerspectRol filledRole <- lift $ getPerspectRol filled
  PerspectRol fillerRole <- lift $ getPerspectRol filler
  signVersionedDelta $ stripResourceSchemes $ RoleBindingDelta
    { filled
    , filledType: filledRole.pspType
    , filler: Just filler
    , fillerType: Just fillerRole.pspType
    , oldFiller: Nothing
    , oldFillerType: Nothing
    , deltaType: SetFirstBinding
    , subject: ENR Binding.userType
    , resourceKey: unwrap filled <> "#binding"
    , resourceVersion: 1
    }

signPropertyWithProvenance :: RoleInstance -> MonadPerspectivesTransaction SignedDelta
signPropertyWithProvenance actor = signVersionedDelta $ stripResourceSchemes $ RolePropertyDelta
  { id: Binding.visibleId
  , roleType: Binding.visibleType
  , property: Binding.visibleProperty
  , deltaType: SetProperty
  , values: [ Value "updated" ]
  , subject: ENR Binding.userType
  , resourceKey: unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty
  , resourceVersion: 2
  , provenance: Just
      { subjectInstance: actor
      , subjectInstanceType: Binding.userType
      , evaluationContext: Binding.contextId
      , evaluationContextType: Binding.contextType
      , objectInstance: Binding.visibleId
      , objectInstanceType: Binding.visibleType
      }
  }

-- | Sign the standard property delta after rewriting its JSON text (to construct wire-format variants).
signAsWith :: (String -> String) -> PerspectivesUser -> MonadPerspectivesTransaction SignedDelta
signAsWith rewrite author =
  over SignedDelta (\d -> d { author = author }) <$>
    signDelta
      ( rewrite $ writeJSON
          { resourceKey: unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty
          , resourceVersion: 1
          , deltaType: "SetProperty"
          , deltaFamily: "RolePropertyDelta"
          , deltaFormatVersion: 5
          , universeEpoch: currentUniverseEpoch
          , subjectKind: "ENR"
          , id: RoleInstance "visible"
          , roleType: Binding.visibleType
          , property: Binding.visibleProperty
          , values: [ Value "updated" ]
          , subject: unwrap Binding.userType
          , causal:
              { epoch: currentCausalEpoch
              , dot: { actor: writeJSON [ unwrap (unschemePerspectivesUser author), "verification-test-installation" ], counter: 1 }
              , context: ([] :: Array { actor :: String, counter :: Int })
              }
          }
      )

withSigningFixture :: Boolean -> (String -> MonadPerspectivesTransaction Unit) -> Aff Unit
withSigningFixture known action =
  Binding.withFixture Binding.oldRemotePeer [] [] do
    CryptoKeyPair pair <- liftAff $ generateKeyPair (ec ecdsa p384) true [ sign, verify ]
    key <- liftAff $ unsafeStringify <$> exportKey jwk pair.publicKey
    lift do
      AA.modify \s -> s { runtimeOptions = s.runtimeOptions { privateKey = Just $ unsafeCoerce pair.privateKey } }
      PerspectRol role <- getPerspectRol Binding.localPeer
      let
        properties =
          if known then Object.insert DEP.perspectivesUsersPublicKey [ Value key ] role.properties
          else Object.delete DEP.perspectivesUsersPublicKey role.properties
      void $ cacheEntity Binding.localPeer $ PerspectRol role { properties = properties }
      void $ cacheEntity (RoleInstance $ unwrap publicAuthor) $
        PerspectRol role { id = RoleInstance $ unwrap publicAuthor, properties = properties }
    action key
