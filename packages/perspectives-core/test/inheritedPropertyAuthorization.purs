-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- This program is free software: you can redistribute it and/or modify
-- it under the terms of the GNU General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU General Public License for more details.
--
-- You should have received a copy of the GNU General Public License
-- along with this program.  If not, see <https://www.gnu.org/licenses/>.
--
-- Full text of this license can be found in the LICENSE directory in the projects root.
-- END LICENSE

module Test.InheritedPropertyAuthorization where

import Prelude

import Control.Monad.Error.Class (try)
import Control.Monad.Trans.Class (lift)
import Data.Array (filter, length)
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..))
import Data.Newtype (over, unwrap)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll)
import Data.Tuple (Tuple(..))
import Data.Foldable (any, for_)
import Effect (Effect)
import Effect.Aff (bracket)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Partial.Unsafe (unsafePartial)
import Perspectives.Checking.Authorization (authorizePropertyDelta, hasInstancePropertyPermission, roleHasPerspectiveOnPropertyWithVerb)
import Perspectives.Authenticate (signDelta)
import Perspectives.Checking.PropertyProvenance (checkPropertyProvenance, findPropertyProvenance, refutedPropertyProvenance, witnessSearchDiagnostics)
import Perspectives.ContextAndRole (defaultContextRecord, defaultRolRecord)
import Perspectives.CoreTypes (LogLevel(..), LogTopic(..), MonadPerspectives, MonadPerspectivesTransaction, (##=))
import Perspectives.Error.Pretty (renderPerspectivesError)
import Perspectives.Data.EncodableMap as EM
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.ModelDependencies as DEP
import Perspectives.Persistence.CausalStore (CausalRoleDoc(..), getCausalRole)
import Perspectives.Persistence.DeltaStore (getDeltasForResource)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord(..))
import Perspectives.Persistence.QuarantineStore (QuarantinedTransaction(..), getQuarantinedTransactions)
import Perspectives.Persistence.ResourceVersionStore (getResourceVersion)
import Perspectives.Persistent (getPerspectContext, getPerspectRol)
import Perspectives.PerspectivesState (getPerspectivesUser, setTopicLogLevel)
import Perspectives.Parsing.Messages (PerspectivesError)
import Perspectives.Representation.QueryFunction (FunctionName(ComposeF, MeF, FillerF, ContextF), QueryFunction(BinaryCombinator, Constant, DataTypeGetter, FilterF, RolGetter))
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), RoleInContext(..), range)
import Perspectives.Query.UnsafeCompiler (compileFunction, withQueryAuthor)
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getCalculatedRole, getContext, getEnumeratedProperty, getEnumeratedRole)
import Perspectives.Representation.Class.Role (perspectivesOfRoleType)
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..), perspectivesUser2RoleInstance)
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), StateSpec(..))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..), StateIdentifier(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.RoleAssignment (filledPointsTo, fillerPointsTo)
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.HandleTransaction (Delta(..), TransactionOutcome(..), executeDeltas, executeRolePropertyDelta, executeTransaction, executeTransactionWithOutcome, provenUnauthorizedPropertyDeltas)
import Perspectives.Sync.Causal (currentCausalEpoch)
import Perspectives.Sync.VersionedDelta (currentUniverseEpoch)
import Simple.JSON (writeJSON)
import Perspectives.TypesForDeltas (RolePropertyDelta(..), RolePropertyDeltaType(..))
import Perspectives.Types.ObjectGetters (hasPerspectiveOnPropertyWithVerb, hasPerspectiveOnPropertyWithVerbByImplication)
import Test.BindingReplacement as Binding
import Test.VerificationBundles as Verification
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

foreign import captureLogs :: Effect { read :: Effect (Array String), restore :: Effect Unit }

theSuite :: TestSuite
theSuite = suite "Instance-aware inherited property authorization" do
  for_
    [ Tuple false DEP.perspectivesUsersPublicKey
    , Tuple false DEP.perspectivesUsersTransportPublicKey
    , Tuple true DEP.perspectivesUsersPublicKey
    , Tuple true DEP.perspectivesUsersTransportPublicKey
    ]
    \(Tuple known keyProperty) ->
      test ("verified bootstrap logs missing provenance at Debug without bypassing checks for " <> keyProperty <> ", known=" <> show known) $
        bracket (liftEffect captureLogs) (liftEffect <<< _.restore) \captured ->
          Verification.withSigningFixture known \key -> do
            let
              peerType = EnumeratedRoleType DEP.perspectivesUsers
              property = EnumeratedPropertyType keyProperty
              value = if keyProperty == DEP.perspectivesUsersPublicKey then key else "bootstrap-transport-key"
              delta = RolePropertyDelta
                { id: Binding.localPeer
                , roleType: peerType
                , property
                , values: [ Value value ]
                , subject: ENR Binding.userType
                , resourceKey: unwrap Binding.localPeer <> "#" <> keyProperty
                , resourceVersion: 1
                , provenance: Nothing
                , deltaType: SetProperty
                }
              grant (Perspective p) = Perspective p
                { object = SQD (CDOM $ ST Binding.contextType) (RolGetter $ ENR peerType)
                    (RDOM $ ST $ RoleInContext { context: Binding.contextType, role: peerType })
                    False
                    False
                , roleTypes = [ ENR peerType ]
                , propertyVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType)
                    [ PropertyVerbs (PSet [ ENP property ]) (PSet [ SetPropertyValue ]) ]
                }
              incoming content evidence = Verification.transaction [ content ] $
                EM.singleton Verification.localAuthor { key, transportKey: "unused", deltas: [ evidence ] }
              signKeyDelta deltaType = over SignedDelta (_ { author = Verification.localAuthor }) <$> signDelta
                ( writeJSON
                    { id: "local"
                    , roleType: peerType
                    , property
                    , values: [ Value value ]
                    , subject: unwrap Binding.userType
                    , subjectKind: "ENR"
                    , resourceKey: unwrap Binding.localPeer <> "#" <> keyProperty
                    , resourceVersion: 1
                    , deltaType
                    , deltaFamily: "RolePropertyDelta"
                    , deltaFormatVersion: 5
                    , universeEpoch: currentUniverseEpoch
                    , causal:
                        { epoch: currentCausalEpoch
                        , dot: { actor: writeJSON [ "local", "key-bootstrap-test" ], counter: 1 }
                        , context: ([] :: Array { actor :: String, counter :: Int })
                        }
                    }
                )
            lift do
              setTopicLogLevel AUTH Debug
              EnumeratedRole subject <- getEnumeratedRole Binding.userType
              cacheInDomeinFile Binding.userType $ EnumeratedRole subject { perspectives = map grant subject.perspectives }
            signed <- signKeyDelta SetProperty
            outcome <- executeTransactionWithOutcome $ incoming signed signed
            values <- lift (Binding.localPeer ##= getProperty property)
            bootstrapLogs <- liftEffect captured.read
            executeRolePropertyDelta delta signed
            peerLogs <- liftEffect captured.read
            forbidden <- signKeyDelta RemoveProperty
            denied <- try $ executeTransactionWithOutcome $ incoming signed forbidden
            let tampered = over SignedDelta (\d -> d { encryptedDelta = d.encryptedDelta <> " " }) signed
            rejected <- executeTransactionWithOutcome $ incoming signed tampered
            liftAff do
              assert ("Bootstrap must execute, got " <> show outcome) case outcome of
                Executed -> true
                _ -> false
              equal [ Value value ] values
              assert "Verified identity-key bootstrap must be visible at Debug" $
                any (contains $ Pattern "[DEBUG] [AUTH] Verified key bootstrap without provenance") bootstrapLogs
              assert "Verified identity-key bootstrap must not warn about missing provenance"
                $ not
                $ any (contains $ Pattern "[WARN] [AUTH] Property delta without provenance") bootstrapLogs
              equal 1 $ length $ filter (contains $ Pattern "[WARN] [AUTH] Property delta without provenance") peerLogs
              assert "Bootstrap must still reject unauthorized property verbs" $ isLeft denied
              assert "Bootstrap must still reject invalid signatures" case rejected of
                Rejected _ -> true
                _ -> false

  test "ordinary properties in a verified key bundle still warn about missing provenance" $
    bracket (liftEffect captureLogs) (liftEffect <<< _.restore) \captured ->
      Verification.withSigningFixture true \key -> do
        Verification.grantVisibleProperty
        signed <- Verification.signAs Verification.localAuthor
        outcome <- executeTransactionWithOutcome $ Verification.transaction [ signed ] $
          EM.singleton Verification.localAuthor { key, transportKey: "unused", deltas: [ signed ] }
        logs <- liftEffect captured.read
        liftAff do
          assert ("The bundled property must execute, got " <> show outcome) case outcome of
            Executed -> true
            _ -> false
          equal 1 $ length $ filter (contains $ Pattern "[WARN] [AUTH] Property delta without provenance") logs

  test "public replay omits provenance warnings but retains authorization and peer warnings" $
    bracket (liftEffect captureLogs) (liftEffect <<< _.restore) \captured ->
      Binding.withFixture Binding.localPeer [] [] do
        lift installInheritance
        let
          delta = RolePropertyDelta
            { id: Binding.visibleId
            , roleType: Binding.visibleType
            , property: Binding.visibleProperty
            , values: [ Value "published" ]
            , subject: ENR Binding.userType
            , resourceKey: unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty
            , resourceVersion: 2
            , provenance: Nothing
            , deltaType: SetProperty
            }
        executeDeltas [ RPD Binding.visiblePropertyDelta delta ]
        published <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
        publicLogs <- liftEffect captured.read
        let forbidden = over RolePropertyDelta (_ { deltaType = RemoveProperty })
        denied <- try $ executeDeltas [ RPD Binding.visiblePropertyDelta (forbidden delta) ]
        peer <- try $ executeRolePropertyDelta delta Binding.visiblePropertyDelta
        let
          publicAuthorId = "pub:https://perspectives.domains/provenance-test/#peer"
          publicNamedAuthor = over SignedDelta (_ { author = PerspectivesUser publicAuthorId }) Binding.visiblePropertyDelta
        lift do
          PerspectRol author <- getPerspectRol Binding.localPeer
          void $ cacheEntity (RoleInstance publicAuthorId) $ PerspectRol author
            { id = RoleInstance publicAuthorId, filledRoles = Object.empty }
        publicNamedPeer <- try $ executeRolePropertyDelta delta publicNamedAuthor
        logs <- liftEffect captured.read
        liftAff do
          equal [ Value "published" ] published
          assert "Intentional public replay must not warn about missing provenance"
            $ not
            $ any (contains $ Pattern "[WARN] [AUTH]") publicLogs
          assert "Public replay must still reject unauthorized property verbs" $ isLeft denied
          assert "The ordinary peer path must still authorize valid writes" $ not $ isLeft peer
          assert "A public-looking author must not bypass peer authorization" $ isLeft publicNamedPeer
          equal 2 $ length $ filter (contains $ Pattern "[WARN] [AUTH] Property delta without provenance") logs

  test "accepts a concrete multi-hop alternative filler, even outside the permission's state" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      typeOnly <- lift $ unsafePartial $
        hasPerspectiveOnPropertyWithVerb (ENR Binding.userType) Binding.visibleType Binding.visibleProperty SetPropertyValue
      implied <- lift $ unsafePartial $
        hasPerspectiveOnPropertyWithVerbByImplication (ENR Binding.userType) Binding.visibleProperty SetPropertyValue
      result <- permission Verification.localAuthor Binding.visibleId SetPropertyValue
      liftAff do
        assert "The declared union must not imply either individual alternative" $ not typeOnly
        assert "One alternative carrying the property is insufficient for implication" $ not implied
        assert "The concrete binding chain must authorize the inherited write" $ not $ isLeft result

  test "authorizes a property declared on a shared aspect without changing compiler checks" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        let
          addingRole = EnumeratedRoleType $ unwrap Binding.visibleType <> "Addressable"
          aspect = RoleInContext { context: Binding.contextType, role: addingRole }
        EnumeratedRole original <- getEnumeratedRole Binding.visibleType
        cacheInDomeinFile addingRole $ EnumeratedRole original
          { id = addingRole, readableName = addingRole }
        for_ [ Binding.visibleType, Binding.externalType ] \roleType -> do
          EnumeratedRole role <- getEnumeratedRole roleType
          cacheInDomeinFile roleType $ EnumeratedRole role
            { roleAspects = [ aspect ], properties = [] }
        EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
        cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property { role = addingRole }
      compilerPermission <- lift $ unsafePartial $
        hasPerspectiveOnPropertyWithVerb (ENR Binding.userType) Binding.visibleType Binding.visibleProperty SetPropertyValue
      implied <- lift $ unsafePartial $
        hasPerspectiveOnPropertyWithVerbByImplication (ENR Binding.userType) Binding.visibleProperty SetPropertyValue
      absentVerb <- lift $ unsafePartial $
        hasPerspectiveOnPropertyWithVerbByImplication (ENR Binding.userType) Binding.visibleProperty RemovePropertyValue
      result <- permission Verification.localAuthor Binding.visibleId SetPropertyValue
      liftAff do
        assert "The compiler must still require the particular target role type" $ not compilerPermission
        assert "Every filler alternative implies the shared declaring aspect" implied
        assert "A shared aspect must not grant an absent property verb" $ not absentVerb
        assert "Incoming authorization must accept the shared-aspect property" $ not $ isLeft result

  test "accepts an author who fills the subject through several intermediate roles" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        -- subject <- employee <- membership <- author (cf. Ambassadeur <- Employees <- Persons <- PerspectivesUsers)
        for_ [ Tuple employee Binding.otherUserType, Tuple membership Binding.bridgeType ] \(Tuple rid rt) ->
          void $ cacheEntity rid $ PerspectRol defaultRolRecord
            { id = rid, pspType = rt, context = Binding.contextId }
        filledPointsTo Binding.userId employee
        fillerPointsTo employee Binding.userId
        filledPointsTo employee membership
        fillerPointsTo membership employee
        filledPointsTo membership Binding.localPeer
        fillerPointsTo Binding.localPeer membership
      result <- permission Verification.localAuthor Binding.visibleId SetPropertyValue
      liftAff $ assert "A multi-hop author chain must authorize the inherited write" $ not $ isLeft result

  test "preserves existing direct property permission" $
    Binding.withFixture Binding.localPeer [] [] do
      result <- permission Verification.localAuthor Binding.visibleId Consult
      liftAff $ assert "Direct type-level permissions must still work" $ not $ isLeft result

  test "rejects a signer who does not fill the subject role" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      result <- permission (PerspectivesUser "remote-old") Binding.visibleId SetPropertyValue
      liftAff $ assert "A role type alone must not supply a concrete actor" $ isLeft result

  test "rejects verbs absent from the perspective" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      result <- permission Verification.localAuthor Binding.visibleId RemovePropertyValue
      liftAff $ assert "Inherited properties do not grant additional verbs" $ isLeft result

  test "rejects another instance with the same storage type" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        PerspectRol original <- getPerspectRol Binding.visibleId
        void $ cacheEntity unrelated $ PerspectRol original { id = unrelated }
      result <- permission Verification.localAuthor unrelated SetPropertyValue
      liftAff $ assert "The selected object's property must resolve to this exact instance" $ isLeft result

  test "rejects an object filtered out of the perspective query" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        changePerspective \(Perspective p) ->
          let
            bool = VDOM PBool Nothing
          in
            Perspective p
              { object = BQD (CDOM $ ST Binding.contextType) (BinaryCombinator ComposeF) p.object
                  ( UQD (range p.object) FilterF
                      (SQD (range p.object) (Constant PBool "false") bool True True)
                      (range p.object)
                      False
                      False
                  )
                  (range p.object)
                  False
                  False
              }
      result <- permission Verification.localAuthor Binding.visibleId SetPropertyValue
      liftAff $ assert "Matching only the perspective's result type is insufficient" $ isLeft result

  test "does not bypass a property shadowed earlier in the actual binding chain" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        EnumeratedRole role <- getEnumeratedRole Binding.hiddenType
        cacheInDomeinFile Binding.hiddenType $ EnumeratedRole role { properties = [ ENP Binding.visibleProperty ] }
      result <- permission Verification.localAuthor Binding.visibleId SetPropertyValue
      liftAff $ assert "Authorization must use write storage resolution, not arbitrary reachability" $ isLeft result

  test "authorizes the replacing property, not the replaced storage property" $
    Binding.withFixture Binding.localPeer [] [] do
      let replacement = EnumeratedPropertyType $ unwrap Binding.visibleProperty <> "Replacement"
      lift do
        installInheritance
        EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
        cacheInDomeinFile replacement $ EnumeratedProperty property { id = replacement, readableName = replacement }
        EnumeratedRole role <- getEnumeratedRole Binding.visibleType
        cacheInDomeinFile Binding.visibleType $ EnumeratedRole role
          { properties = [ ENP replacement ]
          , propertyAliases = Object.singleton (unwrap Binding.visibleProperty) replacement
          }
      replaced <- permission Verification.localAuthor Binding.visibleId SetPropertyValue
      replacing <- lift $ roleHasPerspectiveOnPropertyWithVerb Verification.localAuthor
        (ENR Binding.userType)
        Binding.visibleId
        replacement
        SetPropertyValue
      liftAff do
        assert "The resolved alias destination must be authorized" $ not $ isLeft replacing
        assert "An alias must not authorize writing to the replaced property" $ isLeft replaced

  test "rejects stale inverse links that are not confirmed by the actual binding" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        fillerPointsTo Binding.oldRemotePeer Binding.userId
      result <- permission (PerspectivesUser "remote-old") Binding.visibleId SetPropertyValue
      liftAff $ assert "An inverse index is not proof of the author's binding" $ isLeft result

  test "supports a calculated subject selecting the author's concrete role" $
    Binding.withFixture Binding.localPeer [] [] do
      lift do
        installInheritance
        perspectives <- perspectivesOfRoleType (ENR Binding.userType)
        CalculatedRole role <- getCalculatedRole Binding.calculatedUserType
        cacheInDomeinFile Binding.calculatedUserType $ CalculatedRole role { perspectives = perspectives }
      result <- lift $ roleHasPerspectiveOnPropertyWithVerb Verification.localAuthor
        (CR Binding.calculatedUserType)
        Binding.visibleId
        Binding.visibleProperty
        SetPropertyValue
      liftAff $ assert "Calculated subject membership must be checked in the witnessed context" $ not $ isLeft result

  test "evaluates me for the signed author without leaking that identity to later local queries" $
    Binding.withFixture Binding.localPeer [] [] do
      receiver <- lift getPerspectivesUser
      let
        receiverPerson = RoleInstance "def:#receiving-person"
        authorPerson = RoleInstance "def:#author-person"
        author = PerspectivesUser $ unwrap Binding.localPeer
      lift do
        PerspectRol peer <- getPerspectRol Binding.localPeer
        for_ [ Tuple receiver receiverPerson, Tuple author authorPerson ] \(Tuple identity personId) ->
          void $ cacheEntity (perspectivesUser2RoleInstance identity) $ PerspectRol peer
            { id = perspectivesUser2RoleInstance identity
            , filledRoles = Object.singleton DEP.socialEnvironment $
                Object.singleton DEP.socialEnvironmentPersons [ personId ]
            }
      getter <- lift $ compileFunction $
        SQD (CDOM $ ST Binding.contextType) (DataTypeGetter MeF)
          (RDOM $ ST $ RoleInContext { context: Binding.contextType, role: Binding.bridgeType })
          False
          False
      relative <- lift $ withQueryAuthor author (unwrap Binding.contextId ##= getter)
      local <- lift (unwrap Binding.contextId ##= getter)
      liftAff do
        assert "This fixture must use distinct author and receiver identities" $ author /= receiver
        equal [ unwrap authorPerson ] relative
        equal [ unwrap receiverPerson ] local

  test "witnesses a calculated subject in its declaring context, not its result's context" $
    Binding.withFixture Binding.localPeer [] [] do
      let
        actor = RoleInstance "def:#cross-context-person"
        actorContext = ContextInstance "def:#cross-context-social-environment"
        actorContextType = ContextType DEP.socialEnvironment
        actorType = EnumeratedRoleType DEP.socialEnvironmentPersons
        subject = CR Binding.calculatedUserType
      lift do
        installInheritance
        Context context <- getContext Binding.contextType
        cacheInDomeinFile actorContextType $ Context context
          { id = actorContextType
          , readableName = actorContextType
          , contextAspects = []
          , gebruikerRol = [ ENR actorType ]
          }
        EnumeratedRole role <- getEnumeratedRole Binding.userType
        cacheInDomeinFile actorType $ EnumeratedRole role
          { id = actorType, readableName = actorType, context = actorContextType, perspectives = [] }
        void $ cacheEntity actorContext $ PerspectContext defaultContextRecord
          { id = actorContext
          , pspType = actorContextType
          , rolInContext = Object.singleton (unwrap actorType) [ actor ]
          }
        void $ cacheEntity actor $ PerspectRol defaultRolRecord
          { id = actor, pspType = actorType, context = actorContext, binding = Just Binding.localPeer }
        fillerPointsTo Binding.localPeer actor
        CalculatedRole calculated <- getCalculatedRole Binding.calculatedUserType
        cacheInDomeinFile Binding.calculatedUserType $ CalculatedRole calculated
          { perspectives = role.perspectives
          , calculation = Q $ SQD (CDOM $ ST Binding.contextType) (DataTypeGetter MeF)
              (RDOM $ ST $ RoleInContext { context: actorContextType, role: actorType })
              False
              False
          }
      mprov <- lift $ findPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
      case mprov of
        Nothing -> liftAff $ assert "A calculated subject may return an actor from another context" false
        Just prov -> do
          checked <- lift $ checkPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty SetPropertyValue prov
          refuted <- lift $ refutedPropertyProvenance subject prov
          wrongContext <- lift $ refutedPropertyProvenance subject prov { evaluationContextType = actorContextType }
          liftAff do
            equal actor prov.subjectInstance
            equal Binding.contextId prov.evaluationContext
            equal Binding.hiddenId prov.objectInstance
            assert "The receiver must confirm the cross-context witness" $ checked == Right unit
            assert "The declaring context must not refute the witness" $ not refuted
            assert "The actor's context cannot replace the declaring evaluation context" wrongContext

  test "a subject that cannot write any property is quarantined, not retried" $
    bracket (liftEffect captureLogs) (liftEffect <<< _.restore) \captured ->
      Verification.withSigningFixture true \key -> do
        let
          readableSubject = EnumeratedRoleType $ Binding.model <> "$Context$ReadableSubject"
          readableProperty = EnumeratedPropertyType $ Binding.model <> "$Context$Visible$ReadableValue"
        lift do
          installInheritance
          changePerspective \(Perspective p) -> Perspective p { propertyVerbs = EM.empty }
          EnumeratedRole subject <- getEnumeratedRole Binding.userType
          cacheInDomeinFile Binding.userType $ EnumeratedRole subject { readableName = readableSubject }
          cacheInDomeinFile readableSubject $ EnumeratedRole subject { id = readableSubject, readableName = readableSubject }
          EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
          cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property { readableName = readableProperty }
          cacheInDomeinFile readableProperty $ EnumeratedProperty property { id = readableProperty, readableName = readableProperty }
        signed <- Verification.signAs Verification.localAuthor
        let
          incoming = Verification.transaction [ signed ] $
            EM.singleton Verification.publicAuthor { key, transportKey: "unused", deltas: [] }
          hasDetails message =
            contains (Pattern ("author " <> unwrap Verification.localAuthor)) message
              && contains (Pattern $ show (ENR readableSubject)) message
              && contains (Pattern $ unwrap readableProperty) message
              && contains (Pattern " on visible)") message
        before <- lift $ getDeltasForResource propertyKey
        outcome <- executeTransactionWithOutcome incoming
        after <- lift $ getDeltasForResource propertyKey
        version <- lift $ getResourceVersion propertyKey
        values <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
        quarantined <- lift getQuarantinedTransactions
        logs <- liftEffect captured.read
        liftAff do
          assert "A model-deterministic lack of authority must quarantine the transaction" $ case outcome of
            Quarantined -> true
            _ -> false
          assert "The quarantine reason must include the author, readable types and instance" $
            any (\(QuarantinedTransaction q) -> hasDetails q.reason) quarantined
          assert "The quarantine warning must include the same readable details" $
            any (\message -> contains (Pattern "Quarantined transaction") message && hasDetails message) logs
          equal (map (\(DeltaStoreRecord r) -> r._id) before) (map (\(DeltaStoreRecord r) -> r._id) after)
          equal 0 version
          equal [ Value "visible-value" ] values

  test "quarantine diagnostics retain an unknown property identifier" $
    Verification.withSigningFixture true \key -> do
      lift do
        installInheritance
        changePerspective \(Perspective p) -> Perspective p { propertyVerbs = EM.empty }
      let unknownProperty = unwrap Binding.visibleProperty <> "Unknown"
      signed <- Verification.signAsWith
        (replaceAll (Pattern $ unwrap Binding.visibleProperty) (Replacement unknownProperty))
        Verification.localAuthor
      let
        incoming = Verification.transaction [ signed ] $
          EM.singleton Verification.publicAuthor { key, transportKey: "unused", deltas: [] }
      reasons <- provenUnauthorizedPropertyDeltas incoming
      liftAff $ assert "An unavailable readable name must not prevent quarantine or hide the property identifier" $
        any (contains (Pattern unknownProperty)) reasons

  test "finds calculated authority through cyclic containment and rejects stale links" $
    Binding.withFixture Binding.localPeer [] [] do
      let
        child = ContextInstance "def:#authority-child"
        childType = Binding.contextType
        childExternal = RoleInstance "def:#authority-child$External"
        cycleRole = RoleInstance "def:#authority-cycle"
        authorContext = ContextInstance "def:#authority-author-context"
        authorContextType = ContextType $ Binding.model <> "$AuthorityAuthor"
        subject = CR Binding.calculatedUserType
        childDomain = CDOM $ ST childType
        childExternalDomain = RDOM $ ST $ RoleInContext { context: childType, role: Binding.externalType }
        visibleDomain = RDOM $ ST $ RoleInContext { context: childType, role: Binding.visibleType }
      lift do
        installInheritance
        Context original <- getContext Binding.contextType
        for_ [ authorContextType ] \contextType ->
          cacheInDomeinFile contextType $ Context original
            { id = contextType, readableName = contextType, contextAspects = [], gebruikerRol = [] }
        void $ cacheEntity child $ PerspectContext defaultContextRecord
          { id = child
          , pspType = childType
          , buitenRol = childExternal
          , rolInContext = Object.fromFoldable
              [ Tuple (unwrap Binding.visibleType) [ Binding.visibleId ]
              , Tuple (unwrap Binding.hiddenType) [ cycleRole ]
              ]
          }
        PerspectContext parent <- getPerspectContext Binding.contextId
        void $ cacheEntity Binding.contextId $ PerspectContext parent
          { rolInContext = Object.delete (unwrap Binding.visibleType) parent.rolInContext }
        void $ cacheEntity cycleRole $ PerspectRol defaultRolRecord
          { id = cycleRole, pspType = Binding.hiddenType, context = child, binding = Just Binding.externalId }
        PerspectRol parentExternal <- getPerspectRol Binding.externalId
        void $ cacheEntity Binding.externalId $ PerspectRol parentExternal
          { filledRoles = Object.singleton (unwrap childType) $
              Object.singleton (unwrap Binding.hiddenType) [ cycleRole ]
          }
        void $ cacheEntity authorContext $ PerspectContext defaultContextRecord
          { id = authorContext, pspType = authorContextType }
        PerspectRol peer <- getPerspectRol Binding.localPeer
        void $ cacheEntity Binding.localPeer $ PerspectRol peer { context = authorContext, filledRoles = Object.empty }
        PerspectRol visible <- getPerspectRol Binding.visibleId
        void $ cacheEntity Binding.visibleId $ PerspectRol visible { context = child, filledRoles = Object.empty }
        void $ cacheEntity childExternal $ PerspectRol defaultRolRecord
          { id = childExternal
          , pspType = Binding.externalType
          , context = child
          , filledRoles = Object.singleton (unwrap Binding.contextType) $
              Object.singleton (unwrap Binding.hiddenType) [ Binding.hiddenId ]
          }
        PerspectRol hidden <- getPerspectRol Binding.hiddenId
        void $ cacheEntity Binding.hiddenId $ PerspectRol hidden { binding = Just childExternal }
        EnumeratedRole hiddenType <- getEnumeratedRole Binding.hiddenType
        cacheInDomeinFile Binding.hiddenType $ EnumeratedRole hiddenType
          { binding = Just $ ST $ RoleInContext { context: childType, role: Binding.externalType } }
        CalculatedRole calculated <- getCalculatedRole Binding.calculatedUserType
        perspectives <- perspectivesOfRoleType (ENR Binding.userType)
        cacheInDomeinFile Binding.calculatedUserType $ CalculatedRole calculated
          { calculation = Q $ SQD (CDOM $ ST Binding.contextType) (Constant PString $ unwrap Binding.localPeer)
              (RDOM $ ST $ RoleInContext { context: authorContextType, role: Binding.userType })
              True
              True
          , perspectives = map
              ( \(Perspective p) ->
                  let
                    external = BQD (CDOM $ ST Binding.contextType) (BinaryCombinator ComposeF)
                      p.object
                      (SQD (range p.object) (DataTypeGetter FillerF) childExternalDomain True True)
                      childExternalDomain
                      True
                      True
                    context = BQD (CDOM $ ST Binding.contextType) (BinaryCombinator ComposeF)
                      external
                      (SQD childExternalDomain (DataTypeGetter ContextF) childDomain True True)
                      childDomain
                      True
                      True
                  in
                    Perspective p
                      { roleTypes = [ ENR Binding.visibleType ]
                      , object = BQD (CDOM $ ST Binding.contextType) (BinaryCombinator ComposeF)
                          context
                          (SQD childDomain (RolGetter $ ENR Binding.visibleType) visibleDomain True True)
                          visibleDomain
                          True
                          True
                      }
              )
              perspectives
          }
      perspectives <- lift $ perspectivesOfRoleType subject
      for_ perspectives \(Perspective p) -> do
        getter <- lift $ compileFunction p.object
        reached <- lift (unwrap Binding.contextId ##= getter)
        liftAff $ equal [ unwrap Binding.visibleId ] reached
      proof <- lift $ findPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
      case proof of
        Nothing -> liftAff $ assert "The manager's context must be found through the child's external role" false
        Just provenance -> do
          checked <- lift $ checkPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty SetPropertyValue provenance
          liftAff do
            equal Binding.contextId provenance.evaluationContext
            equal Binding.localPeer provenance.subjectInstance
            assert "The containing-context proof must verify" $ checked == Right unit
      lift do
        PerspectRol hidden <- getPerspectRol Binding.hiddenId
        void $ cacheEntity Binding.hiddenId $ PerspectRol hidden { binding = Nothing }
      stale <- lift $ findPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
      liftAff $ equal Nothing stale

  test "a calculated role must be explicitly reused in an unrelated context" do
    for_ [ true, false ] \represented ->
      Binding.withFixture Binding.localPeer [] [] do
        let
          contextType = ContextType $ Binding.model <> "$ReusedSubject"
          contextId = ContextInstance "def:#reused-subject"
          subject = CR Binding.calculatedUserType
        lift do
          installInheritance
          Context context <- getContext Binding.contextType
          cacheInDomeinFile contextType $ Context context
            { id = contextType
            , readableName = contextType
            , contextAspects = []
            , gebruikerRol = [ ENR Binding.userType ] <> if represented then [ subject ] else []
            }
          PerspectContext original <- getPerspectContext Binding.contextId
          void $ cacheEntity contextId $ PerspectContext original { id = contextId, pspType = contextType }
          void $ cacheEntity Binding.contextId $ PerspectContext original { rolInContext = Object.empty }
          for_ [ Binding.userId, Binding.hiddenId, Binding.visibleId, Binding.externalId ] \roleId -> do
            PerspectRol role <- getPerspectRol roleId
            void $ cacheEntity roleId $ PerspectRol role { context = contextId }
          CalculatedRole calculated <- getCalculatedRole Binding.calculatedUserType
          perspectives <- perspectivesOfRoleType (ENR Binding.userType)
          cacheInDomeinFile Binding.calculatedUserType $ CalculatedRole calculated { perspectives = perspectives }
        proof <- lift $ findPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
        case proof of
          Nothing -> liftAff $ assert "An explicitly reused calculated subject must yield a witness" $ not represented
          Just provenance -> do
            checked <- lift $ checkPropertyProvenance Verification.localAuthor subject Binding.visibleId Binding.visibleProperty SetPropertyValue provenance
            refuted <- lift $ refutedPropertyProvenance subject provenance
            liftAff do
              assert "Only an explicitly reused calculated subject is admitted" represented
              equal contextId provenance.evaluationContext
              equal (Right unit) checked
              equal false refuted

  test "unsigned peer deltas are rejected" $
    Verification.withSigningFixture true \key -> do
      lift installInheritance
      signed <- Verification.signAs Verification.localAuthor
      let
        unsigned = over SignedDelta (_ { signature = Nothing }) signed
        incoming = Verification.transaction [ unsigned ] $
          EM.singleton Verification.publicAuthor { key, transportKey: "unused", deltas: [] }
      outcome <- executeTransactionWithOutcome incoming
      values <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff do
        assert "An unsigned peer delta must be rejected" $ case outcome of
          Rejected reason -> contains (Pattern "Unsigned peer delta") reason
          _ -> false
        equal [ Value "visible-value" ] values

  test "rejected signed updates do not advance history, versions or causality, and can be retried" $
    Verification.withSigningFixture true \key -> do
      lift do
        installInheritance
        -- The subject can write some property, so the failure may be due to missing evidence.
        changePerspective \(Perspective p) -> Perspective p
          { propertyVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType <> "$Inactive")
              [ PropertyVerbs (PSet [ ENP unrelatedProperty ]) (PSet [ SetPropertyValue ]) ]
          }
      signed <- Verification.signAs Verification.localAuthor
      let
        incoming = Verification.transaction [ signed ] $
          EM.singleton Verification.publicAuthor { key, transportKey: "unused", deltas: [] }
      before <- lift $ getDeltasForResource propertyKey
      CausalRoleDoc causalBefore <- lift $ getCausalRole (unwrap Binding.visibleId)
      rejected <- try $ executeTransaction incoming
      after <- lift $ getDeltasForResource propertyKey
      version <- lift $ getResourceVersion propertyKey
      values <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      CausalRoleDoc causalAfter <- lift $ getCausalRole (unwrap Binding.visibleId)
      liftAff do
        assert "Unauthorized property execution must fail, rather than warn and succeed" $ isLeft rejected
        case rejected of
          Left err -> do
            assert "The incoming error must report the type-level failure"
              $ contains (Pattern "Type-level property authorization failed:")
              $ show err
            assert "The incoming error must also report the instance witness failure"
              $ contains (Pattern "Instance property authorization failed for author")
              $ show err
            assert "The incoming error must include the author-chain evidence"
              $ contains (Pattern "roles (transitively) filled by the author:")
              $ show err
          Right _ -> assert "Expected the incoming transaction to fail" false
        equal (map (\(DeltaStoreRecord r) -> r._id) before) (map (\(DeltaStoreRecord r) -> r._id) after)
        equal 0 version
        equal [ Value "visible-value" ] values
        equal causalBefore.clock causalAfter.clock
      lift $ changePerspective grantProperty
      executeTransaction incoming
      retried <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      retriedVersion <- lift $ getResourceVersion propertyKey
      liftAff do
        equal [ Value "updated" ] retried
        equal 1 retriedVersion

  test "instance authorization warnings include readable type details and retain instance identifiers" $
    bracket (liftEffect captureLogs) (liftEffect <<< _.restore) \captured ->
      Binding.withFixture Binding.localPeer [] [] do
        let
          readableProperty = EnumeratedPropertyType $ Binding.model <> "$Context$Visible$ReadableValue"
          readableSubject = EnumeratedRoleType $ Binding.model <> "$Context$ReadableSubject"
          readableStorage = EnumeratedRoleType $ Binding.model <> "$Context$ReadableStorage"
          readableContext = ContextType $ Binding.model <> "$ReadableContext"
        lift do
          setTopicLogLevel AUTH Warn
          EnumeratedProperty property <- getEnumeratedProperty Binding.visibleProperty
          cacheInDomeinFile Binding.visibleProperty $ EnumeratedProperty property { readableName = readableProperty }
          EnumeratedRole subject <- getEnumeratedRole Binding.otherUserType
          cacheInDomeinFile Binding.otherUserType $ EnumeratedRole subject { readableName = readableSubject }
          cacheInDomeinFile readableSubject $ EnumeratedRole subject { id = readableSubject, readableName = readableSubject }
          EnumeratedRole storage <- getEnumeratedRole Binding.visibleType
          cacheInDomeinFile Binding.visibleType $ EnumeratedRole storage { readableName = readableStorage }
          cacheInDomeinFile readableStorage $ EnumeratedRole storage { id = readableStorage, readableName = readableStorage }
          Context context <- getContext Binding.contextType
          cacheInDomeinFile Binding.contextType $ Context context { readableName = readableContext }
          cacheInDomeinFile readableContext $ Context context { id = readableContext, readableName = readableContext }
        result <- lift $ hasInstancePropertyPermission (PerspectivesUser "unknown-author")
          (ENR Binding.otherUserType)
          Binding.visibleId
          Binding.visibleProperty
          SetPropertyValue
        logs <- liftEffect captured.read
        case result of
          Right _ -> liftAff $ assert "An unknown author must not be authorized" false
          Left message -> liftAff do
            assert "The AUTH diagnostic must use the readable property name" $
              contains (Pattern $ unwrap readableProperty) message
            assert "The stable property name must not appear in the AUTH diagnostic"
              $ not
              $ contains (Pattern $ unwrap Binding.visibleProperty <> " ") message
            assert "The resource instance must remain identifiable" $
              contains (Pattern $ unwrap Binding.visibleId) message
            assert "The subject role type must be readable" $
              contains (Pattern $ "subject role " <> show (ENR readableSubject)) message
            assert "The storage role type must be readable" $
              contains (Pattern $ "storage role " <> unwrap readableStorage) message
            assert "The storage context type must be readable" $
              contains (Pattern $ "storage context " <> unwrap readableContext) message
            assert "The requested property verb must be explicit" $
              contains (Pattern "property verb SetPropertyValue") message
            assert "The warning must include the same details as the returned failure" $
              any (contains $ Pattern $ "[WARN] [AUTH] " <> message) logs

  test "author-chain diagnostics pair each role with its context and readable types" $
    Binding.withFixture Binding.localPeer [] [] do
      let
        readableUser = EnumeratedRoleType $ Binding.model <> "$Context$ReadableTester"
        readableContext = ContextType $ Binding.model <> "$ReadableTestContext"
        rootContextId = ContextInstance "def:#author-context"
        rootContextType = ContextType $ Binding.model <> "$AuthorContext"
        readableRootContext = ContextType $ Binding.model <> "$ReadableAuthorContext"
        rootType = EnumeratedRoleType DEP.perspectivesUsers
        readableRootType = EnumeratedRoleType $ Binding.model <> "$ReadableAuthor"
        entry role roleType context contextType =
          unwrap role <> " (type " <> unwrap roleType <> ") in context "
            <> unwrap context
            <> " (type "
            <> unwrap contextType
            <> ")"
      lift do
        EnumeratedRole user <- getEnumeratedRole Binding.userType
        cacheInDomeinFile Binding.userType $ EnumeratedRole user { readableName = readableUser }
        EnumeratedRole root <- getEnumeratedRole rootType
        cacheInDomeinFile rootType $ EnumeratedRole root { readableName = readableRootType }
        Context context <- getContext Binding.contextType
        cacheInDomeinFile Binding.contextType $ Context context { readableName = readableContext }
        cacheInDomeinFile rootContextType $ Context context { id = rootContextType, readableName = readableRootContext }
        testContext <- getPerspectContext Binding.contextId
        void $ cacheEntity rootContextId $ over PerspectContext (_ { id = rootContextId, pspType = rootContextType }) testContext
        author <- getPerspectRol Binding.localPeer
        void $ cacheEntity Binding.localPeer $ over PerspectRol (_ { context = rootContextId }) author
        filledPointsTo Binding.userId Binding.localPeer
        fillerPointsTo Binding.localPeer Binding.userId
      diagnostic <- lift $ witnessSearchDiagnostics Verification.localAuthor
      liftAff do
        assert "The author identity must be paired with its own typed context" $
          contains (Pattern $ "Author identity found: [" <> entry Binding.localPeer readableRootType rootContextId readableRootContext <> "]") diagnostic
        assert "The filled Tester must be paired with its own typed context" $
          contains (Pattern $ entry Binding.userId readableUser Binding.contextId readableContext) diagnostic
        assert "Separate context lists must no longer obscure role-context correspondence"
          $ not
          $ contains (Pattern "; their contexts:") diagnostic

  test "reports both authorization failures and absent author evidence together" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      result <- permission (PerspectivesUser "unknown-author") Binding.visibleId SetPropertyValue
      case result of
        Right _ -> liftAff $ assert "An unknown author must not be authorized" false
        Left err -> do
          message <- lift $ renderPerspectivesError err
          liftAff do
            assert "The type-level failure must retain the original property error" $
              contains (Pattern "Type-level property authorization failed: (UnauthorizedForProperty)") message
            assert "The instance failure must identify the signed author" $
              contains (Pattern "Instance property authorization failed for author unknown-author") message
            assert "Missing author identity evidence must be explicit" $
              contains (Pattern "Author identity found: []") message
            assert "Missing author-role evidence must be explicit" $
              contains (Pattern "roles (transitively) filled by the author: []") message

  test "a sender's property provenance is accepted by the receiver" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      mprov <- lift $ findPropertyProvenance Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
      case mprov of
        Nothing -> liftAff $ assert "The sender must find a witness for an authorized inherited write" false
        Just prov -> do
          checked <- lift $ checkPropertyProvenance Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty SetPropertyValue prov
          authorized <- lift $ authorizePropertyDelta Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty (Just prov) SetPropertyValue
          refuted <- lift $ refutedPropertyProvenance (ENR Binding.userType) prov
          liftAff do
            equal Binding.contextId prov.evaluationContext
            -- The perspective's object is Hidden, which reaches the storage instance through its filler chain.
            equal Binding.hiddenId prov.objectInstance
            assert "The witness must be confirmed" $ checked == Right unit
            assert "A confirmed witness authorizes the delta" $ not $ isLeft authorized
            assert "A genuine evaluation context is not refuted" $ not refuted

  test "an unconfirmed provenance falls back to the instance search; missing evidence stays an error" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      mprov <- lift $ findPropertyProvenance Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
      case mprov of
        Nothing -> liftAff $ assert "The sender must find a witness for an authorized inherited write" false
        Just prov -> do
          let stale = prov { subjectInstance = RoleInstance "def:#not-yet-received" }
          checked <- lift $ checkPropertyProvenance Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty SetPropertyValue stale
          fallback <- lift $ authorizePropertyDelta Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty (Just stale) SetPropertyValue
          stranger <- lift $ authorizePropertyDelta (PerspectivesUser "remote-old") (ENR Binding.userType) Binding.visibleId Binding.visibleProperty (Just prov) SetPropertyValue
          liftAff do
            assert "An unknown subject instance cannot confirm the witness" $ isLeft checked
            assert "The receiver's own instance search may still authorize the delta" $ not $ isLeft fallback
            assert "Without evidence for the signer the delta is not authorized (it stays pending)" $ isLeft stranger

  test "a provenance whose evaluation context type cannot hold the subject is refuted" $
    Binding.withFixture Binding.localPeer [] [] do
      lift installInheritance
      mprov <- lift $ findPropertyProvenance Verification.localAuthor (ENR Binding.userType) Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
      case mprov of
        Nothing -> liftAff $ assert "The sender must find a witness for an authorized inherited write" false
        Just prov -> do
          let unrelatedContext = ContextType $ Binding.model <> "$Unrelated"
          refuted <- lift do
            Context original <- getContext Binding.contextType
            cacheInDomeinFile unrelatedContext $ Context original
              { id = unrelatedContext, readableName = unrelatedContext, contextAspects = [], gebruikerRol = [] }
            refutedPropertyProvenance (ENR Binding.userType) prov { evaluationContextType = unrelatedContext }
          liftAff $ assert "A foreign evaluation context type is a model-deterministic refutation" refuted

permission :: PerspectivesUser -> RoleInstance -> PropertyVerb -> MonadPerspectivesTransaction (Either PerspectivesError Boolean)
permission author storage verb = lift $
  roleHasPerspectiveOnPropertyWithVerb author (ENR Binding.userType) storage Binding.visibleProperty verb

propertyKey :: String
propertyKey = unwrap Binding.visibleId <> "#" <> unwrap Binding.visibleProperty

person :: RoleInstance
person = RoleInstance "def:#inherited-person"

unrelated :: RoleInstance
unrelated = RoleInstance "def:#unrelated-person"

employee :: RoleInstance
employee = RoleInstance "def:#employee"

membership :: RoleInstance
membership = RoleInstance "def:#membership"

installInheritance :: MonadPerspectives Unit
installInheritance = do
  let
    inContext role = RoleInContext { context: Binding.contextType, role }
  EnumeratedRole participant <- getEnumeratedRole Binding.hiddenType
  cacheInDomeinFile Binding.hiddenType $ EnumeratedRole participant
    { binding = Just $ UET $ inContext Binding.bridgeType }
  EnumeratedRole persons <- getEnumeratedRole Binding.bridgeType
  cacheInDomeinFile Binding.bridgeType $ EnumeratedRole persons
    { binding = Just $ SUM [ UET $ inContext Binding.visibleType, UET $ inContext Binding.externalType ] }
  void $ cacheEntity person $ PerspectRol defaultRolRecord
    { id = person, pspType = Binding.bridgeType, context = Binding.contextId, binding = Just Binding.visibleId }
  filledPointsTo Binding.hiddenId person
  filledPointsTo Binding.userId Binding.localPeer
  fillerPointsTo Binding.localPeer Binding.userId
  PerspectContext context <- getPerspectContext Binding.contextId
  void $ cacheEntity Binding.contextId $ PerspectContext context
    { rolInContext = Object.insert (unwrap Binding.bridgeType) [ person ] context.rolInContext }
  changePerspective \(Perspective p) -> grantProperty $ Perspective p
    { object = SQD (CDOM $ ST Binding.contextType) (RolGetter $ ENR Binding.hiddenType)
        (RDOM $ UET $ inContext Binding.hiddenType)
        False
        False
    , roleTypes = [ ENR Binding.hiddenType ]
    }

unrelatedProperty :: EnumeratedPropertyType
unrelatedProperty = EnumeratedPropertyType $ unwrap Binding.visibleType <> "$Unrelated"

grantProperty :: Perspective -> Perspective
grantProperty (Perspective p) = Perspective p
  { propertyVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType <> "$Inactive")
      [ PropertyVerbs (PSet [ ENP Binding.visibleProperty ]) (PSet [ SetPropertyValue ]) ]
  }

changePerspective :: (Perspective -> Perspective) -> MonadPerspectives Unit
changePerspective update = do
  EnumeratedRole role <- getEnumeratedRole Binding.userType
  let selected = filter (\(Perspective p) -> p.id == unwrap Binding.visibleType) role.perspectives
  cacheInDomeinFile Binding.userType $ EnumeratedRole role { perspectives = update <$> selected }
