-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.BindingReplacement where

import Prelude

import Control.Monad.AvarMonadAsk as AA
import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Reader (runReaderT)
import Control.Monad.Trans.Class (lift)
import Data.Array (elem, length, nub, null, singleton)
import Data.Array.NonEmpty as NA
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (over, unwrap)
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.AVar (new)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception as Exception
import Effect.Ref as Ref
import Foreign.Object as Object
import Perspectives.Sync.VersionedDelta (currentUniverseEpoch)
import Perspectives.ApiTypes (ApiEffect, ResponseWithWarnings(..))
import Perspectives.Assignment.SerialiseAsDeltas (serialiseRoleInstancesAndProperties)
import Perspectives.Assignment.Update (setPreferredUserRoleType)
import Perspectives.Checking.PerspectivesTypeChecker (checkBinding, validatePublicFiller)
import Perspectives.ContextAndRole (defaultContextRecord, defaultRolRecord)
import Perspectives.CompileAssignment (bindAllWithPermission)
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction, (##=), (##>))
import Perspectives.Cuid2 (cuid2)
import Perspectives.Data.EncodableMap as EM
import Perspectives.Deltas (transactieForEachUser)
import Perspectives.DependencyTracking.Dependency (registerSupportedEffect, unregisterSupportedEffect)
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.Extern.Couchdb (warnPrivateFillersForRoleType)
import Perspectives.Identifiers (typeUri2ModelUri)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.Me (getMyType, isMe)
import Perspectives.Instances.ObjectGetters (binding_, getMe, getProperty, roleType_)
import Perspectives.ModelDependencies (perspectivesUsers, perspectivesUsersPublicKey, perspectivesUsersTransportPublicKey)
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Persistence.DeltaStore (storeDeltaFromSignedDelta)
import Perspectives.Persistent (entitiesDatabaseName, getPerspectContext, getPerspectRol)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..))
import Perspectives.Query.QueryTypes (RoleInContext(..)) as QT
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getContext, getEnumeratedRole)
import Perspectives.Representation.CalculatedRole (CalculatedRole(..), defaultCalculatedRole)
import Perspectives.Representation.Context (Context(..), ContextKind(..), defaultContext)
import Perspectives.Representation.EnumeratedProperty (defaultEnumeratedProperty)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..), defaultEnumeratedRole)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..))
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), StateSpec(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleKind(..), RoleType(..), StateIdentifier(..), roletype2string)
import Perspectives.Representation.Verbs (PropertyVerb(..), RoleVerb(..), RoleVerbList(..))
import Perspectives.RoleAssignment (filledNoLongerPointsTo, filledPointsTo, fillerPointsTo, lookForAlternativeMe)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.RunMonadPerspectivesTransaction (phase2)
import Perspectives.SaveUserData (FillBindingMode(..), changeRoleBinding, findExactFiller, setBindingWithMode)
import Perspectives.SetupCouchdb (setRoleView)
import Perspectives.ResourceIdentifiers (createPublicIdentifier, takeGuid)
import Perspectives.StrippedDelta (addResourceSchemes, stripResourceSchemes)
import Perspectives.ScheduledAssignment (ScheduledAssignment(..))
import Perspectives.SetupUser (setupInvertedQueryDatabase)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sync.SignedDelta (SignedDelta(..))
import Perspectives.Sync.DeltaInTransaction (DeltaInTransaction(..))
import Perspectives.Sync.Transaction (Transaction(..), TransactionDestination(..), createTransaction)
import Perspectives.Sync.TransactionForPeer (TransactionForPeer(..))
import Perspectives.Sync.HandleTransaction (executeRoleBindingDelta)
import Perspectives.Types.ObjectGetters (requiresPublicFiller)
import Perspectives.TypesForDeltas (RoleBindingDelta(..), RoleBindingDeltaType(..))
import Perspectives.UnschemedIdentifiers (unschemePerspectivesUser)
import Simple.JSON (class WriteForeign, writeJSON)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "User-role filler replacement" do
  test "a received public filler keeps its public identity despite an incomplete private counterpart" $
    withFixture oldRemotePeer [] [] do
      publicFiller <- preparePublicFiller
      privateFiller <- lift $ getPerspectRol visibleId
      lift $ void $ cacheEntity visibleId $ over PerspectRol (\role -> role { properties = Object.empty }) privateFiller
      EnumeratedRole author <- lift $ getEnumeratedRole userType
      let
        grant (Perspective p) =
          if p.roleTypes == [ ENR visibleType ] then Perspective p
            { roleTypes = [ ENR hiddenType ]
            , object = SQD (CDOM $ ST contextType) (RolGetter $ ENR hiddenType)
                (RDOM $ ST $ QT.RoleInContext { context: contextType, role: hiddenType })
                False
                False
            , roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap contextType) (Including [ Fill ])
            }
          else Perspective p
      lift $ cacheInDomeinFile userType $ EnumeratedRole author { perspectives = grant <$> author.perspectives }
      rawDelta <- pure $ stripResourceSchemes $ publicBindingDelta publicFiller
      expanded@(RoleBindingDelta delta) <- lift $ addResourceSchemes Map.empty rawDelta
      liftAff $ equal (Just publicFiller) delta.filler
      executeRoleBindingDelta expanded (signed $ unwrap rawDelta)
      actual <- lift $ binding_ hiddenId
      liftAff $ equal (Just publicFiller) actual
      publicVersion <- lift (publicFiller ##= getProperty visibleProperty)
      privateVersion <- lift (visibleId ##= getProperty visibleProperty)
      liftAff $ equal [ Value "2.0" ] publicVersion
      liftAff $ equal [] privateVersion

      hidden <- lift $ getEnumeratedRole hiddenType
      lift $ cacheInDomeinFile hiddenType $ over EnumeratedRole
        (\role -> role { publicFiller = Nothing })
        hidden
      RoleBindingDelta ordinary <- lift $ addResourceSchemes Map.empty rawDelta
      liftAff $ equal (Just visibleId) ordinary.filler

  for_ [ Tuple "required type" FillWithRequiredType, Tuple "provided type" FillWithProvidedType ] \(Tuple name mode) ->
    test ("a public-required role rejects private fillers before first binding or replacement: " <> name) $
      withFixture oldRemotePeer [] [] do
        void preparePublicFiller
        allowed <- lift $ checkBinding hiddenType visibleId
        exact <- lift $ findExactFiller hiddenType visibleId
        liftAff $ equal false allowed
        liftAff $ equal Nothing exact
        first <- try $ setBindingWithMode mode hiddenId visibleId Nothing
        assertPrivateFillerRejected first
        lift $ filledPointsTo hiddenId visibleId
        replacement <- try $ setBindingWithMode mode hiddenId visibleId (Just $ signed $ unwrap $ publicBindingDelta visibleId)
        assertPrivateFillerRejected replacement
        deferred <- try $ changeRoleBinding hiddenId (Just visibleId)
        assertPrivateFillerRejected deferred
        Transaction { scheduledAssignments } <- AA.get
        liftAff $ equal [] scheduledAssignments
        remaining <- lift $ binding_ hiddenId
        liftAff $ equal (Just visibleId) remaining

  test "public filler errors use the readable role type identifier" $
    withFixture oldRemotePeer [] [] do
      publicFiller <- preparePublicFiller
      let readableType = EnumeratedRoleType "model://test#BindingReplacement$ReadableHidden"
      hidden <- lift $ getEnumeratedRole hiddenType
      lift $ cacheInDomeinFile hiddenType $ over EnumeratedRole
        (\role -> role { readableName = readableType })
        hidden
      privateResult <- lift $ try $ validatePublicFiller hiddenType visibleId
      case privateResult of
        Left err -> liftAff $ equal
          ("Role " <> unwrap readableType <> " requires a public filler; " <> unwrap visibleId <> " is a private instance.")
          (Exception.message err)
        Right _ -> liftAff $ assert "A private filler must be rejected" false
      lift $ void $ cacheEntity publicFiller $ PerspectRol defaultRolRecord
        { id = publicFiller, context = contextId, pspType = externalType }
      incompatibleResult <- lift $ try $ validatePublicFiller hiddenType publicFiller
      case incompatibleResult of
        Left err -> liftAff $ equal
          ("Public filler " <> unwrap publicFiller <> " does not satisfy the filler type restriction of " <> unwrap readableType <> ".")
          (Exception.message err)
        Right _ -> liftAff $ assert "An incompatible public filler must be rejected" false

  test "a legacy private binding is reported and can be explicitly replaced with a public filler" $
    withFixture oldRemotePeer [] [] do
      publicFiller <- preparePublicFiller
      lift $ filledPointsTo hiddenId visibleId
      lift do
        hidden <- getPerspectRol hiddenId
        void $ cacheEntity hiddenId $ over PerspectRol (\role -> role { allTypes = [ hiddenType ] }) hidden
        entitiesDatabaseName >>= setRoleView
        warnPrivateFillersForRoleType hiddenType
      original <- lift $ binding_ hiddenId
      liftAff $ equal (Just visibleId) original
      void $ setBindingWithMode FillWithRequiredType hiddenId publicFiller Nothing
      Transaction { scheduledAssignments } <- AA.get
      case scheduledAssignments of
        [ RoleUnbinding filled (Just filler) _ ] -> changeRoleBinding filled (Just filler)
        _ -> liftAff $ assert "The explicit replacement must be scheduled" false
      actual <- lift $ binding_ hiddenId
      liftAff $ equal (Just publicFiller) actual

  test "public-required bindings inherit aspect constraints and reject incompatible public types" $
    withFixture oldRemotePeer [] [] do
      publicFiller <- preparePublicFiller
      bridge <- lift $ getEnumeratedRole bridgeType
      lift $ cacheInDomeinFile bridgeType $ over EnumeratedRole (\role -> role { publicFiller = Just true }) bridge
      hidden <- lift $ getEnumeratedRole hiddenType
      lift $ cacheInDomeinFile hiddenType $ over EnumeratedRole
        ( \role -> role
            { publicFiller = Nothing
            , roleAspects = [ QT.RoleInContext { context: contextType, role: bridgeType } ]
            }
        )
        hidden
      inherited <- lift $ requiresPublicFiller hiddenType
      liftAff $ equal true inherited
      publicAllowed <- lift $ checkBinding hiddenType publicFiller
      liftAff $ equal true publicAllowed
      exact <- lift $ findExactFiller hiddenType publicFiller
      liftAff $ equal (Just publicFiller) exact
      lift $ void $ cacheEntity publicFiller $ PerspectRol defaultRolRecord
        { id = publicFiller, context = contextId, pspType = externalType }
      result <- try $ setBindingWithMode FillWithProvidedType hiddenId publicFiller Nothing
      case result of
        Left err -> liftAff $ assert "The error must identify an incompatible public filler"
          (contains (Pattern "does not satisfy the filler type restriction") $ Exception.message err)
        Right _ -> liftAff $ assert "An incompatible public filler must be rejected" false
      remaining <- lift $ binding_ hiddenId
      liftAff $ equal Nothing remaining

  test "bulk binding enforces a public filler before scheduling any replacement" $
    withFixture oldRemotePeer [] [] do
      EnumeratedRole author <- lift $ getEnumeratedRole userType
      let grant (Perspective p) = Perspective p { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap contextType) (Including [ Fill ]) }
      lift $ cacheInDomeinFile userType $ EnumeratedRole author
        { perspectives = grant <$> author.perspectives, publicFiller = Just true }
      result <- try $ bindAllWithPermission newRemotePeer [ userId ]
      case result of
        Left _ -> pure unit
        Right _ -> liftAff $ assert "Bulk binding must reject a private filler" false
      Transaction { scheduledAssignments } <- AA.get
      liftAff $ equal [] scheduledAssignments

  for_
    [ { name: "only the requested instance", users: NA.singleton userId, expected: [ userId ] }
    , { name: "multiple requested instances", users: NA.singleton userId <> NA.singleton remoteAlternativeId, expected: [ userId, remoteAlternativeId ] }
    , { name: "no unrequested instance when the caller does not match", users: NA.singleton otherLocalId, expected: [] }
    , { name: "all instances for type-only export", users: NA.singleton (RoleInstance "def:#serializationuser"), expected: [ userId, remoteAlternativeId ] }
    ]
    \{ name, users, expected } ->
      test ("self-only serialization includes " <> name) $
        withFixture newRemotePeer [ remoteAlternativeId ] [] do
          let
            object = SQD (CDOM $ ST contextType) (RolGetter $ ENR userType)
              (RDOM $ ST $ QT.RoleInContext { context: contextType, role: userType })
              False
              False
            keyDelta peer = signed
              { resourceKey: unwrap peer <> "#" <> perspectivesUsersPublicKey
              , resourceVersion: 1
              , deltaType: "SetProperty"
              , deltaFamily: "RolePropertyDelta"
              , deltaFormatVersion: 5
              , universeEpoch: currentUniverseEpoch
              , subjectKind: "ENR"
              , id: peer
              , roleType: EnumeratedRoleType perspectivesUsers
              , property: EnumeratedPropertyType perspectivesUsersPublicKey
              , values: [ Value "test-public-key" ]
              , subject: unwrap userType
              }
          lift $ for_ [ newRemotePeer, oldRemotePeer ] (storeDeltaFromSignedDelta <<< keyDelta)
          serialiseRoleInstancesAndProperties contextId users object
            [ ENP $ EnumeratedPropertyType perspectivesUsersPublicKey ]
            true
            false
          Transaction { deltas } <- AA.get
          let actualUsers = nub $ deltas >>= \(DeltaInTransaction d) -> d.users
          liftAff do
            equal (length expected) (length actualUsers)
            for_ actualUsers \recipient ->
              assert "Self-only serialization must not add another recipient" (elem recipient expected)
            for_ [ Tuple userId newRemotePeer, Tuple remoteAlternativeId oldRemotePeer ] \(Tuple recipient peer) -> do
              let addressedDeltas = deltas >>= \(DeltaInTransaction d) -> if elem recipient d.users then [ d.delta ] else []
              equal (elem recipient expected) (elem (roleDelta recipient) addressedDeltas)
              equal (elem recipient expected) (elem (keyDelta peer) addressedDeltas)

  test "bulk rebinding skips denied targets and replaces permitted targets in their own contexts" $
    withFixture oldRemotePeer [] [] do
      EnumeratedRole author <- lift $ getEnumeratedRole userType
      let grant (Perspective p) = Perspective p { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap contextType) (Including [ Fill ]) }
      lift $ cacheInDomeinFile userType (EnumeratedRole author { perspectives = grant <$> author.perspectives })
      second <- addFilledContext "bulk-second" userType oldRemotePeer false
      bindAllWithPermission newRemotePeer [ hiddenId, userId, second.role, userId ]
      Transaction { scheduledAssignments } <- AA.get
      liftAff $ equal 2 (length scheduledAssignments)
      for_ scheduledAssignments \assignment -> case assignment of
        RoleUnbinding target (Just filler) _ -> changeRoleBinding target (Just filler)
        _ -> liftAff $ assert "Expected only permitted binding replacements" false
      firstBinding <- lift $ binding_ userId
      secondBinding <- lift $ binding_ second.role
      hiddenBinding <- lift $ binding_ hiddenId
      liftAff $ equal (Just newRemotePeer) firstBinding
      liftAff $ equal (Just newRemotePeer) secondBinding
      liftAff $ equal Nothing hiddenBinding

  test "bulk rebinding rejects an invalid replacement before scheduling changes" $
    withFixture oldRemotePeer [] [] do
      EnumeratedRole author <- lift $ getEnumeratedRole userType
      let grant (Perspective p) = Perspective p { roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap contextType) (Including [ Fill ]) }
      lift $ cacheInDomeinFile userType
        ( EnumeratedRole author
            { perspectives = grant <$> author.perspectives
            , binding = Just $ ST $ QT.RoleInContext { context: contextType, role: visibleType }
            }
        )
      result <- try $ bindAllWithPermission newRemotePeer [ userId ]
      case result of
        Left _ -> pure unit
        Right _ -> liftAff $ assert "An incompatible filler must fail explicitly" false
      Transaction { scheduledAssignments } <- AA.get
      liftAff $ equal [] scheduledAssignments

  for_ [ localPeer, oldRemotePeer ] \oldFiller ->
    test ("initializes the new remote peer when replacing " <> unwrap oldFiller) $
      withFixture oldFiller [] [] do
        replaceAndApply oldFiller
        local <- lift $ isMe userId
        PerspectContext context <- lift $ getPerspectContext contextId
        liftAff $ equal false local
        liftAff $ equal Nothing context.me
        transaction <- AA.get
        destinations <- lift $ transactieForEachUser transaction
        let recipient = PerspectivesUser "def:#remote-new"
        case Map.lookup (Peer (unschemePerspectivesUser recipient) recipient) destinations of
          Nothing -> liftAff $ assert "The new peer must receive a transaction" false
          Just (TransactionForPeer { deltas }) -> liftAff do
            for_ [ contextDelta, roleDelta userId, roleDelta visibleId, visiblePropertyDelta, replacementDelta oldFiller ] \delta ->
              assert ("Missing initialization delta: " <> show delta) (elem delta deltas)
            assert "A role outside the new user's perspectives must not be sent"
              (not $ elem (roleDelta hiddenId) deltas)
        let previousRecipient = PerspectivesUser "def:#remote-old"
        case Map.lookup (Peer (unschemePerspectivesUser previousRecipient) previousRecipient) destinations of
          Nothing -> pure unit
          Just (TransactionForPeer { deltas }) ->
            liftAff $ assert "Initialization must not be addressed through the old filler"
              (not $ elem visiblePropertyDelta deltas)

  for_ [ Nothing, Just oldRemotePeer, Just localPeer ] \oldFiller ->
    test ("initializes all transitively filled user roles after binding " <> show oldFiller) $
      withFixture (maybe oldRemotePeer identity oldFiller) [] [] do
        let locallyFilled = oldFiller == Just localPeer
        second <- addFilledContext "second" userType userId locallyFilled
        third <- addFilledContext "third" userType second.role locallyFilled
        branch <- addFilledContext "branch" userType userId locallyFilled
        case oldFiller of
          Nothing -> do
            lift $ filledNoLongerPointsTo userId oldRemotePeer
            void $ setBindingWithMode FillWithProvidedType userId newRemotePeer (Just firstBindingDelta)
          Just previous -> replaceAndApply previous
        checkRecursiveInitialization [ second, third, branch ]

  test "initializes user roles reached through a non-user role" $
    withFixture oldRemotePeer [] [] do
      bridge <- addFilledContext "bridge" bridgeType userId false
      downstream <- addFilledContext "downstream" userType bridge.role false
      lift $ filledNoLongerPointsTo userId oldRemotePeer
      void $ setBindingWithMode FillWithProvidedType userId newRemotePeer (Just firstBindingDelta)
      checkRecursiveInitialization [ downstream ]

  test "does not initialize transitively filled roles for the local peer" $
    withFixture oldRemotePeer [] [] do
      second <- addFilledContext "second" userType userId false
      void $ addFilledContext "third" userType second.role false
      changeRoleBinding userId (Just localPeer)
      Transaction { deltas } <- AA.get
      liftAff $ assert "Local participation must not generate remote initialization" (null deltas)

  test "uses the filled role's own type and supplies its minimal self-perspective" $
    withFixture oldRemotePeer [] [] do
      downstream <- addFilledContext "other-user" otherUserType userId false
      lift $ filledNoLongerPointsTo userId oldRemotePeer
      void $ setBindingWithMode FillWithProvidedType userId newRemotePeer (Just firstBindingDelta)
      checkRecursiveInitialization [ downstream ]

  for_ [ Nothing, Just $ ENR userType ] \preference ->
    test ("selects the model default before cached me unless explicitly overridden: " <> show preference) $
      withFixture localPeer [] [] do
        lift do
          Context modelContext <- getContext contextType
          cacheInDomeinFile contextType $ Context modelContext
            { defaultUserRole = Just $ CR calculatedUserType }
        void $ setPreferredUserRoleType contextId (maybe [] singleton preference)
        myType <- lift (contextId ##> getMyType)
        me <- lift (contextId ##> getMe)
        liftAff do
          equal (Just $ maybe (CR calculatedUserType) identity preference) myType
          equal (Just userId) me

  test "retains another genuinely local instance of the same role type" $
    withFixture localPeer [ remoteAlternativeId, localAlternativeId ] [] do
      replaceAndApply localPeer
      PerspectContext context <- lift $ getPerspectContext contextId
      liftAff $ equal (Just localAlternativeId) context.me
      liftAff $ equal (Just $ ENR userType) context.preferredUserRoleType
      local <- lift $ isMe userId
      liftAff $ equal false local

  test "falls back to a genuinely local role of another type" $
    withFixture localPeer [] [ otherLocalId ] do
      replaceAndApply localPeer
      PerspectContext context <- lift $ getPerspectContext contextId
      liftAff $ equal (Just otherLocalId) context.me
      liftAff $ equal Nothing context.preferredUserRoleType
      myType <- lift (contextId ##> getMyType)
      liftAff $ equal (Just $ ENR otherUserType) myType
      local <- lift $ isMe userId
      liftAff $ equal false local

  test "does not initialize the local peer for a remote-to-local replacement" $
    withFixture oldRemotePeer [] [] do
      changeRoleBinding userId (Just localPeer)
      local <- lift $ isMe userId
      Transaction { deltas } <- AA.get
      liftAff $ equal true local
      liftAff $ assert "No remote initialization should be generated" (null deltas)

  test "removing a binding clears local identity without initializing a peer" $
    withFixture localPeer [] [] do
      changeRoleBinding userId Nothing
      local <- lift $ isMe userId
      PerspectContext context <- lift $ getPerspectContext contextId
      Transaction { deltas } <- AA.get
      liftAff $ equal false local
      liftAff $ equal Nothing context.me
      liftAff $ equal Nothing context.preferredUserRoleType
      myType <- lift (contextId ##> getMyType)
      liftAff $ equal Nothing myType
      liftAff $ assert "Unbinding must not initialize a peer" (null deltas)

  test "a role scheduled for removal is not selected as its own alternative" $
    withFixture localPeer [] [] do
      AA.modify $ over Transaction \tr -> tr { untouchableRoles = [ userId ] }
      changeRoleBinding userId (Just newRemotePeer)
      PerspectContext context <- lift $ getPerspectContext contextId
      Transaction { deltas } <- AA.get
      liftAff $ equal Nothing context.me
      liftAff $ equal Nothing context.preferredUserRoleType
      liftAff $ assert "A removed role must not initialize a peer" (null deltas)

  test "alternative selection does not promote an unrelated remote instance" $
    withFixture oldRemotePeer [ remoteAlternativeId ] [] do
      lookForAlternativeMe userId contextId
      PerspectContext context <- lift $ getPerspectContext contextId
      local <- lift $ isMe remoteAlternativeId
      liftAff $ equal Nothing context.me
      liftAff $ equal false local

  test "replacing a filler with itself remains a no-op" $
    withFixture localPeer [] [] do
      void $ setBindingWithMode FillWithProvidedType userId localPeer Nothing
      Transaction { deltas, scheduledAssignments } <- AA.get
      local <- lift $ isMe userId
      liftAff $ equal true local
      liftAff $ assert "A no-op must not schedule a binding change" (null scheduledAssignments)
      liftAff $ assert "A no-op must not initialize a peer" (null deltas)

  for_ [ Nothing, Just $ ENR userType ] \preference ->
    test ("refreshes Me subscriptions after losing the last role with preference " <> show preference) $
      withFixture localPeer [] [] do
        void $ setPreferredUserRoleType contextId (maybe [] singleton preference)
        checkMeSubscriptions Nothing Nothing (changeRoleBinding userId Nothing)

  test "refreshes Me subscriptions after falling back to another user-role type" $
    withFixture localPeer [] [ otherLocalId ] do
      checkMeSubscriptions (Just otherLocalId) (Just $ ENR otherUserType)
        (changeRoleBinding userId Nothing)

  test "preserves a valid preference when another non-preferred role is lost" $
    withFixture localPeer [] [ otherLocalId ] do
      void $ setPreferredUserRoleType contextId [ ENR otherUserType ]
      checkMeSubscriptions (Just otherLocalId) (Just $ ENR otherUserType)
        (changeRoleBinding userId Nothing)
      PerspectContext context <- lift $ getPerspectContext contextId
      liftAff $ equal (Just $ ENR otherUserType) context.preferredUserRoleType

  test "preserves a calculated preference that still computes a local alternative" $
    withFixture localPeer [ localAlternativeId ] [] do
      void $ setPreferredUserRoleType contextId [ CR calculatedUserType ]
      checkMeSubscriptions (Just localAlternativeId) (Just $ CR calculatedUserType)
        (changeRoleBinding userId Nothing)
      PerspectContext context <- lift $ getPerspectContext contextId
      liftAff $ equal (Just $ CR calculatedUserType) context.preferredUserRoleType

  test "clears a calculated preference that no longer computes a local participant" $
    withFixture localPeer [] [] do
      void $ setPreferredUserRoleType contextId [ CR calculatedUserType ]
      checkMeSubscriptions Nothing Nothing (changeRoleBinding userId Nothing)
      PerspectContext context <- lift $ getPerspectContext contextId
      liftAff $ equal Nothing context.preferredUserRoleType

preparePublicFiller :: MonadPerspectivesTransaction RoleInstance
preparePublicFiller = do
  let publicFiller = RoleInstance $ createPublicIdentifier "https://example.org/instances/" (takeGuid $ unwrap visibleId)
  hidden <- lift $ getEnumeratedRole hiddenType
  lift $ cacheInDomeinFile hiddenType $ over EnumeratedRole
    ( \role -> role
        { publicFiller = Just true
        , binding = Just $ ST $ QT.RoleInContext { context: contextType, role: visibleType }
        }
    )
    hidden
  lift $ void $ cacheEntity publicFiller $ PerspectRol defaultRolRecord
    { id = publicFiller
    , context = contextId
    , pspType = visibleType
    , properties = Object.singleton (unwrap visibleProperty) [ Value "2.0" ]
    }
  pure publicFiller

publicBindingDelta :: RoleInstance -> RoleBindingDelta
publicBindingDelta filler = RoleBindingDelta
  { filled: hiddenId
  , filledType: hiddenType
  , filler: Just filler
  , fillerType: Just visibleType
  , oldFiller: Nothing
  , oldFillerType: Nothing
  , deltaType: SetFirstBinding
  , subject: ENR userType
  , resourceKey: unwrap hiddenId <> "#binding"
  , resourceVersion: 1
  }

assertPrivateFillerRejected :: forall a. Either Exception.Error a -> MonadPerspectivesTransaction Unit
assertPrivateFillerRejected = case _ of
  Left err -> liftAff $ assert "The error must explain the public filler requirement"
    (contains (Pattern "requires a public filler") $ Exception.message err)
  Right _ -> liftAff $ assert "A private filler must be rejected" false

checkMeSubscriptions
  :: Maybe RoleInstance
  -> Maybe RoleType
  -> MonadPerspectivesTransaction Unit
  -> MonadPerspectivesTransaction Unit
checkMeSubscriptions expectedMe expectedType action = do
  meResults <- liftEffect $ Ref.new []
  typeResults <- liftEffect $ Ref.new []
  result <- try do
    lift $ registerSupportedEffect 1001 (captureResults meResults) getMe contextId false
    lift $ registerSupportedEffect 1002 (captureResults typeResults)
      (map (Value <<< roletype2string) <<< getMyType)
      contextId
      false
    initialMeResults <- liftEffect $ Ref.read meResults
    initialTypeResults <- liftEffect $ Ref.read typeResults
    liftAff $ equal [ [ unwrap userId ] ] initialMeResults
    liftAff $ equal 1 (length initialTypeResults)
    action
    Transaction { correlationIdentifiers } <- AA.get
    liftAff $ assert "The Me-instance subscription must be scheduled for refresh" (elem 1001 correlationIdentifiers)
    liftAff $ assert "The Me-type subscription must be scheduled for refresh" (elem 1002 correlationIdentifiers)
    phase2 true (ENR userType) unit
    actualMeResults <- liftEffect $ Ref.read meResults
    actualTypeResults <- liftEffect $ Ref.read typeResults
    liftAff $ equal (initialMeResults <> [ maybe [] (singleton <<< unwrap) expectedMe ]) actualMeResults
    liftAff $ equal (initialTypeResults <> [ maybe [] (singleton <<< roletype2string) expectedType ]) actualTypeResults
  lift $ unregisterSupportedEffect 1001
  lift $ unregisterSupportedEffect 1002
  case result of
    Left err -> throwError err
    Right _ -> pure unit

captureResults :: Ref.Ref (Array (Array String)) -> ApiEffect
captureResults results = case _ of
  ResultWithWarnings _ values _ -> Ref.modify_ (_ <> [ values ]) results
  ErrorWithWarnings _ message _ -> Exception.throw message

type FilledContext =
  { role :: RoleInstance
  , context :: ContextInstance
  , expected :: Array SignedDelta
  , excluded :: Array SignedDelta
  }

addFilledContext :: String -> EnumeratedRoleType -> RoleInstance -> Boolean -> MonadPerspectivesTransaction FilledContext
addFilledContext name subjectType filler locallyFilled = do
  let
    cid = ContextInstance $ "def:#" <> name
    rid = RoleInstance $ "def:#" <> name <> "-user"
    visible = RoleInstance $ "def:#" <> name <> "-visible"
    hidden = RoleInstance $ "def:#" <> name <> "-hidden"
    external = RoleInstance $ unwrap cid <> "$External"
    roleIsLocal = locallyFilled && subjectType == userType
    constructContext = signed
      { resourceKey: unwrap cid
      , resourceVersion: 1
      , deltaType: "ConstructEmptyContext"
      , deltaFamily: "UniverseContextDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , subjectKind: "ENR"
      , id: cid
      , contextType
      , subject: unwrap userType
      }
    constructRole role roleType = signed
      { resourceKey: unwrap role
      , resourceVersion: 0
      , deltaType: if roleType == externalType then "ConstructExternalRole" else "ConstructEmptyRole"
      , deltaFamily: "UniverseRoleDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , subjectKind: "ENR"
      , roleInstance: role
      , id: cid
      , contextType
      , roleType
      , authorizedRole: if roleType == externalType then Just $ unwrap userType else Nothing
      , authorizedRoleKind: if roleType == externalType then Just "ENR" else Nothing
      , subject: unwrap userType
      }
    linkRole role roleType = signed
      { resourceKey: unwrap role
      , resourceVersion: 1
      , deltaType: "AddRoleInstancesToContext"
      , deltaFamily: "ContextDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , subjectKind: "ENR"
      , contextInstance: cid
      , contextType
      , roleInstance: role
      , roleType
      , subject: unwrap userType
      }
    linkExternal = signed
      { resourceKey: unwrap external
      , resourceVersion: 1
      , deltaType: "AddExternalRole"
      , deltaFamily: "ContextDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , subjectKind: "ENR"
      , contextInstance: cid
      , contextType
      , roleInstance: external
      , roleType: externalType
      , subject: unwrap userType
      }
    propertyDelta = signed
      { resourceKey: unwrap visible <> "#" <> unwrap visibleProperty
      , resourceVersion: 1
      , deltaType: "SetProperty"
      , deltaFamily: "RolePropertyDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , subjectKind: "ENR"
      , id: visible
      , roleType: visibleType
      , property: visibleProperty
      , values: [ Value name ]
      , subject: unwrap userType
      }
  lift do
    void $ cacheEntity cid $ PerspectContext defaultContextRecord
      { id = cid
      , pspType = contextType
      , buitenRol = external
      , me = if roleIsLocal then Just rid else Nothing
      , preferredUserRoleType = if roleIsLocal then Just (ENR subjectType) else Nothing
      , rolInContext = Object.fromFoldable
          [ Tuple (unwrap subjectType) [ rid ]
          , Tuple (unwrap visibleType) [ visible ]
          , Tuple (unwrap hiddenType) [ hidden ]
          ]
      }
    for_ [ Tuple rid subjectType, Tuple visible visibleType, Tuple hidden hiddenType, Tuple external externalType ] \(Tuple role rt) ->
      void $ cacheEntity role $ PerspectRol defaultRolRecord
        { id = role
        , context = cid
        , pspType = rt
        , isMe = role == rid && roleIsLocal
        , properties = if role == visible then Object.singleton (unwrap visibleProperty) [ Value name ] else Object.empty
        }
    filledPointsTo rid filler
    fillerPointsTo filler rid
  fillerType <- lift $ roleType_ filler
  let
    bindingDelta = signed
      { resourceKey: unwrap rid <> "#binding"
      , resourceVersion: 1
      , deltaType: "SetFirstBinding"
      , deltaFamily: "RoleBindingDelta"
      , deltaFormatVersion: 5
      , universeEpoch: currentUniverseEpoch
      , subjectKind: "ENR"
      , filled: rid
      , filledType: subjectType
      , filler: Just filler
      , fillerType: Just fillerType
      , oldFiller: Nothing :: Maybe RoleInstance
      , oldFillerType: Nothing :: Maybe EnumeratedRoleType
      , subject: unwrap userType
      }
    constructionDeltas =
      [ constructContext
      , constructRole rid subjectType
      , linkRole rid subjectType
      , constructRole external externalType
      , linkExternal
      , bindingDelta
      ]
    visibleDeltas = [ constructRole visible visibleType, linkRole visible visibleType, propertyDelta ]
    hiddenDeltas = [ constructRole hidden hiddenType, linkRole hidden hiddenType ]
    expected = constructionDeltas <> if subjectType == userType then visibleDeltas else []
    excluded = hiddenDeltas <> if subjectType == userType then [] else visibleDeltas
  lift $ for_ (constructionDeltas <> visibleDeltas <> hiddenDeltas) storeDeltaFromSignedDelta
  pure { role: rid, context: cid, expected, excluded }

checkRecursiveInitialization :: Array FilledContext -> MonadPerspectivesTransaction Unit
checkRecursiveInitialization contexts = do
  transaction <- AA.get
  destinations <- lift $ transactieForEachUser transaction
  let recipient = PerspectivesUser "def:#remote-new"
  case Map.lookup (Peer (unschemePerspectivesUser recipient) recipient) destinations of
    Nothing -> liftAff $ assert "The new peer must receive a transaction" false
    Just (TransactionForPeer { deltas }) ->
      for_ contexts \filled -> do
        liftAff do
          for_ filled.expected \delta ->
            assert ("Missing recursive initialization delta: " <> show delta) (elem delta deltas)
          for_ filled.excluded \delta ->
            assert "Recursive initialization must respect each role's perspectives" (not $ elem delta deltas)
        local <- lift $ isMe filled.role
        PerspectContext ctxt <- lift $ getPerspectContext filled.context
        liftAff $ equal false local
        liftAff $ equal Nothing ctxt.me
        liftAff $ equal Nothing ctxt.preferredUserRoleType
  let previousRecipient = PerspectivesUser "def:#remote-old"
  case Map.lookup (Peer (unschemePerspectivesUser previousRecipient) previousRecipient) destinations of
    Nothing -> pure unit
    Just (TransactionForPeer { deltas }) ->
      liftAff $ for_ contexts \filled ->
        for_ filled.expected \delta ->
          assert "Recursive initialization must not be sent to the old peer" (not $ elem delta deltas)

replaceAndApply :: RoleInstance -> MonadPerspectivesTransaction Unit
replaceAndApply oldFiller = do
  void $ setBindingWithMode FillWithProvidedType userId newRemotePeer (Just $ replacementDelta oldFiller)
  Transaction { scheduledAssignments } <- AA.get
  case scheduledAssignments of
    [ RoleUnbinding filled (Just filler) _ ] -> do
      liftAff $ equal userId filled
      liftAff $ equal newRemotePeer filler
      changeRoleBinding filled (Just filler)
    _ -> liftAff $ assert "Replacement must schedule exactly one binding change" false

withFixture
  :: RoleInstance
  -> Array RoleInstance
  -> Array RoleInstance
  -> MonadPerspectivesTransaction Unit
  -> Aff Unit
withFixture oldFiller sameTypeAlternatives otherTypeAlternatives action = do
  name <- liftEffect $ cuid2 "bindingReplacement"
  runPerspectivesWithoutCouchdb name do
    setupInvertedQueryDatabase
    installModel
    void $ cacheEntity contextId $ PerspectContext defaultContextRecord
      { id = contextId
      , pspType = contextType
      , buitenRol = externalId
      , me = if oldFiller == localPeer then Just userId else Nothing
      , preferredUserRoleType = Just $ ENR userType
      , rolInContext = Object.fromFoldable
          [ Tuple (unwrap userType) ([ userId ] <> sameTypeAlternatives)
          , Tuple (unwrap otherUserType) otherTypeAlternatives
          , Tuple (unwrap visibleType) [ visibleId ]
          , Tuple (unwrap hiddenType) [ hiddenId ]
          ]
      }
    for_ [ localPeer, oldRemotePeer, newRemotePeer ] \rid ->
      void $ cacheEntity rid $ PerspectRol defaultRolRecord
        { id = rid
        , context = contextId
        , pspType = EnumeratedRoleType perspectivesUsers
        , isMe = rid == localPeer
        , properties = Object.fromFoldable
            [ Tuple perspectivesUsersPublicKey [ Value "test-public-key" ]
            , Tuple perspectivesUsersTransportPublicKey [ Value "test-transport-key" ]
            ]
        }
    for_ [ userId, remoteAlternativeId, localAlternativeId, otherLocalId, visibleId, hiddenId, externalId ] \rid ->
      void $ cacheEntity rid $ PerspectRol defaultRolRecord
        { id = rid
        , context = contextId
        , pspType =
            if rid == visibleId then visibleType
            else if rid == hiddenId then hiddenType
            else if rid == externalId then externalType
            else if rid == otherLocalId then otherUserType
            else userType
        , binding =
            if rid == userId then Just oldFiller
            else if rid == localAlternativeId || rid == otherLocalId then Just localPeer
            else if rid == remoteAlternativeId then Just oldRemotePeer
            else Nothing
        , isMe = rid == userId && oldFiller == localPeer
        , properties = if rid == visibleId then Object.singleton (unwrap visibleProperty) [ Value "visible-value" ] else Object.empty
        }
    for_
      ( [ contextDelta, externalLinkDelta, visiblePropertyDelta ]
          <> map roleDelta
            [ userId, visibleId, hiddenId, externalId, newRemotePeer, oldRemotePeer, localPeer, remoteAlternativeId, localAlternativeId, otherLocalId ]
          <> map membershipDelta
            [ userId, visibleId, hiddenId, newRemotePeer, oldRemotePeer, localPeer, remoteAlternativeId, localAlternativeId, otherLocalId ]
      )
      storeDeltaFromSignedDelta
    transaction <- liftAff $ createTransaction (ENR userType) true >>= new
    runReaderT action transaction

installModel :: MonadPerspectives Unit
installModel = do
  let
    origin = ArcPosition { line: 1, column: 1 }
    role rt kind = defaultEnumeratedRole (unwrap rt) (unwrap rt) kind (unwrap contextType) origin
    modelContext = defaultContext (unwrap contextType) "Context" Domain Nothing origin Nothing
    perspective rt = Perspective
      { id: unwrap rt
      , object: SQD (CDOM $ ST contextType) (RolGetter $ ENR rt)
          (RDOM $ ST $ QT.RoleInContext { context: contextType, role: rt })
          False
          False
      , displayName: unwrap rt
      , roleTypes: [ ENR rt ]
      , isEnumerated: true
      , roleVerbs: EM.empty
      , propertyVerbs:
          if rt == visibleType then EM.singleton (ContextState $ StateIdentifier $ unwrap contextType)
            [ PropertyVerbs (PSet [ ENP visibleProperty ]) (PSet [ Consult ]) ]
          else EM.empty
      , actions: EM.empty
      , selfOnly: rt == userType
      , authorOnly: false
      , isSelfPerspective: rt == userType
      , automaticStates: []
      , perspectiveStartPosition: Nothing
      }
  void $ storeDomeinFileInCache (ModelUri model) $ DomeinFile defaultDomeinFileRecord
    { id = ModelUri model
    , namespace = ModelUri model
    , contexts = Object.singleton (unwrap contextType) $ over Context
        (\c -> c { gebruikerRol = [ ENR userType, ENR otherUserType, CR calculatedUserType ] })
        modelContext
    , enumeratedRoles = Object.fromFoldable
        [ Tuple (unwrap userType) $ over EnumeratedRole
            (\r -> r { perspectives = [ perspective userType, perspective visibleType ] })
            (role userType UserRole)
        , Tuple (unwrap otherUserType) (role otherUserType UserRole)
        , Tuple (unwrap visibleType) $ over EnumeratedRole
            (\r -> r { properties = [ ENP visibleProperty ] })
            (role visibleType RoleInContext)
        , Tuple (unwrap hiddenType) (role hiddenType RoleInContext)
        , Tuple (unwrap bridgeType) (role bridgeType RoleInContext)
        , Tuple (unwrap externalType) (role externalType ExternalRole)
        ]
    , enumeratedProperties = Object.singleton (unwrap visibleProperty) $
        defaultEnumeratedProperty (unwrap visibleProperty) "Value" (unwrap visibleType) PString origin
    , calculatedRoles = Object.singleton (unwrap calculatedUserType) $ over CalculatedRole
        ( \r -> r
            { calculation = Q $ SQD (CDOM $ ST contextType) (RolGetter $ ENR userType)
                (RDOM $ ST $ QT.RoleInContext { context: contextType, role: userType })
                False
                False
            }
        )
        (defaultCalculatedRole (unwrap calculatedUserType) "CalculatedUser" UserRole (unwrap contextType) origin)
    }
  case typeUri2ModelUri perspectivesUsers of
    Nothing -> liftAff $ assert "The peer role must have a model URI" false
    Just systemModel -> do
      let
        peerRole = over EnumeratedRole
          (\r -> r { properties = map (\p -> ENP $ EnumeratedPropertyType p) [ perspectivesUsersPublicKey, perspectivesUsersTransportPublicKey ] })
          (defaultEnumeratedRole perspectivesUsers "Peer" UserRole (unwrap contextType) origin)
      void $ storeDomeinFileInCache (ModelUri systemModel) $ DomeinFile defaultDomeinFileRecord
        { id = ModelUri systemModel
        , namespace = ModelUri systemModel
        , enumeratedRoles = Object.singleton perspectivesUsers peerRole
        , enumeratedProperties = Object.fromFoldable $ map
            (\p -> Tuple p $ defaultEnumeratedProperty p p perspectivesUsers PString origin)
            [ perspectivesUsersPublicKey, perspectivesUsersTransportPublicKey ]
        }

signed :: forall a. WriteForeign a => a -> SignedDelta
signed payload = SignedDelta
  { author: PerspectivesUser "def:#local"
  , encryptedDelta: writeJSON payload
  , signature: Nothing
  }

contextDelta :: SignedDelta
contextDelta = signed
  { resourceKey: unwrap contextId
  , resourceVersion: 1
  , deltaType: "ConstructEmptyContext"
  , deltaFamily: "UniverseContextDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , id: contextId
  , contextType
  , subject: unwrap userType
  }

externalLinkDelta :: SignedDelta
externalLinkDelta = signed
  { resourceKey: unwrap externalId
  , resourceVersion: 1
  , deltaType: "AddExternalRole"
  , deltaFamily: "ContextDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , contextInstance: contextId
  , contextType
  , roleInstance: externalId
  , roleType: externalType
  , subject: unwrap userType
  }

roleDelta :: RoleInstance -> SignedDelta
roleDelta rid = signed
  { resourceKey: unwrap rid
  , resourceVersion: 0
  , deltaType: if rid == externalId then "ConstructExternalRole" else "ConstructEmptyRole"
  , deltaFamily: "UniverseRoleDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , roleInstance: rid
  , id: contextId
  , contextType
  , roleType:
      if rid == visibleId then visibleType
      else if rid == hiddenId then hiddenType
      else if rid == externalId then externalType
      else if elem rid [ localPeer, oldRemotePeer, newRemotePeer ] then EnumeratedRoleType perspectivesUsers
      else if rid == otherLocalId then otherUserType
      else userType
  , subject: unwrap userType
  , authorizedRole: if rid == externalId then Just $ unwrap userType else Nothing
  , authorizedRoleKind: if rid == externalId then Just "ENR" else Nothing
  }

membershipDelta :: RoleInstance -> SignedDelta
membershipDelta rid = signed
  { resourceKey: unwrap rid
  , resourceVersion: 1
  , deltaType: "AddRoleInstancesToContext"
  , deltaFamily: "ContextDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , contextInstance: contextId
  , contextType
  , roleInstance: rid
  , roleType:
      if rid == visibleId then visibleType
      else if rid == hiddenId then hiddenType
      else if elem rid [ localPeer, oldRemotePeer, newRemotePeer ] then EnumeratedRoleType perspectivesUsers
      else if rid == otherLocalId then otherUserType
      else userType
  , subject: unwrap userType
  }

replacementDelta :: RoleInstance -> SignedDelta
replacementDelta oldFiller = signed
  { resourceKey: unwrap userId <> "#binding"
  , resourceVersion: 2
  , deltaType: "ReplaceBinding"
  , deltaFamily: "RoleBindingDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , filled: userId
  , filledType: userType
  , filler: Just newRemotePeer
  , fillerType: Just $ EnumeratedRoleType perspectivesUsers
  , oldFiller: Just oldFiller
  , oldFillerType: Just $ EnumeratedRoleType perspectivesUsers
  , subject: unwrap userType
  }

firstBindingDelta :: SignedDelta
firstBindingDelta = signed
  { resourceKey: unwrap userId <> "#binding"
  , resourceVersion: 1
  , deltaType: "SetFirstBinding"
  , deltaFamily: "RoleBindingDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , filled: userId
  , filledType: userType
  , filler: Just newRemotePeer
  , fillerType: Just $ EnumeratedRoleType perspectivesUsers
  , oldFiller: Nothing :: Maybe RoleInstance
  , oldFillerType: Nothing :: Maybe EnumeratedRoleType
  , subject: unwrap userType
  }

visiblePropertyDelta :: SignedDelta
visiblePropertyDelta = signed
  { resourceKey: unwrap visibleId <> "#" <> unwrap visibleProperty
  , resourceVersion: 1
  , deltaType: "SetProperty"
  , deltaFamily: "RolePropertyDelta"
  , deltaFormatVersion: 5
  , universeEpoch: currentUniverseEpoch
  , subjectKind: "ENR"
  , id: visibleId
  , roleType: visibleType
  , property: visibleProperty
  , values: [ Value "visible-value" ]
  , subject: unwrap userType
  }

model :: String
model = "model://test.example#BindingReplacement"

contextType :: ContextType
contextType = ContextType $ model <> "$Context"

userType :: EnumeratedRoleType
userType = EnumeratedRoleType $ unwrap contextType <> "$User"

otherUserType :: EnumeratedRoleType
otherUserType = EnumeratedRoleType $ unwrap contextType <> "$OtherUser"

calculatedUserType :: CalculatedRoleType
calculatedUserType = CalculatedRoleType $ unwrap contextType <> "$CalculatedUser"

visibleType :: EnumeratedRoleType
visibleType = EnumeratedRoleType $ unwrap contextType <> "$Visible"

visibleProperty :: EnumeratedPropertyType
visibleProperty = EnumeratedPropertyType $ unwrap visibleType <> "$Value"

hiddenType :: EnumeratedRoleType
hiddenType = EnumeratedRoleType $ unwrap contextType <> "$Hidden"

bridgeType :: EnumeratedRoleType
bridgeType = EnumeratedRoleType $ unwrap contextType <> "$Bridge"

externalType :: EnumeratedRoleType
externalType = EnumeratedRoleType $ unwrap contextType <> "$External"

contextId :: ContextInstance
contextId = ContextInstance "def:#replacement-context"

userId :: RoleInstance
userId = RoleInstance "def:#replacement-user"

visibleId :: RoleInstance
visibleId = RoleInstance "def:#visible"

hiddenId :: RoleInstance
hiddenId = RoleInstance "def:#hidden"

externalId :: RoleInstance
externalId = RoleInstance "def:#replacement-context$External"

remoteAlternativeId :: RoleInstance
remoteAlternativeId = RoleInstance "def:#remote-alternative"

localAlternativeId :: RoleInstance
localAlternativeId = RoleInstance "def:#local-alternative"

otherLocalId :: RoleInstance
otherLocalId = RoleInstance "def:#other-local"

localPeer :: RoleInstance
localPeer = RoleInstance "def:#local"

oldRemotePeer :: RoleInstance
oldRemotePeer = RoleInstance "def:#remote-old"

newRemotePeer :: RoleInstance
newRemotePeer = RoleInstance "def:#remote-new"
