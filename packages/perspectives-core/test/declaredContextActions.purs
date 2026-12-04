-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- This program is free software: you can redistribute it and/or modify
-- it under the terms of the GNU General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
-- GNU General Public License for more details.
--
-- You should have received a copy of the GNU General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.
-- END LICENSE

module Test.DeclaredContextActions where

import Prelude

import Control.Monad.AvarMonadAsk as AA
import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Trans.Class (lift)
import Data.Either (Either(..), isLeft)
import Data.Foldable (for_)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String (Pattern(..), contains, joinWith)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (error, message)
import Foreign.Object as Object
import Parsing.String (eof)
import Perspectives.Assignment.RunAction (runContextAction, runContextActionWithArguments)
import Perspectives.Checking.PropertyProvenance (checkPropertyProvenance, findPropertyProvenance)
import Perspectives.CompileAssignment (withAuthoringRole)
import Perspectives.CompileTimeFacets (withCapturedBindings)
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction, RepeatingTransaction(..), popPendingSettledFrame, (##=))
import Perspectives.Data.EncodableMap as EM
import Perspectives.DomeinCache (removeDomeinFileFromCache, retrieveDomeinFile, storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.External.CoreModules (addAllExternalFunctions)
import Perspectives.Instances.ObjectGetters (getProperty)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo', toStableDomeinFile)
import Perspectives.Persistent (getPerspectContext, getPerspectRol)
import Perspectives.PerspectivesState (addBinding, lookupVariableBinding)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Action (DeclaredContextAction)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.InstanceIdentifiers (PerspectivesUser(..), Value(..))
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), StateSpec(..))
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.QueryFunction (QueryFunction(Constant))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.State (StateFulObject(..), constructState)
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..), StateIdentifier(..))
import Perspectives.Representation.Verbs (PropertyVerb(..), RoleVerb(..), RoleVerbList(..))
import Perspectives.RoleAssignment (fillerPointsTo)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable)
import Perspectives.Sidecar.NormalizeTypeNames (normalizeTypeNames, runInEnv)
import Perspectives.Sidecar.StableIdMapping (emptyStableIdMapping)
import Perspectives.Sync.Transaction (Transaction(..))
import Simple.JSON (readJSON, writeJSON)
import Test.BindingReplacement as Binding
import Test.VerificationBundles as Verification
import Test.RebootPropertyProvenance as ActionFixture
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Explicit context-action signatures" do
  test "compiles an imported target, a target-relative letA, and a sibling nested action" $
    withFixture do
      df@(DomeinFile compiled) <- lift $ compileSuccessfully $ library
        [ "  action Initialise"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    letA"
        , "      object <- create role Visible"
        , "    in"
        , "      Value = \"specific value\" for object"
        , "  case Caller"
        , "    external"
        , "      property Text (String)"
        , "    user Tester"
        , "      perspective on extern"
        , "        props (Text) verbs (SetPropertyValue)"
        , "      action Existing"
        , "        Text = \"nested\" for extern"
        ]
      signature <- lift $ declaration compiled.declaredContextActions (owner <> "$Initialise")
      liftAff do
        equal Binding.contextType signature.contextType
        equal (ENR Binding.userType) signature.userRoleType
      lift $ assertStableSignature df

  test "executes in the target context and preserves target authority through settled stages" $
    withFixture do
      compileAndStore $ library
        [ "  action SetVisible"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    Value = \"immediate\" for Visible"
        , "    once settled"
        , "      Value = \"settled\" for Visible"
        ]
      withAuthoringRole (ENR Binding.otherUserType)
        (\_ -> runContextAction (unwrap Binding.userType) (owner <> "$SetVisible") (unwrap Binding.contextId))
        unit
      values <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff $ equal [ Value "immediate" ] values
      stack <- lift $ AA.gets _.pendingSettledTransactions
      pending <- liftEffect $ popPendingSettledFrame stack
      case pending of
        [ SettledTransaction { transaction, authoringRole, capturedBindings } ] -> do
          liftAff $ equal (ENR Binding.userType) authoringRole
          withAuthoringRole authoringRole (\_ -> withCapturedBindings capturedBindings transaction) unit
        _ -> liftAff $ assert "Expected one target-authored continuation" false
      finalValues <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff $ equal [ Value "settled" ] finalValues
      Transaction caller <- AA.get
      liftAff $ equal (ENR Binding.userType) caller.authoringRole
      lift do
        actor <- lookupVariableBinding "currentactor"
        liftAff $ equal Nothing actor
        proof <- findPropertyProvenance (PerspectivesUser "def:#local") (ENR Binding.userType) Binding.visibleId Binding.visibleProperty [ SetPropertyValue ]
        case proof of
          Nothing -> liftAff $ assert "Expected target-local provenance" false
          Just provenance -> do
            liftAff do
              equal Binding.contextId provenance.evaluationContext
              equal Binding.userId provenance.subjectInstance
              equal Binding.visibleId provenance.objectInstance
            removeDomeinFileFromCache (ModelUri owner)
            verified <- checkPropertyProvenance (PerspectivesUser "def:#local") (ENR Binding.userType)
              Binding.visibleId
              Binding.visibleProperty
              SetPropertyValue
              provenance
            liftAff $ equal (Right unit) verified

  test "restores the caller's authoring role when a target-authored effect fails" $
    withFixture do
      Transaction caller <- AA.get
      result <- try $ withAuthoringRole (ENR Binding.otherUserType)
        (\_ -> throwError $ error "Target effect failed")
        unit
      Transaction restored <- AA.get
      liftAff do
        assert "The effect error must propagate" $ isLeft result
        equal caller.authoringRole restored.authoringRole

  for_
    [ { name: "unknown actor", actor: "target:Context$Missing", target: "target:Context", reason: "Cannot resolve action user role" }
    , { name: "non-user actor", actor: "target:Context$Visible", target: "target:Context", reason: "requires a user role represented" }
    , { name: "unknown context", actor: "target:Context$User", target: "target:Missing", reason: "UnknownContext" }
    ]
    \example -> test ("rejects an invalid signature: " <> example.name) $
      withFixture do
        result <- lift $ compileSource $ library
          [ "  action Invalid"
          , "    for " <> example.actor
          , "    in " <> example.target
          , "    Value = \"forbidden\" for Visible"
          ]
        liftAff case result of
          Left failure -> assert failure $ contains (Pattern example.reason) failure
          Right _ -> assert "An invalid signature must fail compilation" false

  test "does not grant property verbs that the target actor lacks" $
    withFixture do
      result <- lift $ compileSource $ library
        [ "  action Forbidden"
        , "    for target:Context$OtherUser"
        , "    in target:Context"
        , "    Value = \"forbidden\" for Visible"
        ]
      liftAff case result of
        Left failure -> assert failure $ contains (Pattern "UnauthorizedForProperty") failure
        Right _ -> assert "The action must not add write permissions" false

  test "rejects a user role that is not represented in the target context" $
    withFixture do
      result <- lift $ compileSource $ library
        [ "  case Other"
        , "    user Someone"
        , "  action Invalid"
        , "    for target:Context$User"
        , "    in Other"
        , "    Value = \"forbidden\" for Visible"
        ]
      liftAff case result of
        Left failure -> assert failure $ contains (Pattern "requires a user role represented") failure
        Right _ -> assert "The signature must relate the actor to its target context" false

  test "rejects duplicate model-owned action names" $
    withFixture do
      result <- lift $ compileSource $ plainAction "Duplicate" <> joinWith "\n"
        [ "  action Duplicate"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    Value = \"duplicate\" for Visible"
        , ""
        ]
      liftAff case result of
        Left failure -> assert failure $ contains (Pattern "Duplicate action declaration") failure
        Right _ -> assert "Action lookup must not silently overwrite another declaration" false

  test "rejects a different local actor at execution" $
    withFixture do
      compileAndStore (plainAction "SetVisible")
      result <- try $ runContextAction (unwrap Binding.otherUserType) (owner <> "$SetVisible") (unwrap Binding.contextId)
      liftAff case result of
        Left failure -> assert (message failure) $ contains (Pattern "incompatible user role type") (message failure)
        Right _ -> assert "An unrelated actor must not acquire the signature's authority" false

  test "rejects execution in a context that does not satisfy the signature" $
    withFixture do
      compileAndStore (plainAction "SetVisible")
      lift do
        PerspectContext context <- getPerspectContext Binding.contextId
        void $ cacheEntity Binding.contextId $ PerspectContext context { pspType = ContextType owner }
      result <- try $ runContextAction (unwrap Binding.userType) (owner <> "$SetVisible") (unwrap Binding.contextId)
      liftAff $ assert "The actual context type must satisfy the signature" $ isLeft result

  test "dispatches a compiled runContextAction statement to its defining model" $
    withFixture do
      lift addAllExternalFunctions
      compileAndStore $ plainAction "SetVisible" <> joinWith "\n"
        [ "    once settled"
        , "      Value = \"settled\" for Visible"
        , "  action Forward"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    runContextAction " <> owner <> "$SetVisible for target:Context$User in currentcontext"
        , ""
        ]
      runContextAction (unwrap Binding.userType) (owner <> "$Forward") (unwrap Binding.contextId)
      values <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff $ equal [ Value "settled" ] values

  test "retains declared actions through JSON serialization" $
    withFixture do
      df <- lift $ compileSuccessfully (plainAction "SetVisible")
      case readJSON (writeJSON df) of
        Left errors -> liftAff $ assert (show errors) false
        Right (DomeinFile restored) -> do
          signature <- lift $ declaration restored.declaredContextActions (owner <> "$SetVisible")
          liftAff $ equal Binding.contextType signature.contextType

  test "evaluates typed context, role and value arguments in the caller and captures them through settlement" $
    withFixture do
      lift addAllExternalFunctions
      initial <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      compileAndStore $ library
        [ "  action Forward"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    runContextAction " <> owner <> "$Capture(currentcontext, Visible, Visible >> Value) for target:Context$User in currentcontext"
        , "  action Capture(source: context target:Context, item: role target:Context$Visible, text: String)"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    Value = \"immediate\" for item"
        , "    once settled"
        , "      Value = text for source >> Visible"
        ]
      runContextAction (unwrap Binding.userType) (owner <> "$Forward") (unwrap Binding.contextId)
      final <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff $ equal initial final
      lift do
        text <- lookupVariableBinding "text"
        liftAff $ equal Nothing text

  test "passes parameters to nested context and perspective actions without losing caller bindings" $
    withFixture do
      lift addAllExternalFunctions
      compileAndStore $ library
        [ "  case Caller"
        , "    external"
        , "      property Text (String)"
        , "      property CallerText (String)"
        , "    user Tester filledBy target:Context$User"
        , "      perspective on extern"
        , "        props (Text, CallerText) verbs (SetPropertyValue)"
        , "        action SetText(text: String)"
        , "          Text = text"
        , "          once settled"
        , "            runContextAction Store(text + \" settled\") for Tester in currentcontext"
        , "      action Store(text: String)"
        , "        Text = text for extern"
        , "      action Nested(text: String)"
        , "        runRoleAction SetText(text) for Tester on extern in currentcontext"
        , "      action Forward"
        , "        letA"
        , "          text <- \"caller\""
        , "        in"
        , "          runContextAction Nested(\"parameter\") for Tester in currentcontext"
        , "          CallerText = text for extern"
        ]
      caller <- lift $ ActionFixture.newTester owner "Caller" Binding.userId
      runContextAction (owner <> "$Caller$Tester") "Forward" (unwrap caller.context)
      PerspectContext context <- lift $ getPerspectContext caller.context
      values <- lift (context.buitenRol ##= getProperty (EnumeratedPropertyType $ owner <> "$Caller$External$Text"))
      callerValues <- lift (context.buitenRol ##= getProperty (EnumeratedPropertyType $ owner <> "$Caller$External$CallerText"))
      liftAff do
        equal [ Value "parameter settled" ] values
        equal [ Value "caller" ] callerValues

  for_
    [ { name: "missing argument", parameters: "text: String", arguments: "", reason: "WrongNumberOfArguments" }
    , { name: "extra argument", parameters: "text: String", arguments: "\"one\", \"two\"", reason: "WrongNumberOfArguments" }
    , { name: "wrong value type", parameters: "text: String", arguments: "12", reason: "Action argument" }
    , { name: "wrong context type", parameters: "source: context target:Context", arguments: "Visible", reason: "Action argument" }
    , { name: "wrong role type", parameters: "item: role target:Context$Visible", arguments: "Hidden", reason: "Action argument" }
    , { name: "duplicate parameter", parameters: "text: String, text: String", arguments: "\"one\", \"two\"", reason: "Duplicate action parameter" }
    , { name: "reserved parameter", parameters: "currentactor: String", arguments: "\"one\"", reason: "Reserved action parameter" }
    , { name: "query keyword parameter", parameters: "context: String", arguments: "\"one\"", reason: "Reserved action parameter" }
    , { name: "unknown context type", parameters: "source: context target:Missing", arguments: "currentcontext", reason: "UnknownContext" }
    , { name: "unknown role type", parameters: "item: role target:Context$Missing", arguments: "Visible", reason: "UnknownRole" }
    , { name: "relational argument", parameters: "text: String", arguments: "\"one\" union \"two\"", reason: "must be functional" }
    ]
    \example -> test ("rejects typed action arguments: " <> example.name) $
      withFixture do
        result <- lift $ compileSource $ library
          [ "  action Forward"
          , "    for target:Context$User"
          , "    in target:Context"
          , "    runContextAction " <> owner <> "$Target(" <> example.arguments <> ") for target:Context$User in currentcontext"
          , "  action Target(" <> example.parameters <> ")"
          , "    for target:Context$User"
          , "    in target:Context"
          , "    Value = \"unchanged\" for Visible"
          ]
        liftAff case result of
          Left failure -> assert failure $ contains (Pattern example.reason) failure
          Right _ -> assert "The call must fail compilation" false

  for_
    [ { name: "missing argument", arguments: [] }
    , { name: "empty argument", arguments: [ [] ] }
    , { name: "multiple values", arguments: [ [ "one", "two" ] ] }
    ]
    \example -> test ("rejects invalid runtime arguments and restores caller bindings: " <> example.name) $
      withFixture do
        compileAndStore $ library
          [ "  action Target(text: String)"
          , "    for target:Context$User"
          , "    in target:Context"
          , "    Value = text for Visible"
          ]
        lift $ addBinding "text" [ "caller" ]
        Transaction caller <- AA.get
        result <- try $ runContextActionWithArguments (unwrap Binding.userType) (owner <> "$Target") (unwrap Binding.contextId) example.arguments
        Transaction restored <- AA.get
        callerText <- lift $ lookupVariableBinding "text"
        liftAff do
          assert "Argument cardinality must also be checked at runtime" $ isLeft result
          equal (Just [ "caller" ]) callerText
          equal caller.authoringRole restored.authoringRole

  test "propagates an empty caller query as an argument error without executing the target" $
    withFixture do
      lift addAllExternalFunctions
      initial <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      compileAndStore $ library
        [ "  action Forward"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    runContextAction " <> owner <> "$Target(filter Visible with false) for target:Context$User in currentcontext"
        , "  action Target(item: role target:Context$Visible)"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    Value = \"not executed\" for Visible"
        ]
      result <- try $ runContextAction (unwrap Binding.userType) (owner <> "$Forward") (unwrap Binding.contextId)
      final <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff do
        assert "An empty functional query must fail explicitly" $ isLeft result
        equal initial final

  test "retains typed signatures through serialization, normalization and calls from another model" $
    withFixture do
      lift addAllExternalFunctions
      df@(DomeinFile compiled) <- lift $ compileSuccessfully $ library
        [ "  action Target(source: context target:Context, item: role target:Context$Visible, text: String)"
        , "    for target:Context$User"
        , "    in target:Context"
        , "    Value = text for item"
        ]
      case readJSON (writeJSON df) of
        Left failure -> liftAff $ assert (show failure) false
        Right (decoded :: DomeinFile Readable) -> do
          let
            stableContext = ContextType "model://test.example#stable$context"
            mapping = emptyStableIdMapping
              { modelIdentifier = ModelUri "model://test.example#stable"
              , contextCuids = Object.fromFoldable [ Tuple Binding.model "stable", Tuple (unwrap Binding.contextType) "context" ]
              , roleCuids = Object.fromFoldable [ Tuple (unwrap Binding.userType) "user", Tuple (unwrap Binding.visibleType) "visible" ]
              }
            DomeinFile normalized = runInEnv (Map.singleton Binding.model mapping) (normalizeTypeNames decoded)
          liftAff case normalized.actionParameters >>= Object.lookup (owner <> "$Target") of
            Just [ source, _, _ ] -> equal (CDOM $ UET stableContext) source.domain
            _ -> assert "Normalized parameter metadata must retain readable action identities" false
          lift $ void $ storeDomeinFileInCache (ModelUri owner) (toStableDomeinFile decoded)
      liftAff $ assert "The compiled model must have parameter metadata" $ compiled.actionParameters /= Nothing
      let consumer = "model://test.example#ActionConsumer"
      lift do
        caller <- compileSuccessfully $ joinWith "\n"
          [ "domain " <> consumer
          , "  use target for " <> Binding.model
          , "  use library for " <> owner
          , "  action Forward"
          , "    for target:Context$User"
          , "    in target:Context"
          , "    runContextAction library:Target(currentcontext, Visible, \"imported\") for target:Context$User in currentcontext"
          , ""
          ]
        void $ storeDomeinFileInCache (ModelUri consumer) (toStableDomeinFile caller)
      runContextAction (unwrap Binding.userType) (consumer <> "$Forward") (unwrap Binding.contextId)
      values <- lift (Binding.visibleId ##= getProperty Binding.visibleProperty)
      liftAff $ equal [ Value "imported" ] values

  test "accepts specialised context and role arguments" $
    withFixture do
      lift addAllExternalFunctions
      compileAndStore $ library
        [ "  use this for " <> owner
        , "  case Base"
        , "    external"
        , "      property Text (String)"
        , "    user Tester filledBy target:Context$User"
        , "      perspective on extern"
        , "        props (Text) verbs (SetPropertyValue)"
        , "  case Derived"
        , "    aspect this:Base"
        , "    user Tester"
        , "      aspect this:Base$Tester"
        , "      action Forward"
        , "        runContextAction this:Accept(currentcontext, currentactor, \"inherited\") for Tester in currentcontext"
        , "  action Accept(source: context this:Base, item: role this:Base$Tester, text: String)"
        , "    for this:Base$Tester"
        , "    in this:Base"
        , "    Text = text for extern"
        ]
      caller <- lift $ ActionFixture.newTester owner "Derived" Binding.userId
      runContextAction (owner <> "$Derived$Tester") "Forward" (unwrap caller.context)
      PerspectContext context <- lift $ getPerspectContext caller.context
      values <- lift (context.buitenRol ##= getProperty (EnumeratedPropertyType $ owner <> "$Base$External$Text"))
      liftAff $ equal [ Value "inherited" ] values

  test "executes a typed declared action through a calculated actor" $
    withFixture do
      lift addAllExternalFunctions
      compileAndStore $ library
        [ "  use this for " <> owner
        , "  case Local"
        , "    external"
        , "      property Text (String)"
        , "    user Tester filledBy target:Context$User"
        , "    user Manager = Tester"
        , "      perspective on extern"
        , "        props (Text) verbs (SetPropertyValue)"
        , "      action Forward"
        , "        runContextAction this:Target(\"calculated\") for Manager in currentcontext"
        , "    user Other filledBy target:Context$User"
        , "  action Target(text: String)"
        , "    for this:Local$Manager"
        , "    in this:Local"
        , "    Text = text for extern"
        ]
      target <- lift $ ActionFixture.newTester owner "Local" Binding.userId
      runContextAction (owner <> "$Local$Manager") "Forward" (unwrap target.context)
      PerspectContext context <- lift $ getPerspectContext target.context
      values <- lift (context.buitenRol ##= getProperty (EnumeratedPropertyType $ owner <> "$Local$External$Text"))
      liftAff $ equal [ Value "calculated" ] values
      other <- lift $ ActionFixture.newRole target.context (owner <> "$Local$Other")
      lift do
        ActionFixture.linkRole other Binding.userId
        PerspectRol role <- getPerspectRol other
        void $ cacheEntity other $ PerspectRol role { isMe = true }
      result <- try $ runContextActionWithArguments (owner <> "$Local$Other") (owner <> "$Target")
        (unwrap target.context)
        [ [ "forbidden" ] ]
      final <- lift (context.buitenRol ##= getProperty (EnumeratedPropertyType $ owner <> "$Local$External$Text"))
      liftAff do
        assert "Another local role must belong to the declared actor calculation" $ isLeft result
        equal values final

owner :: String
owner = "model://test.example#ActionLibrary"

library :: Array String -> String
library body =
  joinWith "\n"
    ( [ "domain " <> owner
      , "  use target for " <> Binding.model
      ] <> body
    ) <> "\n"

plainAction :: String -> String
plainAction name = library
  [ "  action " <> name
  , "    for target:Context$User"
  , "    in target:Context"
  , "    Value = \"specific value\" for Visible"
  ]

compileSource :: String -> MonadPerspectives (Either String (DomeinFile Readable))
compileSource source = do
  parsed <- liftAff $ runIndentParser source (domain <* eof)
  case parsed of
    Left failure -> pure $ Left $ show failure
    Right ast -> do
      Tuple result state <- liftAff $ runPhaseTwo' (traverseDomain ast)
      case result of
        Left failure -> pure $ Left $ show failure
        Right (DomeinFile df) -> do
          compiled <- phaseThree df state.postponedStateQualifiedParts Nil
          pure case compiled of
            Left failure -> Left $ show failure
            Right (Tuple output _) -> Right $ DomeinFile output

compileSuccessfully :: String -> MonadPerspectives (DomeinFile Readable)
compileSuccessfully source = compileSource source >>= case _ of
  Left failure -> throwError $ error failure
  Right df -> pure df

compileAndStore :: String -> MonadPerspectivesTransaction Unit
compileAndStore source = lift do
  df <- compileSuccessfully source
  void $ storeDomeinFileInCache (ModelUri owner) (toStableDomeinFile df)

declaration
  :: Maybe (Object.Object DeclaredContextAction)
  -> String
  -> MonadPerspectives DeclaredContextAction
declaration declarations name = case declarations >>= Object.lookup name of
  Nothing -> throwError $ error $ "Missing action declaration: " <> name
  Just signature -> pure signature

assertStableSignature :: DomeinFile Readable -> MonadPerspectives Unit
assertStableSignature df = do
  let
    stableContext = "model://test.example#stable$context"
    stableUser = "model://test.example#stable$context$user"
    mapping = emptyStableIdMapping
      { modelIdentifier = ModelUri "model://test.example#stable"
      , contextCuids = Object.fromFoldable [ Tuple Binding.model "stable", Tuple (unwrap Binding.contextType) "context" ]
      , roleCuids = Object.singleton (unwrap Binding.userType) "user"
      }
    DomeinFile normalized = runInEnv (Map.singleton Binding.model mapping) (normalizeTypeNames df)
  signature <- declaration normalized.declaredContextActions (owner <> "$Initialise")
  liftAff do
    equal (ContextType stableContext) signature.contextType
    equal (ENR $ EnumeratedRoleType stableUser) signature.userRoleType

withFixture :: MonadPerspectivesTransaction Unit -> Aff Unit
withFixture action = Verification.withSigningFixture true \_ -> do
  lift do
    void $ AA.modify \state -> state { perspectivesUser = PerspectivesUser "def:#local" }
    DomeinFile target <- retrieveDomeinFile (ModelUri Binding.model)
    let
      enable (EnumeratedRole actor) = EnumeratedRole actor
        { perspectives = map
            ( \(Perspective perspective) -> Perspective perspective
                { propertyVerbs = map (map \(PropertyVerbs props _) -> PropertyVerbs props (PSet [ Consult, SetPropertyValue ])) perspective.propertyVerbs
                , roleVerbs = EM.singleton (ContextState $ StateIdentifier $ unwrap Binding.contextType) (Including [ Create ])
                }
            )
            actor.perspectives
        }
      state = constructState (StateIdentifier $ unwrap Binding.contextType) "Context"
        (Q $ SQD (CDOM $ ST Binding.contextType) (Constant PBool "true") (VDOM PBool Nothing) True True)
        (Cnt Binding.contextType)
        []
    void $ storeDomeinFileInCache (ModelUri Binding.model) $ DomeinFile target
      { contexts = Object.update
          ( \(Context context) -> Just $ Context context
              { rolInContext = [ ENR Binding.visibleType, ENR Binding.hiddenType ] }
          )
          (unwrap Binding.contextType)
          target.contexts
      , enumeratedRoles = Object.update (Just <<< enable) (unwrap Binding.userType) target.enumeratedRoles
      , states = Object.singleton (unwrap Binding.contextType) state
      }
    for_ [ Binding.userId, Binding.otherLocalId ] \id -> do
      PerspectRol actor <- getPerspectRol id
      void $ cacheEntity id $ PerspectRol actor { binding = Just Binding.localPeer, isMe = true }
      fillerPointsTo Binding.localPeer id
    PerspectContext context <- getPerspectContext Binding.contextId
    void $ cacheEntity Binding.contextId $ PerspectContext context
      { me = Just Binding.userId
      , rolInContext = Object.insert (unwrap Binding.otherUserType) [ Binding.otherLocalId ] context.rolInContext
      }
  action
