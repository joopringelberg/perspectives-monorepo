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
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
-- GNU General Public License for more details.
--
-- You should have received a copy of the GNU General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.
-- END LICENSE

module Test.Query.DescriptionCompiler where

import Prelude

import Control.Monad.Free (Free)
import Data.Array (null)
import Data.Either (Either(..))
import Data.Foldable (any, for_)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String (Pattern(..), contains)
import Data.String (Replacement(..), replace, split, joinWith)
import Data.Array (dropWhile, takeWhile)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Node.Encoding (Encoding(..))
import Node.FS.Aff (readTextFile)
import Foreign.Object (lookup)
import Foreign.Object as Object
import Perspectives.CoreTypes (Warning)
import Perspectives.DomeinFile (DomeinFile(..), DomeinFileRecord, defaultDomeinFileRecord)
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.External.CoreModules (addAllExternalFunctions)
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo', toStableDomeinFile)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.PerspectivesState (getWarnings)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), RoleInContext(..), range)
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.CalculatedProperty (CalculatedProperty(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.Context (ContextKind(..), defaultContext)
import Perspectives.Representation.EnumeratedRole (defaultEnumeratedRole)
import Perspectives.Representation.ExplicitSet (isElementOf)
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), StateSpec(..))
import Perspectives.Parsing.Arc.Position (arcParserStartPosition)
import Perspectives.Representation.TypeIdentifiers (RoleKind(UserRole))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.ThreeValuedLogic as THREE
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..), StateIdentifier(..))
import Perspectives.Representation.Verbs as Verbs
import Perspectives.SideCar.PhantomTypedNewtypes (Stable, ModelUri(..))
import Test.Perspectives.Utils (runP)
import Test.Unit (TestF, suite, test)
import Test.Unit.Assert (assert)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

modelUri :: String
modelUri = "model://perspectives.domains#DescriptionCompilerTest"

-- Unlike expression-parser tests, these assertions inspect typed compiler output.
compileModel
  :: String
  -> (Array PerspectivesError -> Aff Unit)
  -> (DomeinFileRecord Stable -> Array Warning -> Aff Unit)
  -> Aff Unit
compileModel source onError onSuccess = do
  parsed <- runIndentParser ("domain " <> modelUri <> "\n" <> source) domain
  case parsed of
    Left err -> assert (show err) false
    Right root -> do
      Tuple result state <- runPhaseTwo' (traverseDomain root)
      case result of
        Left errors -> onError errors
        Right (DomeinFile df) -> do
          Tuple compiled warnings <- runP do
            addAllExternalFunctions
            when (contains (Pattern "model://perspectives.domains#Utilities") source) do
              void $ storeDomeinFileInCache (ModelUri "model://perspectives.domains#Utilities")
                (DomeinFile defaultDomeinFileRecord { id = ModelUri "model://perspectives.domains#Utilities", namespace = ModelUri "model://perspectives.domains#Utilities" })
              void $ storeDomeinFileInCache (ModelUri modelUri) (toStableDomeinFile $ DomeinFile df)
              let
                system = "model://perspectives.domains#System"
                social = system <> "$SocialEnvironment"
                world = system <> "$TheWorld"
                person = social <> "$Persons"
                identity = world <> "$PerspectivesUsers"
              void $ storeDomeinFileInCache (ModelUri system) $ DomeinFile defaultDomeinFileRecord
                { id = ModelUri system
                , namespace = ModelUri system
                , contexts = Object.fromFoldable
                    [ Tuple social (defaultContext social "SocialEnvironment" Case Nothing arcParserStartPosition Nothing)
                    , Tuple world (defaultContext world "TheWorld" Case Nothing arcParserStartPosition Nothing)
                    ]
                , enumeratedRoles = Object.fromFoldable
                    [ Tuple person (defaultEnumeratedRole person "Persons" UserRole social arcParserStartPosition)
                    , Tuple identity (defaultEnumeratedRole identity "PerspectivesUsers" UserRole world arcParserStartPosition)
                    ]
                }
            compiled <- phaseThree df state.postponedStateQualifiedParts Nil
            warnings <- getWarnings
            pure $ Tuple compiled warnings
          case compiled of
            Left errors -> onError errors
            Right (Tuple corrected _) -> onSuccess (unwrap $ toStableDomeinFile (DomeinFile corrected)) warnings

roleQuery :: String -> DomeinFileRecord Stable -> Maybe QueryFunctionDescription
roleQuery name df = case lookup (modelUri <> "$" <> name) df.calculatedRoles of
  Just (CalculatedRole { calculation: Q query }) -> Just query
  _ -> Nothing

propertyQuery :: String -> DomeinFileRecord Stable -> Maybe QueryFunctionDescription
propertyQuery name df = case lookup (modelUri <> "$" <> name) df.calculatedProperties of
  Just (CalculatedProperty { calculation: Q query }) -> Just query
  _ -> Nothing

compiles
  :: String
  -> String
  -> (DomeinFileRecord Stable -> Maybe QueryFunctionDescription)
  -> (QueryFunctionDescription -> Boolean)
  -> Free TestF Unit
compiles title source select matches = test title $
  compileModel source
    (\errors -> assert (show errors) false)
    \df _ -> case select df of
      Nothing -> assert "Expected a compiled calculation" false
      Just query -> assert ("Unexpected typed query: " <> show query) (matches query)

-- | Like `compiles`, but also checks whether a compiler warning whose message contains `warningTag` was given.
compilesWarning
  :: String
  -> String
  -> (DomeinFileRecord Stable -> Maybe QueryFunctionDescription)
  -> (QueryFunctionDescription -> Boolean)
  -> String
  -> Boolean
  -> Free TestF Unit
compilesWarning title source select matches warningTag expectWarning = test title $
  compileModel source
    (\errors -> assert (show errors) false)
    \df warnings -> do
      case select df of
        Nothing -> assert "Expected a compiled calculation" false
        Just query -> assert ("Unexpected typed query: " <> show query) (matches query)
      let warned = any (\{ message } -> contains (Pattern warningTag) message) warnings
      if expectWarning then assert ("Expected a warning " <> warningTag <> ", got: " <> show warnings) warned
      else assert ("Did not expect a warning " <> warningTag <> ", got: " <> show warnings) (not warned)

rejects :: String -> String -> (PerspectivesError -> Boolean) -> Free TestF Unit
rejects title source matches = test title $
  compileModel source
    ( \errors -> do
        assert "Expected at least one compiler error" (not $ null errors)
        for_ errors \err -> assert ("Unexpected error: " <> show err) (matches err)
    )
    (\_ _ -> assert "Expected the compiler to reject this query" false)

theSuite :: Free TestF Unit
theSuite = suite "Perspectives.Query.DescriptionCompiler" do
  test "Compile the reusable SortedRole aspect and its initialization action" do
    source <- readTextFile UTF8 "src/model/systemmodels/perspectivesSysteem@7.0.arc"
    let
      aspect = joinWith "\n" $ takeWhile (_ /= "  -- PDRDEPENDENCY") $
        dropWhile (_ /= "  thing SortedRole") (split (Pattern "\n") source)
      localAspect = replace (Pattern "sys:SortedRole") (Replacement (modelUri <> "$SortedRole")) aspect
    assert "The test must read the actual aspect declaration" (contains (Pattern "state Unranked") localAspect)
    compileModel
      ( "  use util for model://perspectives.domains#Utilities\n"
          <> localAspect
          <> "\n  case List\n"
          <> "    aspect user "
          <> modelUri
          <> "$SortedRoleInitializer\n"
          <> "    user Editor\n"
          <> "      perspective on Items\n"
          <> "        props (Label, Index) verbs (Consult, SetPropertyValue)\n"
          <> "    thing Items (relational)\n"
          <> "      aspect "
          <> modelUri
          <> "$SortedRole\n"
          <> "      property Label (String)\n"
          <> "        readableName\n"
      )
      (\errors -> assert (show errors) false)
      ( \df _ -> case lookup (modelUri <> "$SortedRoleInitializer") df.calculatedRoles of
          Just (CalculatedRole { perspectives: [ Perspective { propertyVerbs } ] }) -> do
            let
              canSet = any \(PropertyVerbs _ verbs) -> isElementOf Verbs.SetPropertyValue verbs
              writeStates = Map.keys $ Map.filter canSet (unwrap propertyVerbs)
            assert "Initialization must grant assignment only in the Unranked object state" $
              writeStates == Set.singleton (ObjectState (StateIdentifier (modelUri <> "$SortedRole$Unranked")))
          _ -> assert "Expected the reusable initializer perspective" false
      )

  compiles "Compile role sorting by a functional property"
    "  thing Participant (relational)\n    property Name (String)\n  thing Ordered = Participant sorted descending by Name"
    (roleQuery "Ordered")
    case _ of
      BQD _ (SortF true) _ _ _ _ _ -> true
      _ -> false

  compiles "Compile property sorting in ascending order"
    "  thing Participant (relational)\n    property Name (String)\n  thing Holder\n    property Names = (context >> Participant >> Name) sorted"
    (propertyQuery "Holder$Names")
    case _ of
      UQD _ (SortF false) _ _ _ _ -> true
      _ -> false

  rejects "Reject a relational sort key"
    "  thing Participant (relational)\n    property Name (relational, String)\n  thing Ordered = Participant sorted by Name"
    case _ of
      NotFunctional _ _ _ -> true
      _ -> false

  for_ [ { attributes: "(mandatory)", functional: THREE.True }, { attributes: "(relational, mandatory)", functional: THREE.False } ] \input ->
    compiles ("Difference retains the left range and functionality for " <> input.attributes)
      ("  thing Left " <> input.attributes <> "\n    property Name (String)\n  thing Right (relational)\n  thing Remaining = Left difference Right")
      (roleQuery "Remaining")
      case _ of
        BQD _ (BinaryCombinator DifferenceF) left _ result functional mandatory ->
          result == range left && functional == input.functional && mandatory == THREE.False
        _ -> false

  compiles "Difference preserves left-side property navigation"
    "  thing Left (relational)\n    property Name (String)\n  thing Right (relational)\n  thing Holder\n    property Names = context >> (Left difference Right) >> Name"
    (propertyQuery "Holder$Names")
    \query -> case range query of
      VDOM PString _ -> true
      _ -> false

  rejects "Difference rejects incompatible value ranges"
    "  thing Holder\n    property Invalid = 1 difference \"one\""
    case _ of
      IncompatibleDomains _ _ -> true
      _ -> false

  rejects "Difference rejects mixing roles and contexts"
    "  thing Left\n  thing Invalid = Left difference this"
    case _ of
      IncompatibleDomains _ _ -> true
      _ -> false

  compiles "PublicRole retains its asserted role range"
    ("  case Box\n    thing Repository (mandatory)\n    thing ClaimedRepository = publicrole pub:cw_test#repository (" <> modelUri <> "$Box$Repository)")
    (roleQuery "Box$ClaimedRepository")
    case _ of
      SQD _ (PublicRole _ (Just _)) (RDOM (UET (RoleInContext { context: ContextType context, role: EnumeratedRoleType role }))) _ _ ->
        context == modelUri <> "$Box" && role == modelUri <> "$Box$Repository"
      _ -> false

  compilesWarning "PublicRole with a context type for an External role identifier does not warn"
    ("  case Box\n    thing ClaimedBox = publicrole pub:https://perspectives.domains/cw_test/#box$External (" <> modelUri <> "$Box)")
    (roleQuery "Box$ClaimedBox")
    (isPublicRoleWithRange (modelUri <> "$Box") (modelUri <> "$Box$External"))
    "(PublicRoleWithContextType)"
    false

  compilesWarning "PublicRole with a context type for a context identifier warns"
    ("  case Box\n    thing ClaimedBox = publicrole pub:https://perspectives.domains/cw_test/#box (" <> modelUri <> "$Box)")
    (roleQuery "Box$ClaimedBox")
    (isPublicRoleWithRange (modelUri <> "$Box") (modelUri <> "$Box$External"))
    "(PublicRoleWithContextType)"
    true

  compilesWarning "PublicContext retains its asserted context range without a warning"
    ("  case Box\n    thing Repository (mandatory)\n      property Claimed = exists publiccontext pub:cw_test#box (" <> modelUri <> "$Box)")
    (propertyQuery "Box$Repository$Claimed")
    (isExistsPublicContextWithRange (modelUri <> "$Box"))
    "(PublicContextWithRoleType)"
    false

  compilesWarning "PublicContext with a role type warns and uses the role's context type"
    ("  case Box\n    thing Repository (mandatory)\n      property Claimed = exists publiccontext pub:cw_test#box (" <> modelUri <> "$Box$External)")
    (propertyQuery "Box$Repository$Claimed")
    (isExistsPublicContextWithRange (modelUri <> "$Box"))
    "(PublicContextWithRoleType)"
    true

  compiles "Role identifier resolves getter and range"
    "  thing Role = AnotherRole\n  thing AnotherRole (mandatory)"
    (roleQuery "Role")
    case _ of
      SQD _ (RolGetter (ENR (EnumeratedRoleType getter))) (RDOM (UET (RoleInContext { context: ContextType context, role: EnumeratedRoleType role }))) _ _ ->
        getter == modelUri <> "$AnotherRole" && context == modelUri && role == getter
      _ -> false

  rejects "Missing role is rejected"
    "  thing Role = AnotherRole"
    case _ of
      ContextHasNoRole _ _ _ _ -> true
      _ -> false

  compiles "Property identifier resolves getter and Boolean range"
    "  thing Role (mandatory)\n    property Prop1 = Prop2\n    property Prop2 (mandatory, Boolean)"
    (propertyQuery "Role$Prop1")
    case _ of
      SQD _ (PropertyGetter (ENP (EnumeratedPropertyType property))) (VDOM PBool _) _ _ ->
        property == modelUri <> "$Role$Prop2"
      _ -> false

  rejects "Missing property is rejected"
    "  thing Role (mandatory)\n    property Prop1 = Prop2"
    case _ of
      RoleHasNoProperty _ _ _ _ -> true
      _ -> false

  compiles "Numeric literal retains value and range"
    "  thing Role (mandatory)\n    property Prop1 = 1"
    (propertyQuery "Role$Prop1")
    case _ of
      SQD _ (Constant PNumber "1") (VDOM PNumber _) _ _ -> true
      _ -> false

  compiles "Binding compiles to a filler getter followed by property access"
    "  thing Role1 (mandatory) filledBy Role2\n    property Prop1 = binding >> Prop2\n  thing Role2 (mandatory)\n    property Prop2 (mandatory, Boolean)"
    (propertyQuery "Role1$Prop1")
    case _ of
      BQD _ (BinaryCombinator ComposeF) (SQD _ (DataTypeGetter FillerF) _ _ _) (SQD _ (PropertyGetter _) _ _ _) (VDOM PBool _) _ _ -> true
      _ -> false

  compiles "Binding without a filler restriction has an unrestricted role range"
    "  thing Role1 (mandatory)\n  thing Role2 = Role1 >> binding"
    (roleQuery "Role2")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ (SQD _ (DataTypeGetterWithParameter FillerF "direct") AnyRoleType _ _) AnyRoleType _ _ -> true
      _ -> false

  compiles "Binder resolves both the filled role and its context"
    "  thing Role1 (mandatory) filledBy Role2\n  thing Role2 (mandatory)\n  thing Role3 = Role2 >> binder Role1"
    (roleQuery "Role3")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ (SQD _ (FilledF (EnumeratedRoleType role) (ContextType context)) _ _ _) _ _ _ ->
        role == modelUri <> "$Role1" && context == modelUri
      _ -> false

  compiles "Context navigation preserves right-associated composition"
    "  thing Role1 (mandatory)\n  thing Role2 = Role1 >> context >> Role1"
    (roleQuery "Role2")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ (BQD _ (BinaryCombinator ComposeF) (SQD _ (DataTypeGetter ContextF) _ _ _) _ _ _ _) _ _ _ -> true
      _ -> false

  rejects "Context getter cannot be applied to a context"
    "  thing Role1 = context"
    (requiresDomain "role")

  rejects "Binder cannot be applied to a context"
    "  thing Role1 (mandatory)\n  thing Role2 = binder Role1"
    (requiresDomain "role")

  compiles "Extern compiles to the external-role getter"
    "  thing Role1 = extern"
    (roleQuery "Role1")
    case _ of
      SQD _ (DataTypeGetter ExternalRoleF) _ _ _ -> true
      _ -> false

  rejects "Extern cannot be applied to a role"
    "  thing Role1 = Role2 >> extern\n  thing Role2 (mandatory)"
    (requiresDomain "context")

  compiles "Identity is retained as the second composition operand"
    "  thing Guest (mandatory)\n  thing GuestToo = Guest >> this"
    (roleQuery "GuestToo")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ (SQD _ (DataTypeGetter IdentityF) _ _ _) _ _ _ -> true
      _ -> false

  for_
    [ { title: "Logical not", expression: "not Prop1", function: NotF }
    , { title: "Exists", expression: "exists Prop1", function: ExistsF }
    ]
    \{ title, expression, function } ->
      compiles (title <> " compiles to a Boolean unary query")
        ("  thing Role1 (mandatory)\n    property Prop1 (mandatory, Boolean)\n    property Prop2 = " <> expression)
        (propertyQuery "Role1$Prop2")
        case _ of
          UQD _ (UnaryCombinator actual) _ (VDOM PBool _) _ _ -> actual == function
          _ -> false

  rejects "Logical not rejects a String"
    "  thing Role1 (mandatory)\n    property Prop1 (String)\n    property Prop2 = not Prop1"
    case _ of
      NotABoolean _ _ -> true
      _ -> false

  compiles "Exists accepts a context and returns Boolean"
    "  thing Role1 (mandatory)\n    property Prop2 = exists context"
    (propertyQuery "Role1$Prop2")
    case _ of
      UQD _ (UnaryCombinator ExistsF) (SQD _ (DataTypeGetter ContextF) (CDOM _) _ _) (VDOM PBool _) _ _ -> true
      _ -> false

  compiles "Available compiles to a Boolean unary query"
    "  thing SomeOtherRole\n  thing Role1 (mandatory) filledBy SomeOtherRole\n    property HasBinding = available binding"
    (propertyQuery "Role1$HasBinding")
    case _ of
      UQD _ (UnaryCombinator AvailableF) _ (VDOM PBool _) _ _ -> true
      _ -> false

  rejects "Available rejects property values"
    "  thing Role1 (mandatory)\n    property Prop1 (String)\n    property Prop2 = available Prop1"
    case _ of
      ValueExpressionNotAllowed _ _ _ -> true
      _ -> false

  compiles "Composition retains the final Boolean range"
    "  thing Role1 (mandatory)\n    property Prop1 (Boolean)\n  thing Role3 (mandatory)\n    property Prop2 = context >> Role1 >> Prop1"
    (propertyQuery "Role3$Prop2")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ _ (VDOM PBool _) _ _ -> true
      _ -> false

  rejects "Composition rejects a context as binding's argument"
    "  thing Role1 (mandatory)\n    property Prop1 = context >> binding"
    (requiresDomain "role")

  for_ [ { expression: "Prop1 == Prop2", function: EqualsF }, { expression: "Prop1 and Prop2", function: AndF } ]
    \{ expression, function } ->
      compiles (expression <> " compiles to the typed binary operator")
        ("  thing Role1 (mandatory)\n    property Prop1 (mandatory, Boolean)\n    property Prop2 (mandatory, Boolean)\n    property Prop3 = " <> expression)
        (propertyQuery "Role1$Prop3")
        case _ of
          BQD _ (BinaryCombinator actual) _ _ (VDOM PBool _) _ _ -> actual == function
          _ -> false

  rejects "Comparison rejects incompatible value ranges"
    "  thing Role1 (mandatory)\n    property Prop1 (Boolean)\n    property Prop2 (String)\n    property Prop3 = Prop1 == Prop2"
    case _ of
      TypesCannotBeCompared _ _ _ _ -> true
      _ -> false

  rejects "Logical and rejects Number operands"
    "  thing Role1 (mandatory)\n    property Prop1 (Number)\n    property Prop2 (Number)\n    property Prop3 = Prop1 and Prop2"
    case _ of
      WrongTypeForOperator _ _ _ _ -> true
      _ -> false

  compiles "Filter composes the source with its compiled predicate"
    "  thing Role1 (mandatory)\n    property Prop1 (Boolean)\n  thing Role2 = filter Role1 with Prop1"
    (roleQuery "Role2")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ (UQD _ FilterF (SQD _ (PropertyGetter _) (VDOM PBool _) _ _) _ _ _) _ _ _ -> true
      _ -> false

  compiles "SelectFrom composes the source with a narrowed role-type filter"
    ("  thing Role1 (mandatory)\n  thing Role2 = selectFrom Role1 just Role1 in " <> modelUri)
    (roleQuery "Role2")
    case _ of
      BQD _ (BinaryCombinator ComposeF) _ (SQD _ (RoleTypeFilter _) (RDOM narrowed) _ _) (RDOM result) _ _ -> narrowed == result
      _ -> false

  compiles "Count aggregation has a numeric range"
    "  thing Guest (mandatory)\n    property NumberOfGuests = this >>= count"
    (propertyQuery "Guest$NumberOfGuests")
    case _ of
      BQD _ (BinaryCombinator ComposeSequenceF) (SQD _ (DataTypeGetter IdentityF) _ _ _) (SQD _ (UnaryCombinator CountF) (VDOM PNumber _) _ _) (VDOM PNumber _) _ _ -> true
      _ -> false

requiresDomain :: String -> PerspectivesError -> Boolean
requiresDomain expected = case _ of
  DomainTypeRequired actual _ _ _ -> actual == expected
  _ -> false

isPublicRoleWithRange :: String -> String -> QueryFunctionDescription -> Boolean
isPublicRoleWithRange expectedContext expectedRole = case _ of
  SQD _ (PublicRole _ (Just _)) (RDOM (UET (RoleInContext { context: ContextType context, role: EnumeratedRoleType role }))) _ _ ->
    context == expectedContext && role == expectedRole
  _ -> false

isExistsPublicContextWithRange :: String -> QueryFunctionDescription -> Boolean
isExistsPublicContextWithRange expectedContext = case _ of
  UQD _ _ (SQD _ (PublicContext _ (Just _)) (CDOM (UET (ContextType context))) _ _) _ _ _ -> context == expectedContext
  _ -> false
