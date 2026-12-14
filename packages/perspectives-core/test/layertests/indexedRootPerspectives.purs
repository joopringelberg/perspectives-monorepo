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

module Test.Parsing.Arc.IndexedRootPerspectives where

import Prelude

import Data.Array (filter, head, length)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, joinWith)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object (fromFoldable)
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.Lsp.Server (handleLspMessage)
import Perspectives.ModelDependencies.Readable (perspectivesUsers, socialEnvironment, socialEnvironmentPersons, theWorld)
import Perspectives.Parsing.Arc (domain)
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseThree.CheckPerspectivesModifiers (calculatesMe)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo')
import Perspectives.Parsing.Arc.Position (arcParserStartPosition)
import Perspectives.PerspectivesState (getWarnings)
import Perspectives.Query.QueryTypes (Domain(..), QueryFunctionDescription(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Context (ContextKind(..), defaultContext)
import Perspectives.Representation.EnumeratedRole (defaultEnumeratedRole)
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (RoleKind(UserRole))
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Simple.JSON (readJSON, writeJSON)
import Test.Perspectives.Utils (runP)
import Test.Unit (Test, TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Indexed root context perspective warnings" do
  for_
    [ { name: "calculated perspective object", selection: "filter Items with Name == origin >> extern >> Name", subject: "Peer", object: "Selection", expected: 1 }
    , { name: "origin-independent filter", selection: "filter Items with Name == \"yes\"", subject: "Peer", object: "Selection", expected: 0 }
    , { name: "origin in filter source only", selection: "filter (origin >> Items) with Name == \"yes\"", subject: "Peer", object: "Selection", expected: 0 }
    , { name: "origin outside a filter", selection: "origin >> Items", subject: "Peer", object: "Selection", expected: 0 }
    , { name: "local-only subject", selection: "filter Items with Name == origin >> extern >> Name", subject: "Peer = me", object: "Selection", expected: 0 }
    , { name: "calculated subject", selection: "Items", subject: "Peer = filter Participants with Name == origin >> extern >> Name", object: "Selection", expected: 1 }
    , { name: "used let binding", selection: "letE\n      value <- origin >> extern >> Name\n    in\n      filter Items with Name == value", subject: "Peer", object: "Selection", expected: 1 }
    , { name: "unused let binding", selection: "letE\n      value <- origin >> extern >> Name\n    in\n      filter Items with Name == \"yes\"", subject: "Peer", object: "Selection", expected: 0 }
    , { name: "chained let bindings", selection: "letE\n      initial <- origin >> extern >> Name\n      value <- initial\n    in\n      filter Items with Name == value", subject: "Peer", object: "Selection", expected: 1 }
    , { name: "shadowed let binding", selection: "letE\n      value <- origin >> extern >> Name\n    in\n      letE\n        value <- \"yes\"\n      in\n        filter Items with Name == value", subject: "Peer", object: "Selection", expected: 0 }
    , { name: "binding retains its lexical scope", selection: "letE\n      initial <- origin >> extern >> Name\n      saved <- initial\n    in\n      letE\n        initial <- \"yes\"\n      in\n        filter Items with Name == saved", subject: "Peer", object: "Selection", expected: 1 }
    , { name: "returned filtered binding", selection: "letE\n      selected <- filter Items with Name == origin >> extern >> Name\n    in\n      selected", subject: "Peer", object: "Selection", expected: 1 }
    , { name: "calculated predicate property", selection: "filter Items with Matches", subject: "Peer", object: "Selection", expected: 1 }
    ]
    \{ name, selection, subject, object, expected } -> test ("origin filter: " <> name) $
      compileAndCheckWarnings
        ( joinWith "\n"
            [ "domain model://example.org#OriginWarning"
            , "  external"
            , "    property Name (String)"
            , "  thing Items (relational)"
            , "    property Name (String)"
            , "    property Matches = Name == origin >> context >> extern >> Name"
            , "  user Participants (relational)"
            , "    property Name (String)"
            , "  thing Selection = " <> selection
            , "  user " <> subject
            , "    perspective on " <> object
            , "      props (Name) verbs (Consult)"
            ]
        )
        \warnings -> do
          let relevant = filter (contains (Pattern "OriginFilterSynchronizationIncomplete") <<< _.message) warnings
          equal expected (length relevant)
          for_ relevant \warning -> do
            assert "Warning identifies the subject" (contains (Pattern "$Peer") warning.message)
            assert "Warning identifies the perspective" (contains (Pattern "perspective on") warning.message)
            assert "Warning includes the source location" (contains (Pattern " at line ") warning.message)
            assert "Warning describes incomplete synchronization" (contains (Pattern "may not synchronize") warning.message)

  test "state conditions alone do not produce an origin filter warning" $
    compileAndCheckWarnings
      ( joinWith "\n"
          [ "domain model://example.org#OriginWarning"
          , "  external"
          , "    property Name (String)"
          , "  thing Items (relational)"
          , "    property Name (String)"
          , "  state Matches = exists filter Items with Name == origin >> extern >> Name"
          , "  user Peer"
          , "    perspective on Items"
          , "      props (Name) verbs (Consult)"
          ]
      )
      \warnings -> equal 0 (length $ filter (contains (Pattern "OriginFilterSynchronizationIncomplete") <<< _.message) warnings)

  test "an authoronly perspective object is not synchronized" $
    compileAndCheckWarnings
      ( joinWith "\n"
          [ "domain model://example.org#OriginWarning"
          , "  external"
          , "    property Name (String)"
          , "  user Items (relational)"
          , "    property Name (String)"
          , "  user Selection = filter Items with Name == origin >> extern >> Name"
          , "  user Peer"
          , "    perspective on Selection"
          , "      authoronly"
          , "      props (Name) verbs (Consult)"
          ]
      )
      \warnings -> equal 0 (length $ filter (contains (Pattern "OriginFilterSynchronizationIncomplete") <<< _.message) warnings)

  test "an authoronly perspective still warns for an affected calculated subject" $
    compileAndCheckWarnings
      ( joinWith "\n"
          [ "domain model://example.org#OriginWarning"
          , "  external"
          , "    property Name (String)"
          , "  user Items (relational)"
          , "    property Name (String)"
          , "  user Peer = filter Items with Name == origin >> extern >> Name"
          , "    perspective on Items"
          , "      authoronly"
          , "      props (Name) verbs (Consult)"
          ]
      )
      \warnings -> equal 1 (length $ filter (contains (Pattern "OriginFilterSynchronizationIncomplete") <<< _.message) warnings)

  test "language server publishes the warning at the perspective" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#OriginWarning@1.0"
        , "  external"
        , "    property Name (String)"
        , "  thing Items (relational)"
        , "    property Name (String)"
        , "  thing Selection = filter Items with Name == origin >> extern >> Name"
        , "  user Peer"
        , "    perspective on Selection"
        , "      props (Name) verbs (Consult)"
        ]
      request = writeJSON
        { jsonrpc: "2.0"
        , method: "textDocument/didOpen"
        , params: { textDocument: { uri: "file:///origin-warning.arc", version: 1, text: source } }
        }
    messages <- runP $ handleLspMessage request
    case head messages of
      Nothing -> assert "Expected a diagnostics notification" false
      Just message -> case readJSON message of
        Left err -> assert (show err) false
        Right ({ params: { diagnostics } } :: { params :: { diagnostics :: Array { code :: String, range :: { start :: { line :: Int } } } } }) -> do
          let relevant = filter (\diagnostic -> diagnostic.code == "OriginFilterSynchronizationIncomplete") diagnostics
          equal 1 (length relevant)
          equal (Just 7) (_.range.start.line <$> head relevant)

  for_ [ "Items", "External", "Selection" ] \object ->
    test ("warns without rejecting compilation for peer properties on " <> object) $
      compileWithWarnings
        ( model true
            [ "  user Peer"
            , "    perspective on " <> object
            , "      props (Name) verbs (Consult)"
            ]
        )
        1

  test "warns for a calculated user that is not provably me" $
    compileWithWarnings
      ( model true
          [ "  user Participants (relational)"
          , "  user Peer = Participants"
          , "    perspective on Items"
          , "      props (Name) verbs (Consult)"
          ]
      )
      1

  test "warns for all properties" $
    compileWithWarnings
      (model true [ "  user Peer", "    perspective on Items", "      all props" ])
      1

  test "does not warn for role verbs alone" $
    compileWithWarnings
      (model true [ "  user Peer", "    perspective on Items", "      all roleverbs" ])
      0

  for_ [ "me", "Self", "filter me with true" ] \calculation ->
    test ("does not warn for a calculated local user: " <> calculation) $
      compileWithWarnings
        ( model true
            [ "  user Self = me"
            , "  user Peer = " <> calculation
            , "    perspective on Items"
            , "      props (Name) verbs (Consult)"
            ]
        )
        0

  test "does not warn for a non-indexed root context" $
    compileWithWarnings
      (model false [ "  user Peer", "    perspective on Items", "      all props" ])
      0

  test "does not warn for an indexed nested context" $
    compileWithWarnings
      ( joinWith "\n"
          [ "domain model://example.org#IndexedRoot"
          , "  case Nested"
          , "    indexed NestedInstance"
          , "    thing Items"
          , "      property Name (String)"
          , "    user Peer"
          , "      perspective on Items"
          , "        props (Name) verbs (Consult)"
          ]
      )
      0

  for_
    [ { name: "me", query: me, local: true }
    , { name: "filter me", query: binary (BinaryCombinator ComposeF) me (UQD dom FilterF other dom True True), local: true }
    , { name: "composition ending in me", query: binary (BinaryCombinator ComposeF) other me, local: true }
    , { name: "union of me", query: binary (BinaryCombinator UnionF) me me, local: true }
    , { name: "navigation away from me", query: binary (BinaryCombinator ComposeF) me other, local: false }
    , { name: "me only in a predicate", query: binary (BinaryCombinator ComposeF) other (UQD dom FilterF me dom True True), local: false }
    , { name: "union including a peer", query: binary (BinaryCombinator UnionF) me other, local: false }
    , { name: "framed me", query: UQD dom WithFrame me dom True True, local: true }
    , { name: "sequence ending in me", query: binary (BinaryCombinator SequenceF) other me, local: true }
    ]
    \{ name, query, local } -> test ("local-user proof: " <> name) do
      actual <- runP $ calculatesMe query
      equal local actual

model :: Boolean -> Array String -> String
model indexed users = joinWith "\n" $
  [ "domain model://example.org#IndexedRoot" ]
    <> (if indexed then [ "  indexed RootInstance" ] else [])
    <>
      [ "  external"
      , "    property Name (String)"
      , "  thing Items"
      , "    property Name (String)"
      , "  thing Selection = Items"
      ]
    <> users

compileWithWarnings :: String -> Int -> Test
compileWithWarnings source expected = compileAndCheckWarnings source \warnings -> do
  let relevant = filter (contains (Pattern "PeerPerspectiveOnIndexedRootContext") <<< _.message) warnings
  equal expected (length relevant)
  for_ relevant \warning -> do
    assert "Warning identifies the user role" (contains (Pattern "$Peer") warning.message)
    assert "Warning identifies the indexed root context" (contains (Pattern "model://example.org#IndexedRoot") warning.message)
    assert "Warning explains that synchronization is not recommended" (contains (Pattern "not recommended") warning.message)

compileAndCheckWarnings source check = do
  parsed <- runIndentParser source domain
  case parsed of
    Left err -> assert (show err) false
    Right root -> do
      Tuple result state <- runPhaseTwo' (traverseDomain root)
      case result of
        Left err -> assert (show err) false
        Right (DomeinFile dfr) -> do
          Tuple compiled warnings <- runP do
            -- `me` has System role types as its range; cache just those types for offline compilation.
            let systemModelName = "model://perspectives.domains#System"
            void $ storeDomeinFileInCache (ModelUri systemModelName) $ DomeinFile
              ( defaultDomeinFileRecord
                  { id = ModelUri systemModelName
                  , namespace = ModelUri systemModelName
                  , contexts = fromFoldable $
                      (\name -> Tuple name (defaultContext name name Case Nothing arcParserStartPosition Nothing))
                        <$> [ socialEnvironment, theWorld ]
                  , enumeratedRoles = fromFoldable
                      [ Tuple socialEnvironmentPersons (defaultEnumeratedRole socialEnvironmentPersons "Persons" UserRole socialEnvironment arcParserStartPosition)
                      , Tuple perspectivesUsers (defaultEnumeratedRole perspectivesUsers "PerspectivesUsers" UserRole theWorld arcParserStartPosition)
                      ]
                  }
              )
            compiled <- phaseThree dfr state.postponedStateQualifiedParts state.screens
            warnings <- getWarnings
            pure $ Tuple compiled warnings
          case compiled of
            Left err -> assert (show err) false
            Right _ -> check warnings

dom :: Domain
dom = CDOM $ SUM []

me :: QueryFunctionDescription
me = SQD dom (DataTypeGetter MeF) dom True True

other :: QueryFunctionDescription
other = SQD dom (DataTypeGetter ContextF) dom True True

binary :: QueryFunction -> QueryFunctionDescription -> QueryFunctionDescription -> QueryFunctionDescription
binary function left right = BQD dom function left right dom True True
