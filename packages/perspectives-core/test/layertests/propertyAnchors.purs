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

module Test.Query.PropertyAnchors where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array (any, concat, drop, filter, head, length, mapMaybe, nub, nubEq, null)
import Data.Either (Either(..))
import Data.Foldable (all, for_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Newtype (unwrap)
import Data.String (joinWith)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Foreign.Object as Object
import Perspective.InvertedQuery.Indices (runtimeIndexForFilledQueries', runtimeIndexForFillerQueries')
import Perspectives.ArrayUnions (ArrayUnions(..))
import Perspectives.ContextAndRole (addRol_gevuldeRollen, defaultContextRecord, defaultRolRecord, removeRol_gevuldeRollen)
import Perspectives.CoreTypes (MonadPerspectives, runMonadPerspectivesQuery, (##=))
import Perspectives.CoreTypes as CoreTypes
import Perspectives.Cuid2 (cuid2)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DependencyTracking.Dependency (findFilledRoleRequests, registerDependency, toAssumption)
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.ObjectGetters (getAllFilledRoles, getFilledRoles)
import Perspectives.InvertedQuery (InvertedQuery(..), QueryWithAKink(..), startsWithFilter)
import Perspectives.InvertedQuery.Storable (StoredQueries, getFillerQueries, saveInvertedQueries)
import Perspectives.InvertedQueryKey (RunTimeInvertedQueryKey(..), deserializeInvertedQueryKey)
import Perspectives.Parsing.Arc (domain) as ARC
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.Expression.AST (SimpleStep(..), Step(..)) as EXPR
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo', toStableDomeinFile)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (createDatabase)
import Perspectives.Persistent (invertedQueryDatabaseName)
import Perspectives.Query.Kinked (AnchoredQueryWithAKink, PropertyAnchor(..), invert, invertWithAnchors)
import Perspectives.Query.ExpressionCompiler (compileExpression)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), RoleInContext(..), domain, makeComposition, range)
import Perspectives.Query.Interpreter (interpret)
import Perspectives.Query.Interpreter.Dependencies (Dependency(..), singletonPath)
import Perspectives.Query.UnsafeCompiler (compileFunction)
import Perspectives.Representation.ADT (ADT(..), allLeavesInADT)
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.PersistentType (cacheInDomeinFile, getContext, getEnumeratedProperty, getEnumeratedRole)
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..))
import Perspectives.DomeinFile (DomeinFile(..), DomeinFileRecord)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable)
import Perspectives.RunPerspectives (runPerspectivesWithoutCouchdb)
import Perspectives.SetupCouchdb (setRTFillerKeyView)
import Perspectives.TypePersistence.PerspectiveSerialisation (stripPerspectiveSort)
import Test.Perspectives.Utils (runP)
import Test.Unit (Test, TestSuite, suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Perspective property anchors" do
  test "Perspective context extraction ignores sorting around navigation" do
    let
      key = SQD itemDomain (PropertyGetter (ENP (property "Dossier$External$ParticipantName"))) (VDOM PString Nothing) True False
      sorted = BQD (domain source) (SortF false) source key (range source) False False
      navigation = SQD itemDomain (DataTypeGetter FillerF) itemDomain False False
    equal source (stripPerspectiveSort sorted)
    equal (makeComposition source navigation) (stripPerspectiveSort (makeComposition sorted navigation))

  test "Navigation after sorting retains sort-key dependencies" $
    withCompiledQueries "(Attendees sorted by (binding >> Eligible)) >> binding" \queries -> do
      assert "The sort key must be indexed" $ hasPropertyKey (property "Dossier$External$Eligible") queries

  test "Sorting indexes keys and records missing-key assumptions" $
    withCompiledModel "Attendees sorted by (binding >> Eligible)" \dfr queries -> do
      assert "The sort key must be indexed" $ hasPropertyKey (property "Dossier$External$Eligible") queries
      assert "Perspective properties remain indexed" $ hasPropertyKey (property "Dossier$External$ParticipantName") queries
      case Object.lookup (unwrap $ role "Meeting$OwnAttendees") dfr.calculatedRoles of
        Just (CalculatedRole { calculation: Q query }) -> do
          let
            second = RoleInstance "property-anchor-second-attendee"
            secondDossier = RoleInstance "property-anchor-second-dossier"
            flag = property "Dossier$External$Eligible"
          results <- runP do
            void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
            void $ cacheEntity meetingId $ PerspectContext defaultContextRecord
              { id = meetingId
              , pspType = ContextType (modelName <> "$Meeting")
              , rolInContext = Object.singleton (unwrap $ role "Meeting$Attendees") [ attendeeId, second ]
              }
            for_ [ { attendee: attendeeId, dossier: dossierId }, { attendee: second, dossier: secondDossier } ] \pair ->
              void $ cacheEntity pair.attendee $ PerspectRol defaultRolRecord
                { id = pair.attendee, context = meetingId, pspType = role "Meeting$Attendees", binding = Just pair.dossier }
            void $ cacheEntity dossierId $ PerspectRol defaultRolRecord
              { id = dossierId, pspType = role "Dossier$External", properties = Object.singleton (unwrap flag) [ Value "true" ] }
            void $ cacheEntity secondDossier $ PerspectRol defaultRolRecord
              { id = secondDossier, pspType = role "Dossier$External" }
            compiled <- compileFunction query
            Tuple initial assumptions <- runMonadPerspectivesQuery (unwrap meetingId) compiled
            void $ cacheEntity secondDossier $ PerspectRol defaultRolRecord
              { id = secondDossier, pspType = role "Dossier$External", properties = Object.singleton (unwrap flag) [ Value "false" ] }
            changed <- unwrap meetingId ##= compiled
            paths <- singletonPath (C meetingId) ##= interpret query
            pure { initial, changed, paths, assumptions: unwrap assumptions }
          equal [ unwrap attendeeId, unwrap second ] results.initial
          equal [ unwrap second, unwrap attendeeId ] results.changed
          equal [ R second, R attendeeId ] (map _.head results.paths)
          assert "A missing sort key must be tracked" $ any (_ == CoreTypes.Property secondDossier flag) results.assumptions
        _ -> assert "Expected the compiled sorted role" false

  test "Difference tracks both operands but only the left anchors result properties" do
    withInversions (BQD (domain source) (BinaryCombinator DifferenceF) source source itemDomain False False) \queries -> do
      equal 2 (length queries)
      equal [ [ PerspectiveResult ], [ Dependency ] ] (anchorMarkers <$> queries)

  test "Navigation after difference keeps the excluded operand as a dependency" do
    let
      excludedDomain = RDOM (UET (RoleInContext { context: ContextType modelName, role: role "Excluded" }))
      excluded = SQD (domain source) (RolGetter (ENR (role "Excluded"))) excludedDomain False False
      difference = BQD (domain source) (BinaryCombinator DifferenceF) source excluded itemDomain False False
      navigation = SQD itemDomain (DataTypeGetter FillerF) itemDomain True False
    withInversions (makeComposition difference navigation) \queries -> do
      assert "Excluded roles remain dependencies, not navigation sources" $
        any (\q -> anchorMarkers q == [ Dependency ]) queries
      assert "The left-side navigation still anchors result properties" $
        any (\q -> head (anchorMarkers q) == Just PerspectiveResult) queries

  test "Difference indexes exclusion conditions and left-side properties" $
    withCompiledQueries "Attendees difference (filter Attendees with binding >> Eligible)" \queries -> do
      assert "Changes in the excluded set remain indexed" $
        hasPropertyKey (property "Dossier$External$Eligible") queries
      assert "Left-side result properties remain indexed" $
        hasPropertyKey (property "Dossier$External$ParticipantName") queries

  test "Difference follows exclusion changes in compiled and interpreted role queries" $
    withCompiledModel "Attendees difference (filter Attendees with binding >> Eligible)" \dfr _ ->
      case Object.lookup (unwrap $ role "Meeting$OwnAttendees") dfr.calculatedRoles of
        Just (CalculatedRole { calculation: Q query }) -> do
          results <- runP do
            void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
            void $ cacheEntity meetingId $ PerspectContext defaultContextRecord
              { id = meetingId
              , pspType = ContextType (modelName <> "$Meeting")
              , rolInContext = Object.singleton (unwrap $ role "Meeting$Attendees") [ attendeeId ]
              }
            void $ cacheEntity attendeeId $ PerspectRol defaultRolRecord
              { id = attendeeId
              , context = meetingId
              , pspType = role "Meeting$Attendees"
              , binding = Just dossierId
              }
            compiled <- compileFunction query
            for [ false, true, false ] \eligible -> do
              void $ cacheEntity dossierId $ PerspectRol defaultRolRecord
                { id = dossierId
                , context = ContextInstance "property-anchor-dossier"
                , pspType = role "Dossier$External"
                , properties = Object.singleton (unwrap $ property "Dossier$External$Eligible") [ Value $ show eligible ]
                }
              actual <- unwrap meetingId ##= compiled
              paths <- singletonPath (C meetingId) ##= interpret query
              pure { actual, interpreted: map _.head paths }
          equal [ [ unwrap attendeeId ], [], [ unwrap attendeeId ] ] (map _.actual results)
          equal [ [ R attendeeId ], [], [ R attendeeId ] ] (map _.interpreted results)
        _ -> assert "Expected the compiled difference role" false

  test "allfilledroles does not invent a containing context from its inherited type" do
    Tuple result _ <- runP $ runPhaseTwo' $ compileExpression
      (FROLE (UET (RoleInContext { role: role "Person", context: ContextType modelName })))
      (EXPR.Simple (EXPR.Context (ArcPosition { line: 1, column: 1 })))
    case result of
      Left [ Custom _ ] -> pure unit
      _ -> assert ("Expected an explicit unknown-context diagnostic, got " <> show result) false

  test "allfilledroles tracks empty results and returns all direct buckets once" $
    withCompiledModel "Attendees >> binding" \dfr _ -> do
      result <- runP do
        void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
        let empty = PerspectRol defaultRolRecord { id = dossierId }
        void $ cacheEntity dossierId empty
        Tuple noRoles assumptions <- runMonadPerspectivesQuery dossierId getAllFilledRoles
        for_ (unwrap assumptions) \assumption -> registerDependency 84 (toAssumption assumption)
        first <- addRol_gevuldeRollen empty (ContextType (modelName <> "$Meeting")) (role "Meeting$Attendees") attendeeId
        second <- addRol_gevuldeRollen first (ContextType (modelName <> "$Dossier")) (role "Dossier$Ambassador") meetingRoleId
        duplicate <- addRol_gevuldeRollen second (ContextType (modelName <> "$Dossier")) (role "Dossier$Ambassador") attendeeId
        void $ cacheEntity dossierId duplicate
        direct <- dossierId ##= getAllFilledRoles
        compiled <- compileFunction $ SQD itemDomain (DataTypeGetter AllFilledRolesF) (FROLE (UET (RoleInContext { role: role "Items", context: ContextType modelName }))) False False
        actual <- unwrap dossierId ##= compiled
        paths <- singletonPath (R dossierId) ##= interpret (SQD itemDomain (DataTypeGetter AllFilledRolesF) (FROLE (UET (RoleInContext { role: role "Items", context: ContextType modelName }))) False False)
        requests <- findFilledRoleRequests dossierId (ContextType (modelName <> "$Meeting")) (role "Meeting$Attendees")
        pure { noRoles, direct, actual, paths, requests }
      equal [] result.noRoles
      equal [ 84 ] result.requests
      assert "All concrete buckets are returned without duplicates" $
        all (\id -> any (_ == id) result.direct) [ attendeeId, meetingRoleId ] && length result.direct == 2
      equal (nub (unwrap <$> result.direct)) (nub result.actual)
      equal 2 (length result.paths)

  test "allfilledroles compiles with a filler lower bound and an unrestricted binding key" $
    withCompiledSource allFilledModel \dfr queries -> do
      let originalRole = Object.lookup (unwrap $ role "Meeting$Selected") dfr.calculatedRoles
      case originalRole of
        Nothing -> assert "The calculated selector should compile" false
        Just (CalculatedRole { calculation: Q query }) ->
          case range query of
            FROLE adt ->
              equal [ RoleInContext { context: ContextType modelName, role: role "Person" } ] (allLeavesInADT adt)
            actual -> assert ("Expected an inherited filler domain, got " <> show actual) false
        _ -> assert "The selector must have a compiled query" false
      let
        hasAllFilledKey { queryType, keys } =
          any
            ( \key -> case deserializeInvertedQueryKey queryType key of
                Just (RTAllFilledKey _) -> true
                _ -> false
            )
            keys
      assert "State conditions are indexed by filler type, not unknown target types" $
        any hasAllFilledKey queries
      assert "The allfilledroles key survives serialization" $
        all (\{ queryType, keys } -> all (isJust <<< deserializeInvertedQueryKey queryType) keys) (filter hasAllFilledKey queries)

  test "allfilledroles uses the existing filler-query database view" $
    withCompiledSource allFilledModel \_ queries -> do
      let
        keys = nubEq $ concat $ map
          (\{ queryType, keys } -> mapMaybe (deserializeInvertedQueryKey queryType) keys)
          queries
        allFilledKeys = filter
          ( \key -> case key of
              RTAllFilledKey _ -> true
              _ -> false
          )
          keys
      name <- liftEffect $ cuid2 "allfilledroles-view"
      loaded <- runPerspectivesWithoutCouchdb name do
        db <- invertedQueryDatabaseName
        createDatabase db
        setRTFillerKeyView db
        saveInvertedQueries queries
        getFillerQueries pure allFilledKeys
      assert "Unrestricted queries must be retrieved without a new view or database upgrade" (not $ null loaded)

  test "Filter dependencies are not property anchors, even with the result's role type" do
    withInversions (makeComposition source filterStep) \queries -> do
      assert "The criterion path remains indexed" (not $ null queries)
      for_ queries \q@{ query: ZQ backward _ } -> do
        let propertyAnchors = anchorMarkers q
        assert "Criterion and result have the same role domain" (map domain backward == Just itemDomain)
        equal (Just Dependency) (head propertyAnchors)
        equal [ PerspectiveResult ] (drop 2 propertyAnchors)

  test "Nested filters retain the source property anchor" do
    withInversions (makeComposition source (makeComposition filterStep filterStep)) \queries -> do
      assert "There are nested filter dependencies" (not $ null queries)
      assert "Only the source, not either criterion, anchors properties" $
        any (\q -> anchorMarkers q == [ Dependency, ResultFilter, Dependency, ResultFilter, PerspectiveResult ]) queries

  test "Navigation after a filter moves the property anchor to the final result" do
    let binding = SQD itemDomain (DataTypeGetter FillerF) itemDomain True False
    withInversions (makeComposition source (makeComposition filterStep binding)) \queries -> do
      assert "The final binding result anchors properties" $
        any (\q -> head (anchorMarkers q) == Just PerspectiveResult) queries
      assert "The filtered intermediate role is not a property anchor"
        $ not
        $ any (\q -> head (drop 2 (anchorMarkers q)) == Just PerspectiveResult) queries

  for_
    [ { name: "direct dossier properties", selection: "filter Attendees >> binding with context >> Ambassador >> Approved" }
    , { name: "properties inherited through a filler", selection: "filter Attendees with binding >> context >> Ambassador >> Approved" }
    , { name: "navigation after a filter", selection: "(filter Attendees with binding >> context >> Ambassador >> Approved) >> binding" }
    ]
    \{ name, selection } -> test ("Compile and index " <> name) $
      withCompiledQueries selection \queries -> do
        assert "Ambassador role changes remain indexed" $
          hasContextKey (role "Dossier$Ambassador") queries
        assert "The criterion property remains indexed" $
          hasPropertyKey (property "Dossier$Ambassador$Approved") queries
        assert "The perspective's participant name is still available on dependency queries" $
          any
            ( \entry@{ query: InvertedQuery { statesPerProperty } } ->
                hasContextKey (role "Dossier$Ambassador") [ entry ]
                  && isJust (EM.lookup (ENP (property "Dossier$External$ParticipantName")) statesPerProperty)
            )
            queries

  test "An inherited property is indexed from the reconstructed filtered source" $
    withCompiledQueries "filter Attendees with binding >> Eligible" \queries -> do
      assert "Participant-name updates retain their property index" $
        hasPropertyKey (property "Dossier$External$ParticipantName") queries
      assert "Attendee binding changes retain their index" $
        hasBindingKey (role "Meeting$Attendees") queries
      assert "The source-side query still checks the filter when visibility is gained" $
        any (\{ query } -> startsWithFilter query) queries
      assert "There is also an unfiltered dependency query for visibility loss" $
        any (\{ query } -> not $ startsWithFilter query) queries

  test "Nested filters retain inherited property and source-binding indexes" $
    withCompiledQueries "filter (filter Attendees with binding >> Eligible) with binding >> Eligible" \queries -> do
      assert "The inherited result property is indexed" $
        hasPropertyKey (property "Dossier$External$ParticipantName") queries
      assert "The source binding is indexed" $
        hasBindingKey (role "Meeting$Attendees") queries

  test "A filledBy criterion does not look for participant names on a user" $
    withCompiledQueries "filter Attendees >> binding with context >> Ambassador filledBy this:CurrentPerson" \queries -> do
      assert "The ambassador dependency is still indexed" $
        hasContextKey (role "Dossier$Ambassador") queries

  test "Compiled property paths follow visibility changes while criterion dependencies remain reachable" $
    withCompiledModel "filter Attendees with binding >> Eligible" \dfr queries -> do
      results <- runP do
        void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
        void $ cacheEntity meetingId $ PerspectContext defaultContextRecord
          { id = meetingId
          , pspType = ContextType (modelName <> "$Meeting")
          , rolInContext = Object.singleton (unwrap $ role "Meeting$Attendees") [ attendeeId ]
          }
        void $ cacheEntity attendeeId $ PerspectRol defaultRolRecord
          { id = attendeeId
          , context = meetingId
          , pspType = role "Meeting$Attendees"
          , binding = Just dossierId
          }
        for [ false, true, false ] \eligible -> do
          dossier <- addRol_gevuldeRollen
            ( PerspectRol defaultRolRecord
                { id = dossierId
                , context = ContextInstance "property-anchor-dossier"
                , pspType = role "Dossier$External"
                , properties = Object.fromFoldable
                    [ Tuple (unwrap $ property "Dossier$External$Eligible") [ Value $ if eligible then "true" else "false" ]
                    , Tuple (unwrap $ property "Dossier$External$ParticipantName") [ Value "Participant" ]
                    ]
                }
            )
            (ContextType (modelName <> "$Meeting"))
            (role "Meeting$Attendees")
            attendeeId
          void $ cacheEntity dossierId dossier
          names <- evaluatePropertyQueries (property "Dossier$External$ParticipantName") queries
          dependencies <- evaluatePropertyQueries (property "Dossier$External$Eligible") queries
          pure { names, dependencies }
      equal [ [], [ unwrap meetingId ], [] ] (map _.names results)
      equal [ [ unwrap meetingId ], [ unwrap meetingId ], [ unwrap meetingId ] ] (map _.dependencies results)

  for_
    [ { name: "local criterion and property", flagLocal: true, valueLocal: true }
    , { name: "local criterion and inherited property", flagLocal: true, valueLocal: false }
    , { name: "inherited criterion and local property", flagLocal: false, valueLocal: true }
    , { name: "inherited criterion and property", flagLocal: false, valueLocal: false }
    ]
    \{ name, flagLocal, valueLocal } -> test ("State indexes filtered " <> name) $
      withCompiledSource (filteredStateModel flagLocal valueLocal) \_ queries -> do
        let
          flag = property $ if flagLocal then "Meeting$Attendees$Eligible" else "Dossier$External$Eligible"
          value = property $ if valueLocal then "Meeting$Attendees$ParticipantName" else "Dossier$External$ParticipantName"
        assert "Criterion changes are indexed" $ hasPropertyKey flag queries
        assert "Property changes after the filter are indexed" $ hasPropertyKey value queries

  test "A filtered calculated date aggregate indexes its date and criterion" $
    withCompiledSource filteredDateModel \_ queries -> do
      assert "The filtered date is indexed" $ hasPropertyKey (property "Dossier$External$EndDate") queries
      assert "The inherited criterion is indexed" $ hasPropertyKey (property "Dossier$External$Eligible") queries
      assert "The clock property remains indexed" $ hasPropertyKey (property "Meeting$External$Today") queries

  test "Navigation after an origin-dependent filter does not persist the filter" $
    withCompiledSource originFilteredStateModel \_ queries -> do
      let
        relevant = filter
          ( \entry -> any (\p -> matchesPropertyKey (property p) entry)
              [ "Meeting$Viewer$Enabled", "Dossier$External$Eligible", "Dossier$External$ParticipantName" ]
          )
          queries
      for_ [ "Meeting$Viewer$Enabled", "Dossier$External$Eligible", "Dossier$External$ParticipantName" ] \name ->
        assert ("Missing dependency for " <> name) $ hasPropertyKey (property name) relevant
      assert "Origin-dependent filters must not be evaluated in an ambient frame" $
        all (\{ query: InvertedQuery { description: ZQ backward _ } } -> not $ maybe false containsFilter backward) relevant

  test "Filtered state dependencies reach the owner after criterion and property changes" $
    withCompiledSource (filteredStateModel false false) \dfr queries -> do
      results <- runP do
        void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
        void $ cacheEntity meetingId $ PerspectContext defaultContextRecord
          { id = meetingId
          , pspType = ContextType (modelName <> "$Meeting")
          , rolInContext = Object.fromFoldable
              [ Tuple (unwrap $ role "Meeting$Attendees") [ attendeeId ]
              , Tuple (unwrap $ role "Meeting$Viewer") [ viewerId ]
              ]
          }
        void $ cacheEntity attendeeId $ PerspectRol defaultRolRecord
          { id = attendeeId
          , context = meetingId
          , pspType = role "Meeting$Attendees"
          , binding = Just dossierId
          }
        void $ cacheEntity viewerId $ PerspectRol defaultRolRecord
          { id = viewerId, context = meetingId, pspType = role "Meeting$Viewer" }
        for [ false, true, false ] \eligible -> do
          dossier <- addRol_gevuldeRollen
            ( PerspectRol defaultRolRecord
                { id = dossierId
                , context = ContextInstance "property-anchor-dossier"
                , pspType = role "Dossier$External"
                , properties = Object.fromFoldable
                    [ Tuple (unwrap $ property "Dossier$External$Eligible") [ Value $ show eligible ]
                    , Tuple (unwrap $ property "Dossier$External$ParticipantName") [ Value "Participant" ]
                    ]
                }
            )
            (ContextType (modelName <> "$Meeting"))
            (role "Meeting$Attendees")
            attendeeId
          void $ cacheEntity dossierId dossier
          flags <- evaluatePropertyQueries (property "Dossier$External$Eligible") queries
          values <- evaluatePropertyQueries (property "Dossier$External$ParticipantName") queries
          pure { flags, values }
      equal [ [ unwrap viewerId ], [ unwrap viewerId ], [ unwrap viewerId ] ] (map _.flags results)
      equal [ [], [ unwrap viewerId ], [] ] (map _.values results)

  test "Perspective criterion remains reachable after navigation beyond a filter" $
    withCompiledModel "(filter Attendees with binding >> Eligible) >> binding" \dfr queries -> do
      results <- runP do
        void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
        void $ cacheEntity meetingId $ PerspectContext defaultContextRecord
          { id = meetingId
          , pspType = ContextType (modelName <> "$Meeting")
          , rolInContext = Object.singleton (unwrap $ role "Meeting$Attendees") [ attendeeId ]
          }
        void $ cacheEntity attendeeId $ PerspectRol defaultRolRecord
          { id = attendeeId
          , context = meetingId
          , pspType = role "Meeting$Attendees"
          , binding = Just dossierId
          }
        for [ false, true, false ] \eligible -> do
          dossier <- addRol_gevuldeRollen
            ( PerspectRol defaultRolRecord
                { id = dossierId
                , context = ContextInstance "property-anchor-dossier"
                , pspType = role "Dossier$External"
                , properties = Object.singleton (unwrap $ property "Dossier$External$Eligible") [ Value $ show eligible ]
                }
            )
            (ContextType (modelName <> "$Meeting"))
            (role "Meeting$Attendees")
            attendeeId
          void $ cacheEntity dossierId dossier
          evaluatePropertyQueries (property "Dossier$External$Eligible") queries
      equal [ [ unwrap meetingId ], [ unwrap meetingId ], [ unwrap meetingId ] ] results

  test "Binder lookup includes every role and context specialising the requested aspects" $
    withCompiledModel "Attendees >> binding" \dfr _ -> do
      result <- runP do
        void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
        let
          baseContext = ContextType (modelName <> "$Meeting")
          childContext = ContextType (modelName <> "$ChildMeeting")
          baseRole = role "Meeting$Attendees"
          firstRole = role "First"
          secondRole = role "Second"
          firstId = RoleInstance "binder-first"
          secondId = RoleInstance "binder-second"
          thirdId = RoleInstance "binder-third"
          aspect = RoleInContext { context: baseContext, role: baseRole }
        Context context <- getContext baseContext
        EnumeratedRole prototype <- getEnumeratedRole baseRole
        cacheInDomeinFile childContext (Context context { id = childContext, contextAspects = [ baseContext ] })
        cacheInDomeinFile firstRole (EnumeratedRole prototype { id = firstRole, roleAspects = [ aspect ] })
        cacheInDomeinFile secondRole (EnumeratedRole prototype { id = secondRole, roleAspects = [ aspect ] })
        let emptyFiller = PerspectRol defaultRolRecord { id = dossierId }
        void $ cacheEntity dossierId emptyFiller
        Tuple empty assumptions <- runMonadPerspectivesQuery dossierId (getFilledRoles baseContext baseRole)
        for_ (unwrap assumptions) \assumption -> registerDependency 42 (toAssumption assumption)
        first <- addRol_gevuldeRollen emptyFiller baseContext firstRole firstId
        second <- addRol_gevuldeRollen first baseContext secondRole secondId
        third <- addRol_gevuldeRollen second childContext secondRole thirdId
        let PerspectRol saved = third
        let
          stale = Object.insert (modelName <> "$MissingContext")
            (Object.singleton (modelName <> "$MissingRole") [ RoleInstance "stale" ])
            saved.filledRoles
        void $ cacheEntity dossierId (PerspectRol saved { filledRoles = stale, roleAliases = Object.empty, contextAliases = Object.empty })
        Tuple both _ <- runMonadPerspectivesQuery dossierId (getFilledRoles baseContext baseRole)
        binder <- compileFunction (SQD itemDomain (FilledF baseRole baseContext) itemDomain False False)
        compiled <- unwrap dossierId ##= binder
        firstRequests <- findFilledRoleRequests dossierId baseContext firstRole
        secondRequests <- findFilledRoleRequests dossierId childContext secondRole
        ArrayUnions filledKeys <- runtimeIndexForFilledQueries' secondRole childContext
        ArrayUnions fillerKeys <- runtimeIndexForFillerQueries' secondRole childContext
        let missingContext = ContextType (modelName <> "$MissingContext")
        cacheInDomeinFile childContext (Context context { id = childContext, contextAspects = [ baseContext, missingContext ] })
        ArrayUnions missingContextKeys <- runtimeIndexForFilledQueries' secondRole childContext
        cacheInDomeinFile secondRole
          (EnumeratedRole prototype { id = secondRole, roleAspects = [ aspect, RoleInContext { context: missingContext, role: role "MissingRole" } ] })
        requestsWithMissingAspect <- findFilledRoleRequests dossierId childContext secondRole
        Tuple withMissingAspect _ <- runMonadPerspectivesQuery dossierId (getFilledRoles baseContext baseRole)
        cacheInDomeinFile childContext (Context context { id = childContext, contextAspects = [ baseContext ] })
        cacheInDomeinFile secondRole (EnumeratedRole prototype { id = secondRole, roleAspects = [ aspect ] })
        void $ cacheEntity dossierId (removeRol_gevuldeRollen third baseContext secondRole secondId)
        Tuple remaining _ <- runMonadPerspectivesQuery dossierId (getFilledRoles baseContext baseRole)
        pure { empty, both, compiled, withMissingAspect, remaining, firstRequests, secondRequests, requestsWithMissingAspect, filledKeys, fillerKeys, missingContextKeys, firstId, secondId, thirdId, baseRole, baseContext }
      equal [] result.empty
      assert "Both concrete types are returned even with legacy aliases" $
        all (\id -> any (_ == id) result.both) [ result.firstId, result.secondId, result.thirdId ] && length result.both == 3
      assert "The compiled binder returns the same results" $
        all (\id -> any (_ == unwrap id) result.compiled) [ result.firstId, result.secondId, result.thirdId ] && length result.compiled == 3
      assert "Unavailable unrelated aspects do not hide matching roles" $
        all (\id -> any (_ == id) result.withMissingAspect) [ result.firstId, result.secondId, result.thirdId ] && length result.withMissingAspect == 3
      assert "Removing one binding preserves the others" $
        all (\id -> any (_ == id) result.remaining) [ result.firstId, result.thirdId ] && length result.remaining == 2
      equal [ 42 ] result.firstRequests
      equal [ 42 ] result.secondRequests
      equal [ 42 ] result.requestsWithMissingAspect
      assert "Binding changes index the filled role and context aspects" $
        any
          ( case _ of
              RTFilledKey { filledRole_destination, filledContext_destination } -> filledRole_destination == result.baseRole && filledContext_destination == result.baseContext
              _ -> false
          )
          result.filledKeys
      assert "Unavailable context aspects do not prevent indexing available aspects" $
        any
          ( case _ of
              RTFilledKey { filledRole_destination, filledContext_destination } -> filledRole_destination == result.baseRole && filledContext_destination == result.baseContext
              _ -> false
          )
          result.missingContextKeys
      assert "Binding changes index the inverse filled role and context aspects" $
        any
          ( case _ of
              RTFillerKey { filledRole_origin, filledContext_origin } -> filledRole_origin == result.baseRole && filledContext_origin == result.baseContext
              _ -> false
          )
          result.fillerKeys

  for_
    [ { name: "readable names", context: ContextType modelName, role: role "Person", property: property "Dossier$External$ParticipantName" }
    , { name: "stable IDs", context: ContextType (modelName <> "$context-id"), role: role "role-id", property: property "property-id" }
    ]
    \input -> test ("An unreachable property reports its filler restriction with readable type names from " <> input.name) $
      withCompiledModel "Attendees >> binding" \dfr _ -> do
        let
          readableAdt = UET (RoleInContext { context: ContextType modelName, role: role "Person" })
          readableProp = ENP (property "Dossier$External$ParticipantName")
          invalidQuery = SQD
            (RDOM (UET (RoleInContext { context: input.context, role: input.role })))
            (PropertyGetter (ENP input.property))
            (VDOM PString Nothing)
            True
            False
        Tuple result _ <- runP do
          void $ storeDomeinFileInCache (ModelUri modelName) (toStableDomeinFile $ DomeinFile dfr)
          Context context <- getContext (ContextType modelName)
          EnumeratedRole person <- getEnumeratedRole (role "Person")
          EnumeratedProperty participantName <- getEnumeratedProperty (property "Dossier$External$ParticipantName")
          cacheInDomeinFile input.context (Context context { id = input.context })
          cacheInDomeinFile input.role (EnumeratedRole person { id = input.role, context = input.context })
          cacheInDomeinFile input.property (EnumeratedProperty participantName { id = input.property })
          runPhaseTwo' (invert invalidQuery)
        case result of
          Left errors -> equal
            [ Custom $ "expandPropertyQuery: no filler restriction found for ADT " <> show readableAdt <> " and property " <> show readableProp <> "." ]
            errors
          Right _ -> assert "Invalid property access must not be silently skipped" false

withInversions :: QueryFunctionDescription -> (Array AnchoredQueryWithAKink -> Test) -> Test
withInversions query assertions = do
  Tuple result _ <- runP $ runPhaseTwo' do
    anchored <- invertWithAnchors query
    plain <- invert query
    pure $ Tuple anchored plain
  case result of
    Left err -> assert (show err) false
    Right (Tuple anchored plain) -> do
      equal plain (map _.query anchored)
      assertions anchored

anchorMarkers :: AnchoredQueryWithAKink -> Array PropertyAnchor
anchorMarkers = map _.propertyAnchor <<< _.steps

withCompiledQueries :: String -> (StoredQueries -> Test) -> Test
withCompiledQueries selection assertions = withCompiledModel selection \_ queries -> assertions queries

withCompiledModel :: String -> (DomeinFileRecord Readable -> StoredQueries -> Test) -> Test
withCompiledModel selection = withCompiledSource (model selection)

withCompiledSource :: String -> (DomeinFileRecord Readable -> StoredQueries -> Test) -> Test
withCompiledSource source assertions = do
  parsed <- runIndentParser source ARC.domain
  case parsed of
    Left err -> assert (show err) false
    Right root -> do
      Tuple result state <- runPhaseTwo' (traverseDomain root)
      case result of
        Left err -> assert (show err) false
        Right (DomeinFile dfr) -> do
          compiled <- runP $ phaseThree dfr state.postponedStateQualifiedParts state.screens
          case compiled of
            Left err -> assert (show err) false
            Right (Tuple dfr' queries) -> assertions dfr' queries

model :: String -> String
model selection = joinWith "\n"
  [ "domain " <> modelName
  , "  use this for " <> modelName
  , "  user Person"
  , "    indexed this:CurrentPerson"
  , "    property Active (Boolean)"
  , "  case Meeting"
  , "    user Viewer"
  , "      perspective on OwnAttendees"
  , "        props (ParticipantName) verbs (Consult)"
  , "    context Attendees (relational) filledBy Dossier"
  , "    thing OwnAttendees = " <> selection
  , "  case Dossier"
  , "    external"
  , "      property ParticipantName (String)"
  , "      property Eligible (Boolean)"
  , "    user Ambassador filledBy Person"
  , "      property Approved (Boolean)"
  ]

allFilledModel :: String
allFilledModel = joinWith "\n"
  [ "domain " <> modelName
  , "  thing Person"
  , "  case Meeting"
  , "    user Manager"
  , "      perspective on First"
  , "        only (Fill)"
  , "        action Replace"
  , "          bind_ context >> Replacement >> binding to context >> Selected"
  , "    thing Original filledBy Person"
  , "    thing Replacement filledBy Person"
  , "    thing First filledBy Person"
  , "    thing Selected = Original >> binding >> allfilledroles"
  , "    state HasSelection = exists Selected"
  ]

filteredStateModel :: Boolean -> Boolean -> String
filteredStateModel flagLocal valueLocal = joinWith "\n" $
  [ "domain " <> modelName
  , "  case Meeting"
  , "    user Viewer"
  , "      state Expires = exists SelectedName"
  , "      property SelectedName = (filter context >> Attendees with Eligible) >> ParticipantName"
  , "    context Attendees (relational) filledBy Dossier"
  ]
    <> (if flagLocal then [ "      property Eligible (Boolean)" ] else [])
    <> (if valueLocal then [ "      property ParticipantName (String)" ] else [])
    <> [ "  case Dossier", "    external" ]
    <> (if flagLocal then [] else [ "      property Eligible (Boolean)" ])
    <> (if valueLocal then [] else [ "      property ParticipantName (String)" ])

filteredDateModel :: String
filteredDateModel = joinWith "\n"
  [ "domain " <> modelName
  , "  case Meeting"
  , "    external"
  , "      property Today (Date)"
  , "    user Viewer"
  , "      state Expires = context >> extern >> Today >= Latest"
  , "      property Latest = (filter context >> Attendees with Eligible) >> EndDate >>= maximum"
  , "    context Attendees (relational) filledBy Dossier"
  , "  case Dossier"
  , "    external"
  , "      property Eligible (Boolean)"
  , "      property EndDate (Date)"
  ]

originFilteredStateModel :: String
originFilteredStateModel = joinWith "\n"
  [ "domain " <> modelName
  , "  case Meeting"
  , "    user Viewer"
  , "      property Enabled (Boolean)"
  , "      state Expires = exists ((filter context >> Attendees with (Eligible == origin >> Enabled)) >> ParticipantName)"
  , "    context Attendees (relational) filledBy Dossier"
  , "  case Dossier"
  , "    external"
  , "      property Eligible (Boolean)"
  , "      property ParticipantName (String)"
  ]

containsFilter :: QueryFunctionDescription -> Boolean
containsFilter (UQD _ FilterF _ _ _ _) = true
containsFilter (UQD _ _ query _ _ _) = containsFilter query
containsFilter (BQD _ _ left right _ _ _) = containsFilter left || containsFilter right
containsFilter (MQD _ _ args _ _ _) = any containsFilter args
containsFilter _ = false

meetingRoleId :: RoleInstance
meetingRoleId = RoleInstance "allfilledroles-second"

modelName :: String
modelName = "model://example.org#PropertyAnchors"

role :: String -> EnumeratedRoleType
role name = EnumeratedRoleType (modelName <> "$" <> name)

property :: String -> EnumeratedPropertyType
property name = EnumeratedPropertyType (modelName <> "$" <> name)

hasPropertyKey :: EnumeratedPropertyType -> StoredQueries -> Boolean
hasPropertyKey expected = any (matchesPropertyKey expected)

matchesPropertyKey :: forall r. EnumeratedPropertyType -> { queryType :: String, keys :: Array String | r } -> Boolean
matchesPropertyKey expected { queryType, keys } =
  any
    ( \key -> case deserializeInvertedQueryKey queryType key of
        Just (RTPropertyKey { property: actual }) -> actual == expected
        _ -> false
    )
    keys

evaluatePropertyQueries :: EnumeratedPropertyType -> StoredQueries -> MonadPerspectives (Array String)
evaluatePropertyQueries expected queries = nub <<< concat <$> for (filter (matchesPropertyKey expected) queries)
  \{ query: InvertedQuery { description: ZQ backward _ } } -> case backward of
    Nothing -> throwError $ error "An indexed property query must have a backwards path."
    Just query -> do
      compiled <- compileFunction query
      unwrap dossierId ##= compiled

meetingId :: ContextInstance
meetingId = ContextInstance "property-anchor-meeting"

attendeeId :: RoleInstance
attendeeId = RoleInstance "property-anchor-attendee"

viewerId :: RoleInstance
viewerId = RoleInstance "property-anchor-viewer"

dossierId :: RoleInstance
dossierId = RoleInstance "property-anchor-dossier-external"

hasBindingKey :: EnumeratedRoleType -> StoredQueries -> Boolean
hasBindingKey expected = any \{ queryType, keys } ->
  any
    ( \key -> case deserializeInvertedQueryKey queryType key of
        Just (RTFilledKey { filledRole_destination }) -> filledRole_destination == expected
        Just (RTFillerKey { filledRole_origin }) -> filledRole_origin == expected
        _ -> false
    )
    keys

hasContextKey :: EnumeratedRoleType -> StoredQueries -> Boolean
hasContextKey expected = any \{ queryType, keys } ->
  any
    ( \key -> case deserializeInvertedQueryKey queryType key of
        Just (RTContextKey { role_origin }) -> role_origin == expected
        _ -> false
    )
    keys

itemDomain :: Domain
itemDomain = RDOM (UET (RoleInContext { context: ContextType modelName, role: role "Items" }))

source :: QueryFunctionDescription
source = SQD (CDOM (UET (ContextType modelName))) (RolGetter (ENR (role "Items"))) itemDomain False False

filterStep :: QueryFunctionDescription
filterStep = UQD itemDomain FilterF
  ( UQD itemDomain (UnaryCombinator ExistsF)
      (SQD itemDomain (FilledF (role "Items") (ContextType modelName)) itemDomain False False)
      (VDOM PBool Nothing)
      True
      True
  )
  itemDomain
  False
  False
