module Test.Parsing.Arc.PhaseThree where

import Prelude

import Control.Monad.Free (Free)
import Control.Monad.State (modify)
import Control.Monad.Trans.Class (lift)
import Data.Array (elemIndex, filter, fromFoldable, head, length, uncons)
import Data.Either (Either(..))
import Data.Foldable (any, foldMap, for_)
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replace)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, error, throwError)
import Effect.Aff.Class (liftAff)
import Effect.Class.Console (logShow)
import Foreign (MultipleErrors)
import Foreign.Object (empty, insert, keys, lookup)
import Node.Encoding as ENC
import Node.FS.Aff (readTextFile)
import Node.Path as Path
import Parsing (ParseError)
import Perspectives.CoreTypes (MonadPerspectives)
import Perspectives.Data.EncodableMap as EM
import Perspectives.DomeinCache (removeDomeinFileFromCache, storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..), DomeinFileRecord, defaultDomeinFileRecord)
import Perspectives.External.CoreModules (addAllExternalFunctions)
import Perspectives.Identifiers (Namespace)
import Perspectives.ModelDependencies.Readable (chatAspect)
import Perspectives.Parsing.Arc (domain) as ARC
import Perspectives.Parsing.Arc.AST (ContextE(..))
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseThree (phaseThree)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (runPhaseTwo', runPhaseTwo_', toStableDomeinFile)
import Perspectives.Parsing.Arc.PhaseThree.Screens (handleScreens)
import Perspectives.Parsing.Arc.CheckSynchronization (propertyProvenanceWarnings)
import Perspectives.Parsing.Arc.Position (arcParserStartPosition)
import Perspectives.PerspectivesState (getWarnings)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), RoleInContext(..), queryFunction, range)
import Perspectives.Representation.ADT (ADT(..), equalsOrSpecialises_)
import Perspectives.Representation.Action (effectOfAction)
import Perspectives.Representation.CNF (toConjunctiveNormalForm)
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..), defaultEnumeratedRole)
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.Context (ContextKind(..), defaultContext)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), StateSpec(..), perspectiveSupportsProperty)
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..)) as QF
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.ScreenDefinition (ScreenDefinition(..), WhoWhatWhereScreenDef(..), Who(..), TableFormOrWhenDef(..), TableFormDef(..), FormDef(..), TableDef(..), RowDef(..), ScreenElementDef(..), FieldConstraintDef)
import Simple.JSON as JSON
import Record as Record
import Type.Proxy (Proxy(..))
import Perspectives.Representation.Class.PersistentType (getEnumeratedRole)
import Perspectives.Representation.Class.Role (completeDeclaredType, completeExpandedType, declaredType, expandUnexpandedLeaves, toConjunctiveNormalForm_)
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType(..), CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleKind(UserRole), RoleType(..), StateIdentifier(..), propertytype2string)
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Representation.View (View(..))
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable)
import Perspectives.Warning (PerspectivesWarning(..))
import Test.Parsing.DomeinFileSelectors (ensureCRole, ensureDescription, ensureERole, ensureEnumeratedProperty, ensurePerspectiveOn, ensurePropertyVerbsInState, ensureState, enumeratedPropertyIsFunctional, exists, failure, haveVerbs, isCalculationOf, objectOfPerspective, stateQuery, ensureOnEntry)
import Test.Perspectives.Utils (runP)
import Test.Unit (Test, TestF, TestSuite, suite, test, testOnly)
import Test.Unit.Assert (assert)
import Test.Unit.Main (runTest)

withDomeinFile :: forall a. Namespace -> DomeinFile Readable -> MonadPerspectives a -> MonadPerspectives a
withDomeinFile ns df mpa = do
  void $ storeDomeinFileInCache (ModelUri ns) (toStableDomeinFile df)
  r <- mpa
  removeDomeinFileFromCache (ModelUri ns)
  pure r

findQueryFunction :: QueryFunction -> QueryFunctionDescription -> Maybe QueryFunctionDescription
findQueryFunction target qfd
  | queryFunction qfd == target = Just qfd
  | otherwise =
      case qfd of
        SQD _ _ _ _ _ -> Nothing
        UQD _ _ inner _ _ _ -> findQueryFunction target inner
        BQD _ _ left right _ _ _ ->
          case findQueryFunction target left of
            Just found -> Just found
            Nothing -> findQueryFunction target right
        MQD _ _ arguments _ _ _ -> findInArray arguments
      where
      findInArray arguments = case uncons arguments of
        Nothing -> Nothing
        Just { head: first, tail: rest } ->
          case findQueryFunction target first of
            Just found -> Just found
            Nothing -> findInArray rest

completeTypeNormalisationSuite :: Free TestF Unit
completeTypeNormalisationSuite = test "PhaseThree completeType matches on-the-fly normalisation." do
  (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#MyTestDomain\n  thing Base (mandatory)\n  thing Filler2 (mandatory)\n  thing Filler1 (mandatory) filledBy Filler2\n  thing Binder (mandatory) filledBy Filler1\n    aspect model://example.org#MyTestDomain$Base" ARC.domain
  case r of
    Left e -> assert (show e) false
    Right ctxt@(ContextE { id }) -> do
      runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple phaseTwoResult state) ->
        case phaseTwoResult of
          Left e -> assert (show e) false
          Right (DomeinFile dr') ->
            runP (phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
              case _ of
                Left e -> assert (show e) false
                Right (Tuple correctedDFR _) ->
                  runP $ withDomeinFile id (DomeinFile correctedDFR) do
                    for_ (keys correctedDFR.enumeratedRoles) \roleId -> do
                      role@(EnumeratedRole { completeType }) <- getEnumeratedRole (EnumeratedRoleType roleId)
                      declaredExpanded <- expandUnexpandedLeaves (declaredType role)
                      completeExpanded <- completeExpandedType role
                      expandedDnf <- completeDeclaredType role >>= expandUnexpandedLeaves >>= pure <<< toConjunctiveNormalForm
                      normalizedDnf <- completeDeclaredType role >>= toConjunctiveNormalForm_
                      liftAff $ assert
                        ("declaredType and completeExpandedType have the same normalized type for " <> roleId)
                        (toConjunctiveNormalForm declaredExpanded == toConjunctiveNormalForm completeExpanded)
                      liftAff $ assert ("expanding the declared type yields the stored completeType for " <> roleId) (expandedDnf == completeType)
                      liftAff $ assert ("The normalisation helper yields the stored completeType for " <> roleId) (normalizedDnf == completeType)

recursiveFillerComparisonSuite :: Free TestF Unit
recursiveFillerComparisonSuite = test "Recursive filler matching uses the filler role type, not the filler runtime chain." do
  (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#MyTestDomain\n  thing Person (mandatory)\n  thing Employee (mandatory)\n  thing Binder (mandatory) filledBy Employee" ARC.domain
  case r of
    Left e -> assert (show e) false
    Right ctxt@(ContextE { id }) -> do
      runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple phaseTwoResult state) ->
        case phaseTwoResult of
          Left e -> assert (show e) false
          Right (DomeinFile dr') ->
            runP (phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
              case _ of
                Left e -> assert (show e) false
                Right (Tuple correctedDFR _) ->
                  runP $ withDomeinFile id (DomeinFile correctedDFR) do
                    employeeRole@(EnumeratedRole { completeType: employeeType }) <- getEnumeratedRole (EnumeratedRoleType "model://example.org#MyTestDomain$Employee")
                    personRole@(EnumeratedRole { completeType: personType }) <- getEnumeratedRole (EnumeratedRoleType "model://example.org#MyTestDomain$Person")
                    employeeRuntimeType <- toConjunctiveNormalForm_ (PROD [ declaredType employeeRole, declaredType personRole ])
                    liftAff $ assert "Employee itself is not a Person for recursive filler matching." (not $ employeeType `equalsOrSpecialises_` personType)
                    liftAff $ assert "An Employee filled by a Person would match Person only via its runtime filler chain." (employeeRuntimeType `equalsOrSpecialises_` personType)

inheritedScreenPropertiesSuite :: Free TestF Unit
inheritedScreenPropertiesSuite = suite "Inherited screen properties" do
  for_
    [ { stable: false, property: "LastName", expectedWarnings: 0 }
    , { stable: true, property: "LastName", expectedWarnings: 0 }
    , { stable: true, property: "PrivateName", expectedWarnings: 1 }
    ]
    \{ stable, property, expectedWarnings } -> test ("Screen selects " <> property <> " from an inherited perspective (stable IDs: " <> show stable <> ")") do
      let
        model = "model://example.org#MyTestDomain"
        lastName = EnumeratedPropertyType (model <> "$Body$Admin$LastName")
        stableLastName = EnumeratedPropertyType (model <> "$lastNameCuid")
        source = "domain " <> model <> "\n"
          <> "  case Body\n"
          <> "    user Admin\n"
          <> "      property LastName (String)\n"
          <> "      property PrivateName (String)\n"
          <> "    user Accounts\n"
          <> "      perspective on Admin\n"
          <> "        props (LastName) verbs (Consult)\n"
          <> "  case Repository\n"
          <> "    user Admin\n"
          <> "      aspect "
          <> model
          <> "$Body$Admin\n"
          <> "    user Authors\n"
          <> "      aspect "
          <> model
          <> "$Body$Accounts\n"
          <> "      screen\n"
          <> "        who\n"
          <> "          Admin\n"
          <> "            master\n"
          <> "              nocolumntitles\n"
          <> "              with props ("
          <> property
          <> ")\n"
          <> "              fields\n"
          <> "                LastName\n"
          <> "                  columnWeight = 2\n"
          <> "            detail\n"
          <> "              norolecard\n"
          <> "              noidentifier\n"
          <> "        what\n"
          <> "          row\n"
          <> "            markdown <Repository>\n"
          <> "        where\n"
      parsed <- runIndentParser source ARC.domain
      case parsed of
        Left err -> assert (show err) false
        Right root -> do
          Tuple result state <- runPhaseTwo' (traverseDomain root)
          case result of
            Left err -> assert (show err) false
            Right (DomeinFile df) -> do
              compiled <- runP $ phaseThree df state.postponedStateQualifiedParts Nil
              case compiled of
                Left err -> assert (show err) false
                Right (Tuple corrected _) -> do
                  author@(EnumeratedRole authorRecord) <- ensureERole (model <> "$Repository$Authors") corrected
                  (EnumeratedProperty lastNameRecord) <- ensureEnumeratedProperty (model <> "$Body$Admin$LastName") corrected
                  let
                    -- Model the stable property IDs carried by an imported aspect perspective.
                    stablePerspective (Perspective p) = Perspective p
                      { propertyVerbs = p.propertyVerbs <#> map
                          (\(PropertyVerbs props verbs) -> PropertyVerbs (props <#> \prop -> if prop == ENP lastName then ENP stableLastName else prop) verbs)
                      }
                    author' = if stable then EnumeratedRole authorRecord { perspectives = map stablePerspective authorRecord.perspectives } else author
                    properties = if stable then insert (model <> "$lastNameCuid") (EnumeratedProperty lastNameRecord { id = stableLastName }) corrected.enumeratedProperties else corrected.enumeratedProperties
                    screenDF = corrected
                      { enumeratedRoles = insert (model <> "$Repository$Authors") author' corrected.enumeratedRoles
                      , enumeratedProperties = properties
                      }
                  assert "Authors inherits the LastName permission on Admin" $
                    case head authorRecord.perspectives of
                      Nothing -> false
                      Just p -> perspectiveSupportsProperty p (ENP lastName)
                  Tuple screenResult warnings <- runP do
                    -- Who/what/where screens check their objects against System's Chat aspect.
                    let systemModel = "model://perspectives.domains#System"
                    void $ storeDomeinFileInCache (ModelUri systemModel) $ DomeinFile
                      ( defaultDomeinFileRecord
                          { id = ModelUri systemModel
                          , namespace = ModelUri systemModel
                          , enumeratedRoles = insert chatAspect (defaultEnumeratedRole chatAspect "Chat" UserRole systemModel arcParserStartPosition) empty
                          }
                      )
                    Tuple screenResult screenState <- runPhaseTwo_' (handleScreens state.screens) screenDF empty empty Nil
                    warnings <- getWarnings
                    pure $ Tuple (map (\_ -> screenState.dfr.screens) screenResult) warnings
                  case screenResult of
                    Left err -> assert (show err) false
                    Right screens -> do
                      let relevant = filter (contains (Pattern "does not have a perspective that includes") <<< _.message) warnings
                      assert ("Unexpected screen warnings: " <> show relevant) (length relevant == expectedWarnings)
                      case head (fromFoldable $ EM.values screens) of
                        Just screen@(ScreenDefinition { whoWhatWhereScreen: Just (WhoWhatWhereScreenDef { who: Who { userRoles } }) }) -> do
                          case head userRoles of
                            Just (PlainTableFormDef (TableFormDef { table: TableDef { widgetCommonFields: tableFields }, form: FormDef { widgetCommonFields } })) -> do
                              assert "Master tables retain column weights"
                                (map (map _.columnWeight) tableFields.fieldConstraints == Just [ Just 2 ])
                              assert "Master tables retain column title suppression"
                                (tableFields.noColumnTitles == Just true && widgetCommonFields.noColumnTitles == Just false)
                              assert "Compiled detail forms retain both display options"
                                (widgetCommonFields.noRoleCard == Just true && widgetCommonFields.noIdentifier == Just true)
                              let
                                legacyFields = Record.delete (Proxy :: Proxy "noRoleCard")
                                  (Record.delete (Proxy :: Proxy "noIdentifier") widgetCommonFields)
                                legacyJSON = JSON.writeJSON { tag: "FormDef", markdown: ([] :: Array String), widgetCommonFields: legacyFields }
                              case JSON.readJSON legacyJSON of
                                Right (FormDef { widgetCommonFields: decodedFields }) ->
                                  assert "Older compiled forms retain the default display behavior"
                                    (decodedFields.noRoleCard == Nothing && decodedFields.noIdentifier == Nothing)
                                Left err -> assert (show err) false
                              let
                                legacyTableFields = Record.delete (Proxy :: Proxy "noColumnTitles") tableFields
                                legacyTableJSON = JSON.writeJSON { tag: "TableDef", markdown: ([] :: Array String), widgetCommonFields: legacyTableFields }
                              case JSON.readJSON legacyTableJSON of
                                Right (TableDef { widgetCommonFields: decodedFields }) ->
                                  assert "Older compiled tables show column titles by default" (decodedFields.noColumnTitles == Nothing)
                                Left err -> assert (show err) false
                            _ -> assert "Expected a compiled master-detail item" false
                          case JSON.readJSON (JSON.writeJSON screen) of
                            Right decoded -> assert "Screen serialization preserves form display options" (decoded == screen)
                            Left err -> assert (show err) false
                        _ -> assert "Expected a compiled who/what/where screen" false

main :: Effect Unit
main = runTest do
  privatePerspectiveFilterSuite
  inheritedScreenPropertiesSuite
  columnWeightsSuite
  inheritedProvenanceSuite
  provenanceEvidenceSuite

privatePerspectiveFilterSuite :: Free TestF Unit
privatePerspectiveFilterSuite = suite "Private perspective filter dependencies" do
  for_ [ "selfonly", "authoronly" ] \facet ->
    test ("Rejects ordering an externally visible perspective by a " <> facet <> " property") do
      result <- compilePrivacyFilterSource $ privacyFilterSource facet "Observer" "Item sorted by Secret" ""
      case result of
        Left errors -> assert ("Expected private sort key diagnostic: " <> show errors) $
          any
            ( case _ of
                PrivatePropertyInPerspectiveFilter _ _ _ -> true
                _ -> false
            )
            errors
        Right _ -> assert "Private sort keys must not be exposed" false

  for_ [ "selfonly", "authoronly" ] \facet ->
    for_
      [ { object: "filter Item with Secret", declaration: "" }
      , { object: "Selected", declaration: "  thing Selected = filter Item with Derived\n" }
      ]
      \example -> test ("Accepts " <> facet <> " in an authoronly perspective: " <> example.object) do
        let source = authorOnlySource $ privacyFilterSource facet "Observer" example.object example.declaration
        result <- compilePrivacyFilterSource source
        case result of
          Left errors -> assert (show errors) false
          Right _ -> pure unit

  test "Indexes public perspectives but not authoronly property perspectives" do
    for_ [ false, true ] \authorOnly -> do
      let
        source = privacyFilterSource "selfonly" "Observer" "filter Item with Allowed" ""
        observer = ENR $ EnumeratedRoleType "model://example.org#PrivacyFilter$Observer"
      result <- compilePrivacyFilterSource $ if authorOnly then authorOnlySource source else source
      case result of
        Left errors -> assert (show errors) false
        Right (Tuple _ queries) ->
          assert ("Unexpected synchronization indexes, authoronly=" <> show authorOnly) $
            any (\q -> any (_ == observer) (unwrap q.query).users) queries == not authorOnly

  test "Indexes public role-verb perspectives but not authoronly role-verb perspectives" do
    for_ [ false, true ] \authorOnly -> do
      let
        base = privacyFilterSource "selfonly" "Observer" "filter Item with Allowed" ""
        marked = if authorOnly then authorOnlySource base else base
        source = replace (Pattern "props (Visible) verbs (Consult)") (Replacement "only (Delete)") marked
        observer = ENR $ EnumeratedRoleType "model://example.org#PrivacyFilter$Observer"
      result <- compilePrivacyFilterSource source
      case result of
        Left errors -> assert (show errors) false
        Right (Tuple _ queries) ->
          assert ("Unexpected role synchronization indexes, authoronly=" <> show authorOnly) $
            any (\q -> any (_ == observer) (unwrap q.query).users) queries == not authorOnly

  test "Keeps private-property state reevaluation indexes with an authoronly perspective" do
    let
      source = replace (Pattern "    property Visible (String)\n")
        (Replacement "    property Visible (String)\n    state Active = Secret\n")
        (authorOnlySource $ privacyFilterSource "selfonly" "Observer" "filter Item with Secret" "")
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert (show errors) false
      Right (Tuple _ queries) ->
        assert "Private state predicates still need an inverted query" $
          any (\q -> any (contains $ Pattern "$Item$Secret") q.keys && (unwrap q.query).users == []) queries

  test "Checks ordinary perspectives on a calculated subject independently" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  thing Item"
        , "    property Secret (Boolean, selfonly)"
        , "    property Allowed (Boolean)"
        , "    property Visible (String)"
        , "  user Candidate"
        , "  user Observer = Candidate"
        , "    perspective on filter Item with Allowed"
        , "      authoronly"
        , "      props (Visible) verbs (Consult)"
        , "    perspective on filter Item with Secret"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert ("Expected private filter diagnostic: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ _ -> true
              _ -> false
          )
          errors
      Right _ -> assert "The ordinary calculated-user perspective must be checked" false

  test "Accepts a private object filter in an authoronly calculated-user perspective" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  thing Item"
        , "    property Secret (Boolean, authoronly)"
        , "    property Visible (String)"
        , "  user Candidate"
        , "  user Observer = Candidate"
        , "    perspective on filter Item with Secret"
        , "      authoronly"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert (show errors) false
      Right _ -> pure unit

  test "Checks each perspective separately for a mixed subject" do
    let
      source = replace
        (Pattern "      props (Visible) verbs (Consult)\n")
        (Replacement "      props (Visible) verbs (Consult)\n    perspective on Selected\n      props (Visible) verbs (Consult)\n")
        ( authorOnlySource $ privacyFilterSource "selfonly" "Observer" "filter Item with Allowed"
            "  thing Selected = filter Item with Secret\n"
        )
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert ("Expected private filter diagnostic: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ _ -> true
              _ -> false
          )
          errors
      Right _ -> assert "A separate ordinary perspective must not expose the private selection" false

  for_ [ "selfonly", "authoronly" ] \facet ->
    for_
      [ { name: "direct", object: "filter Item with Secret", declaration: "" }
      , { name: "calculated property", object: "filter Item with Derived", declaration: "" }
      , { name: "calculated role", object: "Selected", declaration: "  thing Selected = filter Item with Secret\n" }
      , { name: "nested calculated role and property", object: "Selected", declaration: "  thing Intermediate = filter Item with Derived\n  thing Selected = Intermediate\n" }
      ]
      \example -> test ("Rejects " <> facet <> " through " <> example.name) do
        let source = privacyFilterSource facet "Observer" example.object example.declaration
        result <- compilePrivacyFilterSource source
        case result of
          Left errors -> assert ("Expected private filter diagnostic, got: " <> show errors) $
            any
              ( case _ of
                  PrivatePropertyInPerspectiveFilter _ _ property -> unwrap property == "model://example.org#PrivacyFilter$Item$Secret"
                  _ -> false
              )
              errors
          Right _ -> assert "A synchronized perspective must not expose private filter membership" false

  test "Accepts a public predicate and an unused private property" do
    result <- compilePrivacyFilterSource $ privacyFilterSource "selfonly" "Observer" "filter Item with Allowed" ""
    case result of
      Left errors -> assert (show errors) false
      Right _ -> pure unit

  test "Accepts a calculated property using private data outside a filter predicate" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  thing Item (relational)"
        , "    property Secret (Boolean, selfonly)"
        , "    property Derived = Secret"
        , "  user Observer"
        , "    perspective on Item"
        , "      props (Derived) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert (show errors) false
      Right _ -> pure unit

  for_ [ false, true ] \authorOnly -> test ("Rejects a private filter in the calculated subject, authoronly=" <> show authorOnly) do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  thing Item"
        , "    property Visible (String)"
        , "  user Candidate (relational)"
        , "    property Secret (Boolean, authoronly)"
        , "  user Observer = filter Candidate with Secret"
        , "    perspective on Item"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource $ if authorOnly then authorOnlySource source else source
    case result of
      Left errors -> assert ("Expected private filter diagnostic, got: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ _ -> true
              _ -> false
          )
          errors
      Right _ -> assert "Calculated recipients must not disclose a private filter" false

  test "Rejects a private replacement of a filtered aspect property" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  use t for model://example.org#PrivacyFilter"
        , "  thing Base"
        , "    property Signal (Boolean)"
        , "  thing Item (relational)"
        , "    aspect t:Base where"
        , "      Signal is replaced by Secret"
        , "    property Secret (Boolean, selfonly)"
        , "    property Visible (String)"
        , "  user Observer"
        , "    perspective on filter Item with Signal"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert ("Expected private replacement diagnostic, got: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ property -> unwrap property == "model://example.org#PrivacyFilter$Item$Secret"
              _ -> false
          )
          errors
      Right _ -> assert "A private replacement must not determine perspective membership" false

  test "Accepts a private alias on an unrelated role" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  use t for model://example.org#PrivacyFilter"
        , "  thing Base"
        , "    property Signal (Boolean)"
        , "  thing Item (relational)"
        , "    aspect t:Base"
        , "    property Visible (String)"
        , "  thing Other"
        , "    aspect t:Base where"
        , "      Signal is replaced by Secret"
        , "    property Secret (Boolean, selfonly)"
        , "  user Observer"
        , "    perspective on filter Item with Signal"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert (show errors) false
      Right _ -> pure unit

  test "Rejects a private replacement on a possible specialized role" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  use t for model://example.org#PrivacyFilter"
        , "  thing Item (relational)"
        , "    property Signal (Boolean)"
        , "    property Visible (String)"
        , "  thing Special"
        , "    aspect t:Item where"
        , "      Signal is replaced by Secret"
        , "    property Secret (Boolean, selfonly)"
        , "  user Observer"
        , "    perspective on filter Item with Signal"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert ("Expected specialized private replacement, got: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ _ -> true
              _ -> false
          )
          errors
      Right _ -> assert "A specialized role can supply the private replacement" false

  test "Rejects a private replacement reached through a specialized role's filler" do
    let
      source = joinWith "\n"
        [ "domain model://example.org#PrivacyFilter"
        , "  use t for model://example.org#PrivacyFilter"
        , "  thing Base"
        , "    property Signal (Boolean)"
        , "  thing Item (relational)"
        , "    aspect t:Base"
        , "    property Visible (String)"
        , "  thing PrivateData"
        , "    aspect t:Base where"
        , "      Signal is replaced by Secret"
        , "    property Secret (Boolean, selfonly)"
        , "  thing Special filledBy PrivateData"
        , "    aspect t:Item"
        , "  user Observer"
        , "    perspective on filter Item with Signal"
        , "      props (Visible) verbs (Consult)"
        ]
    result <- compilePrivacyFilterSource source
    case result of
      Left errors -> assert ("Expected private filler replacement, got: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ _ -> true
              _ -> false
          )
          errors
      Right _ -> assert "A specialized role's filler can supply the private replacement" false

  for_ [ true, false ] \used ->
    test ("Checks private let bindings only when they influence the predicate: " <> show used) do
      let
        declaration = "  thing Selected = letE\n"
          <> "      flag <- exists (Item >> Secret)\n"
          <> "    in\n"
          <> "      filter Item with "
          <> (if used then "flag" else "Allowed")
          <> "\n"
      result <- compilePrivacyFilterSource $ privacyFilterSource "selfonly" "Observer" "Selected" declaration
      case result of
        Left errors ->
          if used then assert ("Expected private let dependency, got: " <> show errors) $
            any
              ( case _ of
                  PrivatePropertyInPerspectiveFilter _ _ _ -> true
                  _ -> false
              )
              errors
          else assert (show errors) false
        Right _ -> assert "A used private binding must be rejected" (not used)

  test "Rejects a filtered selection returned from a let binding" do
    let
      declaration = "  thing Selected = letE\n"
        <> "      chosen <- filter Item with Secret\n"
        <> "    in\n"
        <> "      chosen\n"
    result <- compilePrivacyFilterSource $ privacyFilterSource "authoronly" "Observer" "Selected" declaration
    case result of
      Left errors -> assert ("Expected private filter in used binding, got: " <> show errors) $
        any
          ( case _ of
              PrivatePropertyInPerspectiveFilter _ _ _ -> true
              _ -> false
          )
          errors
      Right _ -> assert "A filter in a returned binding must be checked" false

privacyFilterSource :: String -> String -> String -> String -> String
privacyFilterSource facet subject object declaration =
  "domain model://example.org#PrivacyFilter\n"
    <> "  thing Item (relational)\n"
    <> "    property Secret (Boolean, "
    <> facet
    <> ")\n"
    <> "    property Allowed (Boolean)\n"
    <> "    property Derived = Secret\n"
    <> "    property Visible (String)\n"
    <> "  user "
    <> subject
    <> "\n"
    <> "    perspective on "
    <> object
    <> "\n"
    <> "      props (Visible) verbs (Consult)\n"
    <> declaration

authorOnlySource :: String -> String
authorOnlySource = replace (Pattern "      props (Visible)") (Replacement "      authoronly\n      props (Visible)")

compilePrivacyFilterSource source = do
  parsed <- runIndentParser source ARC.domain
  case parsed of
    Left err -> throwError $ error $ show err
    Right root -> do
      Tuple result state <- runPhaseTwo' (traverseDomain root)
      case result of
        Left errors -> pure $ Left errors
        Right (DomeinFile df) -> runP $ phaseThree df state.postponedStateQualifiedParts Nil

provenanceEvidenceSuite :: Free TestF Unit
provenanceEvidenceSuite = suite "Provenance evidence dependencies" do
  test "Abbreviates binding warning names while retaining External contexts" do
    let
      warning = PropertyProvenanceBindingUnverifiable
        (enumerated "Nested$Activity$Organizer")
        "External"
        [ EnumeratedPropertyType "model://perspectives.domains#System$RoleWithName$Name"
        , EnumeratedPropertyType (provenanceModel <> "$Nested$Activity$External$Description")
        ]
        "the perspective query identifying the objects the writer may modify"
        (roleType "Nested$Kamer$External")
        [ { role: enumerated "Nested$Route$Deelnemer", perspectiveObjects: [ "MyActivities" ] }
        , { role: enumerated "Nested$Route$LegacyReader", perspectiveObjects: [] }
        ]
      message = show warning
    assert "Aspect properties must retain their declaring role" $
      contains (Pattern "'RoleWithName$Name'") message
    assert "External properties and roles must retain their context" $
      contains (Pattern "'Activity$External$Description'") message
        && contains (Pattern "'Kamer$External'") message
    assert "Names must omit model URIs and preceding nesting" $
      contains (Pattern "'Activity$Organizer'") message
        && contains (Pattern "* Route$Deelnemer") message
        && not (contains (Pattern "model://") message)
        && not (contains (Pattern "Nested$") message)
    assert "Warning must identify both writer and reader perspectives" $
      contains (Pattern "made by 'Activity$Organizer' through its perspective on 'External'") message
        && contains (Pattern "Route$Deelnemer (perspective on 'MyActivities')") message
    assert "Missing perspective metadata must be explicit" $
      contains (Pattern "Route$LegacyReader (perspective object unavailable)") message

  for_
    [ { throughFiller: false, replaced: false }
    , { throughFiller: true, replaced: false }
    , { throughFiller: false, replaced: true }
    ]
    \{ throughFiller, replaced } ->
      test ("Scopes shared aspect property receivers to their storage role (through filler: " <> show throughFiller <> ", replaced: " <> show replaced <> ")") do
        warnings <- sourceProvenanceWarnings $ provenanceSource $
          [ "  user Identity"
          , "  thing Named"
          , "    property Name (String)"
          , "  case Parent"
          , "    context Children filledBy Child"
          , "    user Admin filledBy Identity"
          , "  case Child"
          , "    external"
          ]
            <>
              ( if replaced then
                  [ "      aspect t:Named where"
                  , "        Name is replaced by LocalName"
                  , "      property LocalName (String)"
                  ]
                else [ "      aspect t:Named" ]
              )
            <>
              [ "    user Writer = extern >> binder Children >> context >> Admin"
              , "      perspective on extern"
              , "        props (Name) verbs (SetPropertyValue)"
              ]
            <>
              ( if throughFiller then
                  [ "  case Directory"
                  , "    context Entries filledBy (Child, Other)"
                  , "    context MyActivities = Entries >> binding"
                  , "    user Reader"
                  , "      perspective on Entries"
                  , "        props (" <> (if replaced then "LocalName" else "Name") <> ") verbs (Consult)"
                  , "      perspective on MyActivities"
                  , "        props (" <> (if replaced then "LocalName" else "Name") <> ") verbs (Consult)"
                  ]
                else
                  [ "    user Reader"
                  , "      perspective on extern"
                  , "        props (" <> (if replaced then "LocalName" else "Name") <> ") verbs (Consult)"
                  ]
              )
            <>
              [ "  case Other"
              , "    external"
              , "      aspect t:Named"
              , "    user UnrelatedReader"
              , "      perspective on extern"
              , "        props (Name) verbs (Consult)"
              ]
        let
          relevant = filter
            ( case _ of
                PropertyProvenanceBindingUnverifiable author _ _ _ role _ ->
                  author == calculated "Child$Writer" && role == roleType "Parent$Children"
                _ -> false
            )
            warnings
          receiver = enumerated $ if throughFiller then "Directory$Reader" else "Child$Reader"
        assert ("Expected a genuine reverse-link diagnostic: " <> show warnings) $ length relevant == 1
        for_ relevant \warning -> case warning of
          PropertyProvenanceBindingUnverifiable _ _ _ _ _ receivers -> do
            assert ("Unrelated aspect-property readers must be excluded: " <> show receivers) $ (_.role <$> receivers) == [ receiver ]
            for_ receivers \reader ->
              assert ("Warning must identify the receiving perspective object: " <> show warning) $
                if throughFiller then
                  length reader.perspectiveObjects == 2
                    && elemIndex "Entries" reader.perspectiveObjects /= Nothing
                    && elemIndex "MyActivities" reader.perspectiveObjects /= Nothing
                else reader.perspectiveObjects == [ "External" ]
          _ -> assert "Expected a binding diagnostic" false

  test "Names only affected writable properties in a calculated writer's reverse-link warning" do
    warnings <- sourceProvenanceWarnings $ provenanceSource
      [ "  user Identity"
      , "  case Parent"
      , "    context Children filledBy Child"
      , "    user Admin filledBy Identity"
      , "  case Child"
      , "    external"
      , "      property Name (String)"
      , "      property Description (String)"
      , "      property ReadOnly (String)"
      , "      property Unread (String)"
      , "      property Verified (String)"
      , "    user Initializer = extern >> binder Children >> context >> Admin"
      , "      perspective on extern"
      , "        props (Name, Description, Unread, Verified) verbs (SetPropertyValue)"
      , "        props (ReadOnly) verbs (Consult)"
      , "    user Reader filledBy Identity"
      , "      perspective on extern"
      , "        props (Name, Description, ReadOnly) verbs (Consult)"
      , "      perspective on MyActivity"
      , "        props (Name) verbs (Consult)"
      , "      perspective on Other"
      , "        props (OtherName) verbs (Consult)"
      , "    context MyActivity = extern"
      , "    thing Other"
      , "      property OtherName (String)"
      , "    user InformedReader filledBy Identity"
      , "      perspective on extern"
      , "        props (Verified) verbs (Consult)"
      , "      perspective on extern >> binder Children >> binding"
      , "        all roleverbs"
      ]
    let
      relevant = filter
        ( case _ of
            PropertyProvenanceBindingUnverifiable author _ _ _ role _ ->
              author == calculated "Child$Initializer" && role == roleType "Parent$Children"
            _ -> false
        )
        warnings
      name = provenanceModel <> "$Child$External$Name"
      description = provenanceModel <> "$Child$External$Description"
    assert ("Expected one grouped reverse-link diagnostic: " <> show warnings) $ length relevant == 1
    for_ relevant \warning -> case warning of
      PropertyProvenanceBindingUnverifiable _ _ properties dependency _ receivers -> do
        assert ("Unexpected affected properties: " <> show properties) $
          length properties == 2
            && elemIndex (EnumeratedPropertyType name) properties /= Nothing
            && elemIndex (EnumeratedPropertyType description) properties /= Nothing
        assert "Warning must render both affected property names" $
          contains (Pattern "'Child$External$Name'") (show warning)
            && contains (Pattern "'Child$External$Description'") (show warning)
        assert "Warning must shorten writer, binding and reader names without model URIs" $
          contains (Pattern "'Child$Initializer'") (show warning)
            && contains (Pattern "'Parent$Children'") (show warning)
            && contains (Pattern "* Child$Reader") (show warning)
            && not (contains (Pattern "model://") (show warning))
        assert "Warning must explain the authority problem and its writer-side dependency" $
          contains (Pattern "may be unable to verify that this writer is authorized") (show warning)
            && contains (Pattern "calculation identifying the writer") (show warning)
            && dependency == "the calculation identifying the writer"
        assert ("Unexpected affected receivers: " <> show receivers) $ (_.role <$> receivers) == [ enumerated "Child$Reader" ]
        for_ receivers \reader -> do
          assert ("Warning must list all and only receiving perspective objects: " <> show warning) $
            length reader.perspectiveObjects == 2
              && elemIndex "External" reader.perspectiveObjects /= Nothing
              && elemIndex "MyActivity" reader.perspectiveObjects /= Nothing
          assert "Warning must render multiple reader perspectives" $
            contains (Pattern "(perspectives on '") (show warning)
      _ -> assert "Expected a binding diagnostic" false

  for_
    [ { relation: "Meetings", unionReader: false, ordinaryReader: false, foreignObject: false, expectedAlias: false }
    , { relation: "Meetings", unionReader: false, ordinaryReader: true, foreignObject: false, expectedAlias: false }
    , { relation: "OtherMeetings", unionReader: false, ordinaryReader: true, foreignObject: false, expectedAlias: true }
    , { relation: "Meetings", unionReader: true, ordinaryReader: true, foreignObject: false, expectedAlias: true }
    , { relation: "Meetings", unionReader: false, ordinaryReader: true, foreignObject: true, expectedAlias: true }
    ]
    \{ relation, unionReader, ordinaryReader, foreignObject, expectedAlias } ->
      test ("Recognizes writer-relative readers without conflating other paths: " <> relation <> ", union: " <> show unionReader <> ", ordinary reader: " <> show ordinaryReader <> ", foreign object: " <> show foreignObject) do
        let
          alias = "extern >> binder " <> relation <> " >> context >> Organizer"
          calculation = if unionReader then "(" <> alias <> ") union Other" else alias
        warnings <- sourceProvenanceWarnings $ provenanceSource $
          [ "  user Identity"
          , "  case Kamer"
          , "    context Activities (relational) filledBy Activity"
          , "    user Regisseur (relational) filledBy Identity"
          , "  case Activity"
          , "    user Organizer = extern >> binder Activities >> context >> Regisseur"
          , "      perspective on Meetings"
          , "        props (Datum) verbs (SetPropertyValue)"
          , "    context Meetings (relational) filledBy Meeting"
          , "    context OtherMeetings (relational) filledBy Meeting"
          , "  case Meeting"
          , "    external"
          , "      property Datum (String)"
          , "    user Organizer = " <> calculation
          , "      perspective on extern"
          , "        props (Datum) verbs (Consult, SetPropertyValue)"
          ]
            <>
              ( if foreignObject then
                  [ "      perspective on OtherMeeting"
                  , "        props (Datum) verbs (Consult)"
                  ]
                else []
              )
            <>
              [ "    context OtherMeeting (relational) filledBy Meeting"
              , "    user Other filledBy Identity"
              ]
            <>
              ( if ordinaryReader then
                  [ "    user Reader filledBy Identity"
                  , "      perspective on extern"
                  , "        props (Datum) verbs (Consult)"
                  ]
                else []
              )
        let
          relevant = filter
            ( case _ of
                PropertyProvenanceBindingUnverifiable author _ _ _ role _ ->
                  author == calculated "Activity$Organizer" && role == roleType "Kamer$Activities"
                _ -> false
            )
            warnings
        assert ("Unexpected binding warnings: " <> show warnings) $ length relevant == if ordinaryReader then 1 else 0
        for_ relevant case _ of
          PropertyProvenanceBindingUnverifiable _ _ properties _ _ readers -> do
            assert "The affected property must be retained" $
              properties == [ EnumeratedPropertyType (provenanceModel <> "$Meeting$External$Datum") ]
            assert "An ordinary reader still needs independent authority evidence" $
              elemIndex (enumerated "Meeting$Reader") (_.role <$> readers) /= Nothing
            assert ("Unexpected writer-relative reader classification: " <> show readers) $
              (elemIndex (calculated "Meeting$Organizer") (_.role <$> readers) /= Nothing) == expectedAlias
          _ -> assert "Expected a binding warning" false

  for_ [ "none", "instance", "binding" ] \visibility ->
    test ("Distinguishes instance visibility from binding visibility: " <> visibility) do
      warnings <- sourceProvenanceWarnings $ provenanceSource $
        [ "  case Container"
        , "    external"
        , "    thing Data"
        , "      property Name (String)"
        , "    context Reference filledBy Container"
        , "      property Note (String)"
        , "    user Writer"
        , "      perspective on Reference >> binding >> context >> Data"
        , "        props (Name) verbs (SetPropertyValue)"
        , "    user Reader"
        , "      perspective on Data"
        , "        props (Name) verbs (Consult)"
        ] <> case visibility of
          "instance" -> [ "      perspective on Reference", "        props (Note) verbs (Consult)" ]
          "binding" -> [ "      perspective on Reference >> binding", "        all roleverbs" ]
          _ -> []
      let
        bindingWarnings = filter
          ( case _ of
              PropertyProvenanceBindingUnverifiable author _ _ _ role _ ->
                author == enumerated "Container$Writer" && role == roleType "Container$Reference"
              _ -> false
          )
          warnings
      assert ("Unexpected binding diagnostics: " <> show warnings) $
        length bindingWarnings == if visibility == "binding" then 0 else 1
      for_ bindingWarnings \warning -> case warning of
        PropertyProvenanceBindingUnverifiable _ _ _ dependency _ _ ->
          assert ("Warning must identify an object-side dependency: " <> show warning) $
            dependency == "the perspective query identifying the objects the writer may modify"
              && contains (Pattern dependency) (show warning)
              && contains (Pattern "'Container$Reference'") (show warning)
        _ -> assert "Expected a binding diagnostic" false

  test "Does not exempt a predicate binding merely because its role is the bundled object" do
    warnings <- sourceProvenanceWarnings $ provenanceSource
      [ "  thing Filler"
      , "  case Report"
      , "    thing Items filledBy Filler"
      , "      property Name (String)"
      , "    user Writer"
      , "      perspective on filter Items with exists binding"
      , "        props (Name) verbs (SetPropertyValue)"
      , "    user Reader"
      , "      perspective on Items"
      , "        props (Name) verbs (Consult)"
      ]
    assert ("Predicate dependency was discarded: " <> show warnings) $ anyWarning warnings case _ of
      PropertyProvenanceBindingUnverifiable author _ _ _ role _ ->
        author == enumerated "Report$Writer" && role == roleType "Report$Items"
      _ -> false

  test "Checks calculated bootstrap authority even when it cannot write properties" do
    warnings <- sourceProvenanceWarnings $ provenanceSource
      [ "  user Identity"
      , "  case Parent"
      , "    context Children filledBy Child"
      , "    user Admin filledBy Identity"
      , "  case Child"
      , "    user Initializer = filter (extern >> binder Children >> context >> Admin) with filledBy me"
      , "      perspective on Organizer"
      , "        only (Create, Fill)"
      , "    user Organizer filledBy Identity"
      , "      property Name (String)"
      , "    user Reader filledBy Identity"
      , "      perspective on Organizer"
      , "        props (Name) verbs (Consult)"
      ]
    assert ("Missing bootstrap authority diagnostic: " <> show warnings) $ anyWarning warnings case _ of
      CalculatedRoleAuthorityUnverifiable author _ _ _ receivers ->
        author == calculated "Child$Initializer" && elemIndex (enumerated "Child$Reader") receivers /= Nothing
      _ -> false
    assert "Bootstrap diagnostics must not claim property-provenance rejection" $ not $ anyWarning warnings case _ of
      PropertyProvenanceUnverifiable _ _ _ _ _ -> true
      PropertyProvenanceBindingUnverifiable _ _ _ _ _ _ -> true
      _ -> false

  for_ [ "me", "filter Authors with filledBy me" ] \subject ->
    test ("Accepts author-relative authority with bundled evidence: " <> subject) do
      warnings <- sourceProvenanceWarnings $ provenanceSource
        [ "  case Report"
        , "    external"
        , "      property Datum (String)"
        , "    user Authors filledBy model://perspectives.domains#System$SocialEnvironment$Persons"
        , "    user Initializer = " <> subject
        , "      perspective on Authors"
        , "        only (Create, Fill)"
        , "      perspective on extern"
        , "        props (Datum) verbs (SetPropertyValue)"
        , "    user Reader"
        , "      perspective on extern"
        , "        props (Datum) verbs (Consult)"
        ]
      assert ("Valid property authority was diagnosed: " <> show warnings) $ not $ anyWarning warnings case _ of
        PropertyProvenanceUnverifiable _ _ _ _ _ -> true
        PropertyProvenanceBindingUnverifiable _ _ _ _ _ _ -> true
        PropertyProvenanceInstallationContext _ _ _ _ _ -> true
        _ -> false
      when (subject == "me")
        $ assert ("Bare me must not introduce bootstrap dependencies: " <> show warnings)
        $ not
        $ anyWarning warnings case _ of
            CalculatedRoleAuthorityUnverifiable _ _ _ _ _ -> true
            _ -> false

  test "Warns about installation-relative indexed lookups even when the target is visible" do
    warnings <- sourceProvenanceWarnings $ provenanceSource
      [ "  case App"
      , "    indexed t:MyApp"
      , "    thing Items"
      , "      property Name (String)"
      , "    user Reader"
      , "      perspective on Items"
      , "        props (Name) verbs (Consult)"
      , "      perspective on extern"
      , "        all roleverbs"
      , "  case Tools"
      , "    user Writer"
      , "      perspective on t:MyApp >> Items"
      , "        props (Name) verbs (SetPropertyValue)"
      ]
    assert ("Missing indexed-lookup diagnostic: " <> show warnings) $ anyWarning warnings case _ of
      PropertyProvenanceIndexedContext author _ properties context receivers ->
        author == enumerated "Tools$Writer" && context == ContextType (provenanceModel <> "$App")
          && properties == [ EnumeratedPropertyType (provenanceModel <> "$App$Items$Name") ]
          && elemIndex (enumerated "App$Reader") receivers /= Nothing
      _ -> false

  for_ [ "model://perspectives.domains#System", provenanceModel ] \model ->
    for_ [ "TheWorld", "SocialEnvironment" ] \container ->
      test ("Checks predefined provenance containers: " <> model <> "$" <> container) do
        warnings <- sourceProvenanceWarnings $
          "domain " <> model <> "\n  use t for " <> model <> "\n" <> foldMap (_ <> "\n")
            [ "  case " <> container
            , "    indexed t:Container"
            , "    external"
            , "    context Targets filledBy Target"
            , "    user Manager"
            , "      perspective on Targets"
            , "        props (Name) verbs (SetPropertyValue)"
            , "  case Tools"
            , "    user Writer"
            , "      perspective on t:Container >> Targets"
            , "        props (Name) verbs (SetPropertyValue)"
            , "  case Target"
            , "    external"
            , "      property Name (String)"
            , "    user Reader"
            , "      perspective on extern"
            , "        props (Name) verbs (Consult)"
            ]
        let
          contextType = ContextType (model <> "$" <> container)
          expected = model /= "model://perspectives.domains#System"
        assert ("Unexpected installation-context diagnostics: " <> show warnings) $
          anyWarning warnings
            ( case _ of
                PropertyProvenanceInstallationContext _ _ _ context _ -> context == contextType
                _ -> false
            ) == expected
        assert ("Unexpected indexed-context diagnostics: " <> show warnings) $
          anyWarning warnings
            ( case _ of
                PropertyProvenanceIndexedContext _ _ _ context _ -> context == contextType
                _ -> false
            ) == expected

  test "Checks foreign bootstrap object paths even when the calculated subject is me" do
    warnings <- sourceProvenanceWarnings $ provenanceSource
      [ "  user Identity"
      , "  case App"
      , "    indexed t:MyApp"
      , "    user Members filledBy Identity"
      , "      property Name (String)"
      , "    user Reader"
      , "      perspective on Members"
      , "        props (Name) verbs (Consult)"
      , "  case Tools"
      , "    user Initializer = me"
      , "      perspective on t:MyApp >> Members"
      , "        only (Create, Fill)"
      ]
    assert ("Missing bootstrap object-path diagnostic: " <> show warnings) $ anyWarning warnings case _ of
      CalculatedRoleAuthorityUnverifiable author _ dependency _ receivers ->
        author == calculated "Tools$Initializer" && dependency == "installation-relative indexed context lookup"
          && elemIndex (enumerated "App$Reader") receivers /= Nothing
      _ -> false

  for_
    [ { indexed: true, writable: true, disclosed: false, expected: 1 }
    , { indexed: false, writable: true, disclosed: false, expected: 0 }
    , { indexed: true, writable: false, disclosed: false, expected: 0 }
    , { indexed: true, writable: true, disclosed: true, expected: 0 }
    ]
    \{ indexed, writable, disclosed, expected } ->
      test ("Checks installation-context export: " <> show { indexed, writable, disclosed }) do
        warnings <- sourceProvenanceWarnings $ provenanceSource $
          [ "  case App" ]
            <> (if indexed then [ "    indexed t:MyApp" ] else [])
            <>
              [ "    external"
              , "    context Targets filledBy Target"
              , "    user Manager = me"
              , "      perspective on Targets"
              , "        props (Name) verbs (" <> (if writable then "SetPropertyValue" else "Consult") <> ")"
              , "  case Target"
              , "    external"
              , "      property Name (String)"
              , "    user Reader"
              , "      perspective on extern"
              , "        props (Name) verbs (Consult)"
              ]
            <> (if disclosed then [ "      perspective on extern >> binder Targets >> context >> extern", "        all roleverbs" ] else [])
        let
          relevant = filter
            ( case _ of
                PropertyProvenanceInstallationContext author _ _ context receivers ->
                  author == calculated "App$Manager" && context == ContextType (provenanceModel <> "$App")
                    && elemIndex (enumerated "Target$Reader") receivers /= Nothing
                _ -> false
            )
            warnings
        assert ("Unexpected installation-context diagnostics: " <> show warnings) $ length relevant == expected
        for_ relevant \warning -> case warning of
          PropertyProvenanceInstallationContext _ _ properties _ _ ->
            assert ("Warning must identify and render the affected property: " <> show warning) $
              properties == [ EnumeratedPropertyType (provenanceModel <> "$Target$External$Name") ]
                && contains (Pattern (provenanceModel <> "$Target$External$Name")) (show warning)
          _ -> assert "Expected an installation-context diagnostic" false
  where
  roleType name = EnumeratedRoleType $ provenanceModel <> "$" <> name
  enumerated = ENR <<< roleType
  calculated name = CR $ CalculatedRoleType $ provenanceModel <> "$" <> name
  anyWarning warnings predicate = not $ length (filter predicate warnings) == 0

provenanceModel :: String
provenanceModel = "model://example.org#ProvenanceEvidence"

provenanceSource :: Array String -> String
provenanceSource lines = "domain " <> provenanceModel <> "\n  use t for " <> provenanceModel <> "\n"
  <> foldMap (_ <> "\n") lines

sourceProvenanceWarnings :: String -> Aff (Array PerspectivesWarning)
sourceProvenanceWarnings source = do
  parsed <- runIndentParser source ARC.domain
  case parsed of
    Left err -> throwError $ error $ show err
    Right root -> do
      Tuple result state <- runPhaseTwo' (traverseDomain root)
      case result of
        Left err -> throwError $ error $ show err
        Right (DomeinFile df) -> runP do
          let
            system = "model://perspectives.domains#System"
            social = system <> "$SocialEnvironment"
            world = system <> "$TheWorld"
            person = social <> "$Persons"
            identity = world <> "$PerspectivesUsers"
          void $ storeDomeinFileInCache (ModelUri system) $ DomeinFile
            ( defaultDomeinFileRecord
                { id = ModelUri system
                , namespace = ModelUri system
                , contexts = insert social (defaultContext social "SocialEnvironment" Case Nothing arcParserStartPosition Nothing)
                    $ insert world (defaultContext world "TheWorld" Case Nothing arcParserStartPosition Nothing) empty
                , enumeratedRoles =
                    insert person
                      (defaultEnumeratedRole person "Persons" UserRole social arcParserStartPosition)
                      $ insert identity (defaultEnumeratedRole identity "PerspectivesUsers" UserRole world arcParserStartPosition) empty
                }
            )
          compiled <- phaseThree df state.postponedStateQualifiedParts Nil
          case compiled of
            Left err -> throwError $ error $ show err
            Right (Tuple corrected queries) -> do
              Tuple checked _ <- withDomeinFile (unwrap corrected.id) (DomeinFile corrected) $
                runPhaseTwo_'
                  ( do
                      void $ lift $ modify \s -> s { invertedQueries = queries }
                      propertyProvenanceWarnings
                  )
                  corrected
                  empty
                  empty
                  Nil
              case checked of
                Left err -> throwError $ error $ show err
                Right warnings -> do
                  emitted <- getWarnings
                  liftAff $ for_ warnings \warning ->
                    assert ("Compilation did not surface diagnostic: " <> show warning) $
                      elemIndex (show warning) (_.message <$> emitted) /= Nothing
                  pure warnings

inheritedProvenanceSuite :: Free TestF Unit
inheritedProvenanceSuite = suite "Inherited property provenance paths" do
  for_
    [ { writable: true, visible: false, expected: 1 }
    , { writable: true, visible: true, expected: 0 }
    , { writable: false, visible: false, expected: 0 }
    ]
    \{ writable, visible, expected } ->
      test ("Checks diamond-inherited authority (writable: " <> show writable <> ", visible path: " <> show visible <> ")") do
        let
          model = "model://example.org#InheritedProvenance"
          source = "domain " <> model <> "\n"
            <> "  case Target\n"
            <> "    thing Items\n"
            <> "      property Name (String)\n"
            <> "    user Receiver\n"
            <> "      perspective on Items\n"
            <> "        props (Name) verbs (Consult)\n"
            <> (if visible then "      perspective on extern >> binder " <> model <> "$Base$Reference >> context >> Reference\n        all roleverbs\n" else "")
            <> "  case Base\n"
            <> "    context Reference filledBy Target\n"
            <> "    user Writer\n"
            <> "      perspective on Reference >> binding >> context >> Items\n"
            <> "        props (Name) verbs ("
            <> (if writable then "SetPropertyValue" else "Consult")
            <> ")\n"
            <> "  case Left\n"
            <> "    user Writer\n"
            <> "      aspect "
            <> model
            <> "$Base$Writer\n"
            <> "  case Right\n"
            <> "    user Writer\n"
            <> "      aspect "
            <> model
            <> "$Base$Writer\n"
            <> "  case Derived\n"
            <> "    aspect context "
            <> model
            <> "$Base$Reference\n"
            <> "    user Tester\n"
            <> "      aspect "
            <> model
            <> "$Left$Writer\n"
            <> "      aspect "
            <> model
            <> "$Right$Writer\n"
        parsed <- runIndentParser source ARC.domain
        case parsed of
          Left err -> assert (show err) false
          Right root -> do
            Tuple result state <- runPhaseTwo' (traverseDomain root)
            case result of
              Left err -> assert (show err) false
              Right (DomeinFile df) -> do
                compiled <- runP $ phaseThree df state.postponedStateQualifiedParts Nil
                case compiled of
                  Left err -> assert (show err) false
                  Right (Tuple corrected queries) -> do
                    EnumeratedRole tester <- ensureERole (model <> "$Derived$Tester") corrected
                    assert "The remote-object perspective is not materialised on Tester" (length tester.perspectives == 0)
                    Tuple checked _ <- runP $ withDomeinFile model (DomeinFile corrected) $
                      runPhaseTwo_'
                        ( do
                            void $ lift $ modify \s -> s { invertedQueries = queries }
                            propertyProvenanceWarnings
                        )
                        corrected
                        empty
                        empty
                        Nil
                    case checked of
                      Left err -> assert (show err) false
                      Right warnings -> do
                        let
                          relevant = filter
                            ( case _ of
                                PropertyProvenanceUnverifiable author _ _ _ _ -> author == ENR (EnumeratedRoleType (model <> "$Derived$Tester"))
                                _ -> false
                            )
                            warnings
                        assert ("Expected " <> show expected <> " inherited provenance warnings, got " <> show relevant) (length relevant == expected)
                        for_ relevant \warning -> case warning of
                          PropertyProvenanceUnverifiable _ _ properties role receivers -> do
                            assert "Warning identifies the private reference" (role == EnumeratedRoleType (model <> "$Base$Reference"))
                            assert "Warning identifies the native receiver" (elemIndex (ENR (EnumeratedRoleType (model <> "$Target$Receiver"))) receivers /= Nothing)
                            assert "Warning identifies and renders the affected property" $
                              properties == [ EnumeratedPropertyType (model <> "$Target$Items$Name") ]
                                && contains (Pattern (model <> "$Target$Items$Name")) (show warning)
                          _ -> assert "Expected a provenance warning" false

columnWeightsSuite :: Free TestF Unit
columnWeightsSuite = suite "Table column weights" do
  for_ [ Tuple "String" false, Tuple "Number" false, Tuple "Boolean" false, Tuple "DateTime" false, Tuple "Number" true ] \(Tuple propertyRange withLines) ->
    test ("Column weights for " <> propertyRange <> " properties (line constraint: " <> show withLines <> ")") do
      let
        model = "model://example.org#ColumnWeights"
        source = "domain " <> model <> "\n"
          <> "  thing Items (relational)\n"
          <> "    property Value ("
          <> propertyRange
          <> ")\n"
          <> "  user Viewer\n"
          <> "    perspective on Items\n"
          <> "      props (Value) verbs (Consult)\n"
          <> "    screen\n"
          <> "      row\n"
          <> "        table Items\n"
          <> "          nocolumntitles\n"
          <> "          fields\n"
          <> "            Value\n"
          <> "              columnWeight = 3\n"
          <> (if withLines then "              minLines = 2\n" else "")
      parsed <- runIndentParser source ARC.domain
      case parsed of
        Left err -> assert (show err) false
        Right root -> do
          Tuple result state <- runPhaseTwo' (traverseDomain root)
          case result of
            Left err -> assert (show err) false
            Right (DomeinFile df) -> do
              compiled <- runP $ phaseThree df state.postponedStateQualifiedParts Nil
              case compiled of
                Left err -> assert (show err) false
                Right (Tuple corrected _) -> do
                  Tuple screenResult screenState <- runP $
                    runPhaseTwo_' (handleScreens state.screens) corrected empty empty Nil
                  case screenResult of
                    Left [ FieldConstraintRequiresStringRange _ _ _ ] ->
                      assert "Only the Number property with minLines must be rejected" withLines
                    Left err -> assert (show err) false
                    Right _ | withLines -> assert "Line constraints on Number must still be rejected" false
                    Right _ -> case head (fromFoldable $ EM.values screenState.dfr.screens) of
                      Just (ScreenDefinition { rows: Just [ RowElementD (RowDef [ TableElementD table@(TableDef { widgetCommonFields: { fieldConstraints: Just [ constraint ], noColumnTitles } }) ]) ] }) -> do
                        assert "The compiled weight must be retained" (constraint.columnWeight == Just 3)
                        assert "The compiled table hides column titles" (noColumnTitles == Just true)
                        case JSON.readJSON (JSON.writeJSON table) of
                          Right decoded -> assert "Column title suppression survives serialization" (decoded == table)
                          Left err -> assert (show err) false
                        let legacy = Record.delete (Proxy :: Proxy "columnWeight") constraint
                        case (JSON.readJSON (JSON.writeJSON legacy) :: Either MultipleErrors FieldConstraintDef) of
                          Right decoded -> assert "Older field constraints must decode without a weight" (decoded.columnWeight == Nothing)
                          Left err -> assert (show err) false
                        case (JSON.readJSON (JSON.writeJSON constraint) :: Either MultipleErrors FieldConstraintDef) of
                          Right decoded -> assert "Weights survive serialization" (decoded == constraint)
                          Left err -> assert (show err) false
                      _ -> assert "Expected a compiled table with a column weight" false

theSuite :: Free TestF Unit
theSuite = suite "Perspectives.Parsing.Arc.PhaseThree" do
  privatePerspectiveFilterSuite
  completeTypeNormalisationSuite
  recursiveFillerComparisonSuite
  inheritedScreenPropertiesSuite
  columnWeightsSuite
  inheritedProvenanceSuite
  provenanceEvidenceSuite

  test "Testing qualifyActionRoles." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Role (mandatory) filledBy YetAnotherRole\n  thing AnotherRole = Role >> binding\n  thing YetAnotherRole (mandatory)\n  user SomeUser\n    perspective on AnotherRole\n      all roleverbs" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr)) -> do
              (runP $ phaseThree dr state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left e) -> assert (show e) false
                  (Right (Tuple dr' _)) -> do
                    -- logShow dr'
                    ensureCRole "model://example.org#MyTestDomain$AnotherRole" dr' >>= exists
                    ensureERole "model://example.org#MyTestDomain$SomeUser" dr'
                      >>= \(EnumeratedRole { perspectives }) ->
                        case head perspectives of
                          Nothing -> assert "The perspective on AnotherRole should be present." false
                          Just perspective ->
                            objectOfPerspective perspective >>= \calculation ->
                              liftAff $ assert
                                ("Unexpected role calculation range: " <> show (range calculation))
                                (range calculation == (RDOM (SUM [ UET (RoleInContext { context: ContextType "model://example.org#MyTestDomain", role: EnumeratedRoleType "model://example.org#MyTestDomain$YetAnotherRole" }) ])))

  test "Testing qualifyActionRoles: External." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  user Driver\n    perspective on External\n      all roleverbs" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left e) -> assert (show e) false
                  (Right (Tuple correctedDFR _)) -> do
                    -- logShow correctedDFR
                    ensureERole "model://example.org#MyTestDomain$Driver" correctedDFR
                      >>= ensurePerspectiveOn "model://example.org#MyTestDomain$External"
                      >>=
                        exists

  test "Testing qualifyActionRoles: ContextHasNoRole." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  user Gast (mandatory)\n    perspective on SomeRole\n      all roleverbs\n" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left [ (ContextHasNoRole _ _ _ _) ]) -> assert "" true
                  otherwise -> do
                    logShow otherwise
                    assert "Expected the 'ContextHasNoRole' error" false

  test "Testing qualifyBindings: correct reference." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Binder (mandatory) filledBy Bound\n  thing Bound (mandatory)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left e) -> assert (show e) false
                  (Right (Tuple correctedDFR@{ enumeratedRoles } _)) -> do
                    -- logShow correctedDFR
                    case lookup "model://example.org#MyTestDomain$Binder" enumeratedRoles of
                      Nothing -> assert "The model should have role 'model://example.org#MyTestDomain$Binder'." false
                      (Just (EnumeratedRole { binding })) -> assert
                        ("The binding of 'model://example.org#MyTestDomain$Binder' should be 'model://example.org#MyTestDomain$Bound', got " <> show binding)
                        (binding == (Just $ SUM [ UET (RoleInContext { context: (ContextType "model://example.org#MyTestDomain"), role: (EnumeratedRoleType "model://example.org#MyTestDomain$Bound") }) ]))

  test "Testing qualifyBindings: qualified reference." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Binder (mandatory) filledBy model://example.org#MyTestDomain$Bound\n  thing Bound (mandatory)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left e) -> assert (show e) false
                  (Right (Tuple correctedDFR@{ enumeratedRoles } _)) -> do
                    -- logShow correctedDFR
                    case lookup "model://example.org#MyTestDomain$Binder" enumeratedRoles of
                      Nothing -> assert "The model should have role 'model://example.org#MyTestDomain$Binder'." false
                      (Just (EnumeratedRole { binding })) -> assert
                        ("The binding of 'model://example.org#MyTestDomain$Binder' should be 'model://example.org#MyTestDomain$Bound', got " <> show binding)
                        (binding == (Just $ SUM [ UET (RoleInContext { context: (ContextType "model://example.org#MyTestDomain"), role: (EnumeratedRoleType "model://example.org#MyTestDomain$Bound") }) ]))

  test "Testing qualifyBindings: prefixed reference." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  use my for model://example.org#MyTestDomain\n  thing Binder (mandatory) filledBy my:Bound\n  thing Bound (mandatory)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left e) -> assert (show e) false
                  (Right (Tuple correctedDFR@{ enumeratedRoles } _)) -> do
                    -- logShow correctedDFR
                    case lookup "model://example.org#MyTestDomain$Binder" enumeratedRoles of
                      Nothing -> assert "The model should have role 'model://example.org#MyTestDomain$Binder'." false
                      (Just (EnumeratedRole { binding })) -> assert
                        ("The binding of 'model://example.org#MyTestDomain$Binder' should be 'model://example.org#MyTestDomain$Bound', got " <> show binding)
                        (binding == (Just $ SUM [ UET (RoleInContext { context: (ContextType "model://example.org#MyTestDomain"), role: (EnumeratedRoleType "model://example.org#MyTestDomain$Bound") }) ]))

  test "Testing qualifyBindings: missing reference." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Binder (mandatory) filledBy Bount\n  thing Bound (mandatory)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left [ (NotWellFormedName _ _ _) ]) -> assert "" true
                  otherwise -> do
                    assert ("Expected an unresolved binding error, got " <> show otherwise) false

  test "Testing qualifyBindings: two candidates for binding." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Binder (mandatory) filledBy Bound\n  thing Bound (mandatory)\n  case Nested\n    thing Bound (mandatory)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                -- logShow x'
                case _ of
                  (Left [ e@(NotUniquelyIdentifyingPropertyType _ _ _ _) ]) -> do
                    -- logShow e
                    assert "" true
                  otherwise -> do
                    assert ("Expected an ambiguous binding error, got " <> show otherwise) false

  test "Testing qualifyPropertyReferences: correct reference." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Feest (mandatory)\n    property Datum (mandatory, DateTime)\n    view ViewOpFeest (Datum)\n" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              (runP $ phaseThree dr' state.postponedStateQualifiedParts Nil) >>=
                case _ of
                  (Left e) -> assert (show e) false
                  (Right (Tuple correctedDFR@{ views } _)) -> do
                    -- logShow correctedDFR
                    case lookup "model://example.org#MyTestDomain$Feest$ViewOpFeest" views of
                      Nothing -> assert "There should be a View 'model://example.org#MyTestDomain$Feest$ViewOpFeest'" false
                      (Just (View { propertyReferences })) -> case head (filter (\pref -> propertytype2string pref == "model://example.org#MyTestDomain$Feest$Datum") propertyReferences) of
                        (Just (ENP (EnumeratedPropertyType "model://example.org#MyTestDomain$Feest$Datum"))) -> assert "" true
                        otherwise -> assert "There should be a Property 'model://example.org#MyTestDomain$Feest$Datum' in ViewOpFeest" false
                    ensureEnumeratedProperty "model://example.org#MyTestDomain$Feest$Datum" correctedDFR >>=
                      enumeratedPropertyIsFunctional true

  test "Testing qualifyPropertyReferences: incorrect reference." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Feest (mandatory)\n    property Datum (mandatory, DateTime)\n    view ViewOpFeest (Datu)\n" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                (Left [ (UnknownProperty _ _ _ _) ]) -> assert "" true
                otherwise -> assert "The view refers to a non-existing property 'Datu' and that should be detected." false

  -- test "Testing qualifyPropertyReferences: reference to property on binding." do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Feest (mandatory) filledBy FeestVoorbereiding\n    view ViewOpFeest (Datum)\n  thing FeestVoorbereiding (mandatory)\n    property Datum (mandatory, DateTime)\n" ARC.domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE { id })) -> do
  --       -- logShow ctxt
  --       runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
  --         case r of
  --           (Left e) -> assert (show e) false
  --           (Right (DomeinFile dr')) -> do
  --             -- logShow dr'
  --             x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
  --             case x' of
  --               (Left e) -> assert (show e) false
  --               Right (Tuple correctedDFR@{ views } _) -> do
  --                 -- logShow correctedDFR
  --                 -- Get the references from the view
  --                 case lookup "model://example.org#MyTestDomain$Feest$ViewOpFeest" views of
  --                   Nothing -> assert "There should be a View 'model://example.org#MyTestDomain$Feest$ViewOpFeest'" false
  --                   (Just (View { propertyReferences })) -> case elemIndex (ENP $ EnumeratedPropertyType "Datum") propertyReferences of
  --                     Nothing -> assert "There should be an unqualified PropertyType 'Datum' in 'model://example.org#MyTestDomain$Feest$ViewOpFeest'" true
  --                     (Just pr) -> do
  --                       candidates <- runP $ withDomeinFile "model://example.org#MyTestDomain" (DomeinFile correctedDFR) ((lookForUnqualifiedPropertyType_ "Datum") (ENR $ EnumeratedRoleType "model://example.org#MyTestDomain$Feest"))
  --                       case head candidates of
  --                         Nothing -> assert "We should be able to find the qualified version of 'Datum'" false
  --                         (Just (ENP (EnumeratedPropertyType "model://example.org#MyTestDomain$FeestVoorbereiding$Datum"))) | length candidates == 1 -> assert "" true
  --                         otherwise -> assert "There is only one property with local name 'Datum' defined but we've found more?!" false
  --                       xx <- runP $ withDomeinFile "model://example.org#MyTestDomain" (DomeinFile correctedDFR) (allProperties (ST (EnumeratedRoleType "model://example.org#MyTestDomain$Feest")))
  --                       case head xx of
  --                         Nothing -> assert "geen properties" false
  --                         (Just p) | length xx == 1 -> assert "The properties of 'model://example.org#MyTestDomain$Feest' should include 'model://example.org#MyTestDomain$FeestVoorbereiding$Datum'" (p == ENP (EnumeratedPropertyType "model://example.org#MyTestDomain$FeestVoorbereiding$Datum"))
  --                         otherwise -> assert "There is only one property defined for 'Feest'" false

  --                 case lookup "model://example.org#MyTestDomain$Feest$ViewOpFeest" views of
  --                   Nothing -> assert "There should be a View 'model://example.org#MyTestDomain$Feest$ViewOpFeest'" false
  --                   (Just (View { propertyReferences })) -> case head (filter (\pref -> propertytype2string pref == "model://example.org#MyTestDomain$FeestVoorbereiding$Datum") propertyReferences) of
  --                     (Just (ENP (EnumeratedPropertyType "model://example.org#MyTestDomain$FeestVoorbereiding$Datum"))) -> assert "" true
  --                     otherwise -> assert "There should be a Property 'model://example.org#MyTestDomain$FeestVoorbereiding$Datum' in ViewOpFeest" false

  test "Testing qualifyViewReferences: reference to View on Action." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Feest (mandatory) filledBy FeestVoorbereiding\n    property BigParty = NrOfGuests > 10\n    property NrOfGuests (mandatory, Number)\n    view ViewOpFeest (Datum, BigParty)\n  thing FeestVoorbereiding (mandatory)\n    property Datum (mandatory, DateTime)\n  user Guest (mandatory)\n    perspective on Feest\n      view ViewOpFeest verbs (Consult)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                (Left e) -> assert (show e) false
                Right (Tuple dfr _) ->
                  ensureERole "model://example.org#MyTestDomain$Guest" dfr
                    >>= ensurePerspectiveOn "model://example.org#MyTestDomain$Feest"
                    >>= ensurePropertyVerbsInState (SubjectState $ StateIdentifier "model://example.org#MyTestDomain$Guest")
                    >>=
                      Universal `haveVerbs` [ Consult ]

  test "Testing qualifyPropertyReferences: reference to a Calculated Property." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  thing Feest (mandatory) filledBy FeestVoorbereiding\n    property NrOfGuests (mandatory, Number)\n    property BigParty = NrOfGuests > 10\n    view ViewOpFeest (Datum, BigParty)\n  thing FeestVoorbereiding (mandatory)\n    property Datum (mandatory, DateTime)\n  user Guest (mandatory)\n    perspective on Feest\n      view ViewOpFeest verbs (Consult)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (addAllExternalFunctions *> traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                (Left e) -> assert (show e) false
                Right (Tuple correctedDFR@{ views } _) -> do
                  -- logShow correctedDFR
                  -- get the action
                  case lookup "model://example.org#MyTestDomain$Feest$ViewOpFeest" views of
                    Nothing -> assert "There should be a View 'model://example.org#MyTestDomain$Feest$ViewOpFeest'." false
                    (Just (View { propertyReferences })) -> case elemIndex (CP (CalculatedPropertyType "model://example.org#MyTestDomain$Feest$BigParty")) propertyReferences of
                      Nothing -> assert "There should be a CalculatedProperty 'BigParty' in the View 'ViewOpFeest'" false
                      otherwise -> assert "" true

  test "A Context with a Computed Role." do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#MyTestDomain\n  use cdb for model://perspectives.domains#Couchdb\n  thing MyRole = callExternal cdb:RoleInstances( \"model://example.org#MyTestDomain$SubContext$Modellen\" ) returns model://example.org#MyTestDomain$SubContext$Modellen\n  case SubContext\n    thing Modellen (mandatory)\n" ARC.domain
    case r of
      (Left e) -> assert ("Parser error: " <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (addAllExternalFunctions *> traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                (Left e) -> assert ("PhaseThree error:" <> show e) false
                (Right (Tuple correctedDFR@{ calculatedRoles } _)) -> do
                  -- logShow correctedDFR
                  case lookup "model://example.org#MyTestDomain$MyRole" calculatedRoles of
                    Nothing -> assert "There should be a role 'MyRole'" false
                    Just (CalculatedRole { calculation }) ->
                      case calculation of
                        Q c -> do
                          assert ("Unexpected calculation range: " <> show (range c))
                            (range c == (RDOM (ST $ RoleInContext { context: (ContextType "model://example.org#MyTestDomain$SubContext"), role: (EnumeratedRoleType "model://example.org#MyTestDomain$SubContext$Modellen") })))
                          assert "The queryfunction of the calculation should be '(ExternalCoreRoleGetter model://perspectives.domains#Couchdb$RoleInstances)'"
                            case queryFunction c of
                              (ExternalCoreRoleGetter "model://perspectives.domains#Couchdb$RoleInstances") -> true
                              otherwise -> false
                        otherwise -> assert "calculation is not compiled" false

  test "Perspective in state" do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#Test\n  user Gast (mandatory)\n    property Voornaam (mandatory, String)\n    view AnotherView (Voornaam)\n    perspective on Party\n      in state model://example.org#Test$Party$LateParty\n        view ViewOnParty verbs (Consult)\n  thing Party (mandatory)\n    state LateParty = Datum > '2019-11-04'\n      perspective of Gast\n        view ViewOnParty verbs (Consult)\n    property Naam (mandatory, String)\n    property Datum (mandatory, DateTime)\n    view ViewOnParty (Naam)\n    view AnotherView (Datum)" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (addAllExternalFunctions *> traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                (Left e) -> assert (show e) false
                (Right (Tuple correctedDFR _)) -> do
                  -- logShow correctedDFR
                  ensureERole "model://example.org#Test$Gast" correctedDFR
                    >>= ensurePerspectiveOn "model://example.org#Test$Party"
                    >>= ensurePropertyVerbsInState (ObjectState $ StateIdentifier "model://example.org#Test$Party$LateParty")
                    >>=
                      exists

  test "Automatic effect on entry (two assignments)" do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop2 (mandatory, Number)\n    perspective on Gast\n      props (Prop2) verbs (SetPropertyValue, DeleteProperty)\n  thing Party (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do for Gast\n          Prop2 = 10 for context >> Gast\n" ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                Left e -> assert ("PhaseThree error:" <> show e) false
                Right (Tuple correctedDFR _) -> do
                  -- logShow correctedDFR
                  ensureEnumeratedProperty "model://example.org#Test$Party$Prop1" correctedDFR >>=
                    enumeratedPropertyIsFunctional true
                  ensureState "model://example.org#Test$Party$SomeState" correctedDFR
                    >>= stateQuery
                    >>= ensureDescription
                    >>=
                      \qfd -> do
                        case queryFunction qfd of
                          (BinaryCombinator GreaterThanF) -> pure unit
                          _ -> failure "The condition should have operator '>'"

  test "Automatic effect on entry (delete property)" do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop2 (mandatory, Number)\n    perspective on Gast\n      props (Prop2) verbs (SetPropertyValue, DeleteProperty)\n  thing Party (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do for Gast\n          delete property Prop2 from context >> Gast\n" ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                Left e -> assert ("PhaseThree error:" <> show e) false
                Right (Tuple correctedDFR _) -> do
                  -- logShow correctedDFR
                  ensureEnumeratedProperty "model://example.org#Test$Party$Prop1" correctedDFR >>=
                    enumeratedPropertyIsFunctional true
                  ensureState "model://example.org#Test$Party$SomeState" correctedDFR
                    >>= stateQuery
                    >>= ensureDescription
                    >>=
                      \qfd -> do
                        case queryFunction qfd of
                          (BinaryCombinator GreaterThanF) -> pure unit
                          _ -> failure "The condition should have operator '>'"

  test "Automatic effect on entry (use of object state)" do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop2 (mandatory, Number)\n    perspective on Party\n      props (Prop1) verbs (SetPropertyValue)\n      on entry of object state SomeState\n        do\n          Prop1 = 10\n  thing Party (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10" ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                Left e -> assert ("PhaseThree error:" <> show e) false
                Right (Tuple correctedDFR _) -> do
                  -- logShow correctedDFR
                  ensureEnumeratedProperty "model://example.org#Test$Party$Prop1" correctedDFR >>=
                    enumeratedPropertyIsFunctional true
                  ensureState "model://example.org#Test$Party$SomeState" correctedDFR
                    >>= stateQuery
                    >>= ensureDescription
                    >>=
                      \qfd -> do
                        -- logShow qfd
                        case queryFunction qfd of
                          (BinaryCombinator GreaterThanF) -> pure unit
                          _ -> failure "The condition should have operator '>'"

  test "Bot Action with move" do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry \n        do for Gast\n          move context >> C1 >> binding >> context >> Employee to context >> C2 >> binding >> context\n  context C1 filledBy Company\n  context C2 filledBy Company\n  party Company\n    user Employee\n" ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                Left e -> assert ("PhaseThree error:" <> show e) false
                Right (Tuple correctedDFR _) -> do
                  ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
                    >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
                    >>= pure <<< effectOfAction
                    >>= case _ of
                      action -> case findQueryFunction QF.Move action of
                        Just (BQD _ _ rle cte _ _ _) -> do
                          assert ("The moved role query should select Company.Employee: " <> show rle)
                            ( case findQueryFunction (QF.RolGetter $ ENR $ EnumeratedRoleType "model://example.org#Test$Company$Employee") rle of
                                Just _ -> true
                                Nothing -> false
                            )
                          assert ("The destination context should be selected through C2: " <> show cte)
                            ( case findQueryFunction (QF.RolGetter $ ENR $ EnumeratedRoleType "model://example.org#Test$C2") cte of
                                Just _ -> true
                                Nothing -> false
                            )
                        Just unexpected -> assert ("The move query should be binary, got " <> show unexpected) false
                        Nothing -> assert ("The action should contain a move query, got " <> show action) false

  test "Bot Action with move to current context" do
    (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser "domain model://example.org#Test\n  party Company\n    user Employee\n    user Gast (mandatory)\n      property Prop1 (mandatory, Number)\n      state SomeState = Prop1 > 10\n        on entry\n          do\n            move context >> Employee\n" ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r state) ->
          case r of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x' <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x' of
                Left e -> assert ("PhaseThree error:" <> show e) false
                Right (Tuple correctedDFR _) ->
                  ensureState "model://example.org#Test$Company$Gast$SomeState" correctedDFR
                    >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Company$Gast"))
                    >>= pure <<< effectOfAction
                    >>=
                      ( case _ of
                          action -> case findQueryFunction QF.Move action of
                            Just (BQD _ _ rle cte _ _ _) -> do
                              assert ("The moved role query should select Company.Employee: " <> show rle)
                                ( case findQueryFunction (QF.RolGetter $ ENR $ EnumeratedRoleType "model://example.org#Test$Company$Employee") rle of
                                    Just _ -> true
                                    Nothing -> false
                                )
                              assert ("Unexpected destination context: " <> show cte)
                                ( case cte of
                                    SQD _ (DataTypeGetter ContextF) (CDOM (UET (ContextType "model://example.org#Test$Company"))) _ _ -> true
                                    otherwise -> false
                                )
                            Just unexpected -> assert ("Unexpected move query: " <> show unexpected) false
                            Nothing -> assert ("The action should contain a move query, got " <> show action) false
                          otherwise -> assert "Side effect expected" false
                      )

  domainTest "Move a role from another context into the current context"
    "domain model://example.org#Test\n  context C1 filledBy Company\n  context C2 filledBy Company\n  party Company\n    user Employee\n    user Gast (mandatory)\n      property Prop1 (mandatory, Number)\n      state SomeState = Prop1 > 10\n        on entry\n          do\n            move context >> extern >> binder C1 >> context >> C2 >> binding >> context >> Employee\n"
    \correctedDFR ->
      ensureState "model://example.org#Test$Company$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Company$Gast"))
        >>= pure <<< effectOfAction
        >>= \action ->
          case findQueryFunction QF.Move action of
            Just (BQD _ _ source destination _ _ _) -> do
              assert "The source must select Employee from C2"
                ( case findQueryFunction (RolGetter $ ENR $ EnumeratedRoleType "model://example.org#Test$C2") source of
                    Just _ -> case findQueryFunction (RolGetter $ ENR $ EnumeratedRoleType "model://example.org#Test$Company$Employee") source of
                      Just _ -> true
                      Nothing -> false
                    Nothing -> false
                )
              assert ("Unexpected implicit destination: " <> show destination)
                ( case destination of
                    SQD _ (DataTypeGetter ContextF) (CDOM (UET (ContextType "model://example.org#Test$Company"))) _ _ -> true
                    otherwise -> false
                )
            Just unexpected -> assert ("Unexpected move query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a move query, got " <> show action) false

  domainTest "Bot Action with bind"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    perspective on EreGast\n      all roleverbs\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to EreGast\n  user EreGast filledBy Gast"
    \correctedDFR ->
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= \action ->
          case findQueryFunction (Bind $ EnumeratedRoleType "model://example.org#Test$EreGast") action of
            Just (BQD _ _ bndg _ _ _ _) -> assert ("Unexpected binding for bind action: " <> show bndg)
              (range bndg == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test", role: EnumeratedRoleType "model://example.org#Test$Gast" })))
            Just unexpected -> assert ("Unexpected bind query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a bind query, got " <> show action) false

  expectError "Binding step on an external role"
    "domain model://example.org#Test\n  context C1 filledBy Company\n  thing Wrong = C1 >> binding >> binding\n  party Company\n    user Employee\n"
    case _ of
      (Left (FillerOfExternalRole _ _)) -> assert "ok" true
      otherwise -> assert ("Expected the error FillerOfExternalRole, got " <> show otherwise) false

  expectError "Delete context through a calculated context role requires DeleteContext"
    "domain model://example.org#Test\n  context C1 filledBy Company\n  context MyCompanies = C1 >> binding\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    perspective on MyCompanies\n      only (RemoveContext)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          delete context bound to MyCompanies\n  party Company\n    user Employee\n"
    case _ of
      (Left (UnauthorizedForRole _ _ _ _ _ _)) -> assert "ok" true
      otherwise -> assert ("Expected the error UnauthorizedForRole, got " <> show otherwise) false

  domainTest "Delete context through a calculated context role"
    "domain model://example.org#Test\n  context C1 filledBy Company\n  context MyCompanies = C1 >> binding\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    perspective on MyCompanies\n      only (DeleteContext)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          delete context bound to MyCompanies\n  party Company\n    user Employee\n"
    \correctedDFR ->
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= \action ->
          case findQueryFunction (QF.DeleteContext $ CR $ CalculatedRoleType "model://example.org#Test$MyCompanies") action of
            Just _ -> assert "ok" true
            Nothing -> assert ("The action should contain a delete context query, got " <> show action) false

  expectError "Bind to role without non-matching possible bindings"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    perspective on EreGast\n      all roleverbs\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to EreGast\n  user Organisator\n    property Prop2\n  user EreGast filledBy Organisator\n"
    case _ of
      (Left (RoleDoesNotBind _ _ _ _)) -> assert "ok" true
      otherwise -> do
        logShow otherwise
        assert ("Expected the error RoleDoesNotBind, got " <> show otherwise) false

  expectError "Bind: binding not a role"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast >> Prop1 to EreGast\n  user EreGast\n"
    case _ of
      (Left (NotARoleDomain _ _ _)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error NotARoleDomain, got " <> show otherwise) false

  expectError "Bind: roletype not in context"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to AnotherRole\n  user EreGast\n"
    case _ of
      (Left (ContextHasNoRole _ _ _ _)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error ContextHasNoRole, got " <> show otherwise) false

  domainTest "On entry with bind in an explicit context"
    "domain model://example.org#Test\n  case Party\n    user Gast (mandatory)\n      property Prop1 (mandatory, Number)\n      perspective on EreGast\n        all roleverbs\n      state SomeState = Prop1 > 10\n        on entry\n          do\n            bind context >> Gast to EreGast in context\n    user EreGast filledBy Gast\n"
    \correctedDFR ->
      ensureState "model://example.org#Test$Party$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Party$Gast"))
        >>= pure <<< effectOfAction
        >>= \action ->
          case findQueryFunction (Bind $ EnumeratedRoleType "model://example.org#Test$Party$EreGast") action of
            Just (BQD _ _ bndg cte _ _ _) -> do
              assert ("Unexpected binding source: " <> show bndg)
                (range bndg == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test$Party", role: EnumeratedRoleType "model://example.org#Test$Party$Gast" })))
              assert ("Unexpected explicit context: " <> show cte)
                ( case cte of
                    SQD _ (DataTypeGetter ContextF) (CDOM (UET (ContextType "model://example.org#Test$Party"))) _ _ -> true
                    otherwise -> false
                )
            Just unexpected -> assert ("Unexpected bind query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a bind query, got " <> show action) false

  domainTest "On entry with bind in another context"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    perspective on AParty >> binding >> context >> EreGast\n      all roleverbs\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to EreGast in context >> AParty >> binding >> context\n  context AParty filledBy Party\n  case Party\n    user EreGast filledBy Gast\n"
    \correctedDFR ->
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= \action ->
          case findQueryFunction (Bind $ EnumeratedRoleType "model://example.org#Test$Party$EreGast") action of
            Just (BQD _ _ filler destination _ _ _) -> do
              assert ("Unexpected cross-context filler: " <> show filler)
                (range filler == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test", role: EnumeratedRoleType "model://example.org#Test$Gast" })))
              assert ("Unexpected cross-context destination: " <> show destination)
                (range destination == CDOM (SUM [ UET (ContextType "model://example.org#Test$Party") ]))
              assert "The destination must navigate through AParty"
                ( case findQueryFunction (RolGetter $ ENR $ EnumeratedRoleType "model://example.org#Test$AParty") destination of
                    Just _ -> true
                    Nothing -> false
                )
              assert "The destination must follow AParty's filler"
                ( case findQueryFunction (DataTypeGetter FillerF) destination of
                    Just _ -> true
                    Nothing -> false
                )
            Just unexpected -> assert ("Unexpected cross-context bind query: " <> show unexpected) false
            Nothing -> assert ("The action should bind Party.EreGast, got " <> show action) false

  expectError "Bind: in-clause does not select a context"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to EreGast in context >> AParty >> binding\n  context AParty filledBy Party\n  case Party\n    user EreGast filledBy Gast\n"
    case _ of
      (Left (NotAContextDomain _ _ _ _)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error NotAContextDomain, got " <> show otherwise) false

  expectError "Bind: in-clause does selects non-functional context"
    "domain model://example.org#Test\n  user Gast (relational)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to EreGast in context >> AParty >> binding >> context\n  context AParty (mandatory, relational) filledBy Party\n  case Party\n    user EreGast filledBy Gast\n"
    case _ of
      (Left (NotFunctional _ _ _)) -> assert "ok" true
      otherwise -> do
        logShow otherwise
        assert ("Expected the error NotFunctional, got " <> show otherwise) false

  expectError "Bind: bind to calculated role"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do \n          bind context >> Gast to Organiser in context >> AParty >> binding >> context\n  context AParty filledBy Party\n  case Party\n    user EreGast filledBy Gast\n    user Organiser = EreGast\n"
    case _ of
      (Left (CannotCreateCalculatedRole _ _ _)) -> assert "ok" true
      otherwise -> do
        assert ("Expected the error CannotCreateCalculatedRole, got " <> show otherwise) false

  expectError "Bind: bind non-functional to functional role"
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on EreGast\n      all roleverbs\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind context >> Gast to EreGast\n    property Prop1 (mandatory, Number)\n  user EreGast (mandatory) filledBy Gast\n"
    case _ of
      (Left (NotFunctional _ _ _)) -> assert "ok" true
      -- (Left (CannotCreateCalculatedRole _ _ _)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error NotFunctional, got " <> show otherwise) false

  domainTest "Bot Action with bind_"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    perspective on EreGast\n      all roleverbs\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind_ context >> Gast to context >> EreGast\n  user EreGast (mandatory) filledBy Gast\n"
    \correctedDFR -> do
      -- logShow correctedDFR
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= \action ->
          case findQueryFunction Bind_ action of
            Just (BQD _ _ bndg binder _ _ _) -> do
              assert ("Unexpected bind_ source: " <> show bndg)
                (range bndg == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test", role: EnumeratedRoleType "model://example.org#Test$Gast" })))
              assert ("Unexpected bind_ target: " <> show binder)
                (range binder == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test", role: EnumeratedRoleType "model://example.org#Test$EreGast" })))
            Just unexpected -> assert ("Unexpected bind_ query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a bind_ query, got " <> show action) false

  expectError "Bind_: bind non-functional to functional role"
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    property Prop1 (mandatory, Number)\n    perspective on EreGast\n      all roleverbs\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          bind_ context >> Gast to context >> EreGast\n  user EreGast (mandatory) filledBy Gast\n"
    case _ of
      (Left (NotFunctional _ _ _)) -> assert "ok" true
      -- (Left (CannotCreateCalculatedRole _ _ _)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error NotFunctional, got " <> show otherwise) false

  -- domainTest "Bot Action with unqualified unbind"
  --   "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          unbind Gast\n  user EreGast (mandatory) filledBy Gast\n"
  --   \correctedDFR -> do
  --     -- logShow correctedDFR
  --     ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
  --       >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
  --       >>= pure <<< effectOfAction
  --       >>=
  --         case _ of
  --           (UQD _ qf bndg _ _ _) -> do
  --             assert "The queryfunction should be unbind"
  --               ( case qf of
  --                   Unbind Nothing -> true
  --                   otherwise -> false
  --               )
  --             case bndg of
  --               (SQD _ (RolGetter (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))) _ _ _) ->
  --                 assert "The binding should be a rolgetter for Gast" true
  --               otherwise -> assert "The binding should be a rolgetter" false
  --           otherwise -> assert "Side effect expected" false

  -- domainTest "Bot Action with qualified unbind"
  --   "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          unbind Gast from EreGast\n  user EreGast (mandatory) filledBy Gast\n"
  --   \correctedDFR -> do
  --     ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
  --       >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
  --       >>= pure <<< effectOfAction
  --       >>=
  --         case _ of
  --           (UQD _ qf bndg _ _ _) -> do
  --             assert "The queryfunction should be unbind"
  --               ( case qf of
  --                   Unbind (Just (EnumeratedRoleType "model://example.org#Test$EreGast")) -> true
  --                   otherwise -> false
  --               )
  --             case bndg of
  --               (SQD _ (RolGetter (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))) _ _ _) ->
  --                 assert "The binding should be a rolgetter for Gast" true
  --               otherwise -> assert "The binding should be a rolgetter" false
  --           otherwise -> assert "Side effect expected" false

  -- expectError "Unbind: non-existing binder"
  --   "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          unbind Gast from AnotherRole\n  user EreGast (mandatory) filledBy Gast\n"
  --   case _ of
  --     (Left (UnknownRole _ _)) -> assert "ok" true
  --     -- (Left (CannotCreateCalculatedRole _ _ _)) -> assert "ok" true
  --     otherwise -> do
  --       -- logShow otherwise
  --       assert ("Expected the error UnknownRole, got " <> show otherwise) false

  -- expectError "Unbind: binder does not bind"
  --   "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          unbind Gast from EreGast\n  user EreGast (mandatory) filledBy Organisator\n  user Organisator\n    property Prop2\n"
  --   case _ of
  --     (Left (LocalRoleDoesNotBind _ _ _ _)) -> assert "ok" true
  --     otherwise -> do
  --       -- logShow otherwise
  --       assert ("Expected the error LocalRoleDoesNotBind, got " <> show otherwise) false

  domainTest "Bot Action with delete role"
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on Gast\n      all roleverbs\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          delete role Gast\n"
    \correctedDFR -> do
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= case _ of
          action -> case findQueryFunction (DeleteRole $ EnumeratedRoleType "model://example.org#Test$Gast") action of
            Just (UQD _ _ bndg _ _ _) -> case bndg of
              (SQD _ (DataTypeGetter ContextF) _ _ _) -> assert "The default delete target should be its containing context" true
              otherwise -> assert ("Unexpected delete-role binding: " <> show bndg) false
            Just unexpected -> assert ("Unexpected delete-role query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a delete-role query, got " <> show action) false

  domainTest "Bot Action with delete property and default object"
    "domain model://example.org#Test\n  user Gast (mandatory)\n    perspective on Gast\n      props (Prop1) verbs (DeleteProperty)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          delete property Prop1\n"
    \correctedDFR -> do
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= case _ of
          action -> case findQueryFunction (QF.DeleteProperty $ EnumeratedPropertyType "model://example.org#Test$Gast$Prop1") action of
            Just (UQD _ _ bndg _ _ _) -> case bndg of
              (SQD _ (DataTypeGetter IdentityF) _ _ _) -> assert "The default delete target should be the action context" true
              otherwise -> assert ("Unexpected default delete target: " <> show bndg) false
            Just unexpected -> assert ("Unexpected delete-property query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a delete-property query, got " <> show action) false

  expectError "Bot Action with delete property, property doesn't exist."
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          delete property AnotherProp\n"
    case _ of
      (Left (RoleHasNoEnumeratedProperty _ _ _ _)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error MissingRoleForPropertyAssignment, got " <> show otherwise) false

  expectError "Bot Action with delete property, property is calculated."
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on Gast\n      props (Prop2) verbs (DeleteProperty)\n    property Prop1 (mandatory, Number)\n    property Prop2 = Prop1\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          delete property Prop2 from context >> Gast\n"
    case _ of
      (Left (CannotModifyCalculatedProperty _ _ _)) -> assert "ok" true
      otherwise -> do
        logShow otherwise
        assert ("Expected the error CannotCreateCalculatedProperty, got " <> show otherwise) false

  domainTest "Bot Action with property assignment and default object"
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on Gast\n      props (Prop1) verbs (AddPropertyValue)\n    property Prop1 (mandatory, Number)\n    property Prop2 = Prop1\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          Prop1 =+ 10 for context >> Gast\n"
    \correctedDFR -> do
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= case _ of
          action -> case findQueryFunction (QF.AddPropertyValue $ EnumeratedPropertyType "model://example.org#Test$Gast$Prop1") action of
            Just (BQD _ _ val role _ _ _) -> do
              assert "The value should be a Constant"
                ( case val of
                    (SQD _ (Constant PNumber "10") _ _ _) -> true
                    otherwise -> false
                )
              assert ("Unexpected property-assignment target: " <> show role)
                (range role == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test", role: EnumeratedRoleType "model://example.org#Test$Gast" })))
            Just unexpected -> assert ("Unexpected property-add query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a property-add query, got " <> show action) false

  expectError "Bot Action with property assignment and wrong value range."
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on Gast\n      props (Prop1) verbs (AddPropertyValue)\n    property Prop1 (mandatory, Number)\n    property Prop2 = Prop1\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          Prop1 =+ true for context >> Gast\n"
    case _ of
      (Left (WrongPropertyRange _ _ PNumber PBool)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error WrongPropertyRange, got " <> show otherwise) false

  expectError "Bot Action with property assignment and not even a property range."
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on Gast\n      props (Prop1) verbs (AddPropertyValue)\n    property Prop1 (mandatory, Number)\n    property Prop2 = Prop1\n    state SomeState = Gast >> Prop1 > 10\n      on entry\n        do\n          Prop1 =+ context >> Gast for context >> Gast\n"
    case _ of
      (Left (NotAPropertyRange _ _ PNumber)) -> assert "ok" true
      otherwise -> do
        -- logShow otherwise
        assert ("Expected the error NotAPropertyRange, got " <> show otherwise) false

  domainTest "Bot Action with property assignment on another role"
    "domain model://example.org#Test\n  user Gast (mandatory, relational)\n    perspective on Organiser\n      props (Prop2) verbs (AddPropertyValue)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do \n          Prop2 =+ 10 for context >> Organiser\n  user Organiser\n    property Prop2 (mandatory, Number)\n"
    \correctedDFR ->
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= case _ of
          action -> case findQueryFunction (QF.AddPropertyValue $ EnumeratedPropertyType "model://example.org#Test$Organiser$Prop2") action of
            Just (BQD _ _ val role _ _ _) -> do
              assert "The value should be a Constant"
                ( case val of
                    (SQD _ (Constant PNumber "10") _ _ _) -> true
                    otherwise -> false
                )
              assert ("Unexpected property-assignment target: " <> show role)
                (range role == RDOM (UET (RoleInContext { context: ContextType "model://example.org#Test", role: EnumeratedRoleType "model://example.org#Test$Organiser" })))
            Just unexpected -> assert ("Unexpected property-add query: " <> show unexpected) false
            Nothing -> assert ("The action should contain a property-add query, got " <> show action) false

  domainTest "Bot Action with callEffect"
    "domain model://example.org#Test\n  use cdb for model://perspectives.domains#Couchdb\n  user Gast (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n      on entry\n        do\n          callEffect cdb:AddModelToLocalStore( context >> AModel >> Name )\n  thing AModel\n    property Name (mandatory, String)\n"
    \correctedDFR ->
      ensureState "model://example.org#Test$Gast$SomeState" correctedDFR
        >>= ensureOnEntry (ENR (EnumeratedRoleType "model://example.org#Test$Gast"))
        >>= pure <<< effectOfAction
        >>= case _ of
          action -> case findQueryFunction (ExternalEffectFullFunction "model://perspectives.domains#Couchdb$AddModelToLocalStore") action of
            Just (MQD _ _ args _ _ _) -> do
              assert "There should be one argument" (length args == 1)
            Just unexpected -> assert ("Unexpected external effect query: " <> show unexpected) false
            Nothing -> assert ("The action should contain the external effect query, got " <> show action) false

-- fileTestOnly "Read model:System" "perspectivesSysteem.arc"

-- extractEffect :: Maybe SideEffect -> QueryFunctionDescription
-- extractEffect = unsafePartial extractEffect_
--   where
--     extractEffect_ :: Partial => Maybe SideEffect -> QueryFunctionDescription
--     extractEffect_ (Just (EF (UQD _ _ (BQD _ _ _ mqd _ _ _) _ _ _))) = mqd

-- x :: DomeinFileRecord -> MonadPerspectives (Array RoleType)
-- x correctedDFR = withDomeinFile "model://example.org#MyTestDomain"
--   (DomeinFile correctedDFR)
--   ((runTypeLevelToArray (ST (ContextType "model://example.org#MyTestDomain")) (lookForUnqualifiedRoleTypeOfADT "Guest")))

expectError :: TestName -> ModelText -> Criterium -> TestSuite
expectError = expectErrorX test

expectErrorOnly :: TestName -> ModelText -> Criterium -> TestSuite
expectErrorOnly = expectErrorX testOnly

type TestName = String
type ModelText = String
type Criterium = ((Either PerspectivesError (DomeinFileRecord Readable)) -> Aff Unit)

expectErrorX
  :: (String -> Test -> TestSuite)
  -> TestName
  -> ModelText
  -> Criterium
  -> TestSuite
expectErrorX theTest testName modelText resultTester = do
  theTest testName do
    (r :: Either ParseError ContextE) <- runIndentParser modelText ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r' state) ->
          case r' of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x of
                Right (Tuple r _) -> resultTester (Right r)
                Left errs -> for_ errs (resultTester <<< Left)

-- resultTester x

type DomainTester = (DomeinFileRecord Readable -> Aff Unit)

domainTest :: TestName -> ModelText -> DomainTester -> TestSuite
domainTest = domainTestX test

domainTestOnly :: TestName -> ModelText -> DomainTester -> TestSuite
domainTestOnly = domainTestX testOnly

type FileName = String

fileTestOnly :: TestName -> FileName -> TestSuite
fileTestOnly testName fileName =
  testOnly testName do
    modelDirectory <- pure "src/model/systemmodels"
    modelText <- readTextFile ENC.UTF8 (Path.concat [ modelDirectory, fileName ])
    (r :: Either ParseError ContextE) <- runIndentParser modelText ARC.domain
    case r of
      (Left e) -> assert ("Parser error:" <> show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        runPhaseTwo' (traverseDomain ctxt) >>= \(Tuple r' state) ->
          case r' of
            (Left e) -> assert ("PhaseTwo error:" <> show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              x <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
              case x of
                Left e -> assert ("PhaseThree error:" <> show e) false
                Right (Tuple correctedDFR _) -> assert "OK" true

domainTestX
  :: (String -> Test -> TestSuite)
  -> TestName
  -> ModelText
  -> DomainTester
  -> TestSuite
domainTestX theTest testName modelText domainTester = theTest testName do
  (r :: Either ParseError ContextE) <- {-pure $ unwrap $-}  runIndentParser modelText ARC.domain
  case r of
    (Left e) -> assert ("Parser error:" <> show e) false
    (Right ctxt@(ContextE { id })) -> do
      -- logShow ctxt
      runPhaseTwo' (addAllExternalFunctions *> traverseDomain ctxt) >>= \(Tuple r' state) ->
        case r' of
          (Left e) -> assert ("PhaseTwo error:" <> show e) false
          (Right (DomeinFile dr')) -> do
            -- logShow dr'
            x <- runP $ phaseThree dr' state.postponedStateQualifiedParts Nil
            case x of
              Left e -> assert ("PhaseThree error:" <> show e) false
              Right (Tuple correctedDFR _) -> domainTester correctedDFR
