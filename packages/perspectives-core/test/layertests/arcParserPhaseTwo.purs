module Test.Parsing.Arc.PhaseTwo where

import Prelude

import Control.Monad.Free (Free)
import Data.Array (elemIndex, head)
import Data.Either (Either(..))
import Data.List (List(..))
import Data.Maybe (Maybe(..), fromJust, isJust)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Foreign (MultipleErrors)
import Foreign.Object (lookup)
import Parsing (ParseError)
import Partial.Unsafe (unsafePartial)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.External.CoreModules (addAllExternalFunctions)
import Perspectives.Parsing.Arc (domain) as ARC
import Perspectives.Parsing.Arc.AST (ContextE(..), ContextPart(..))
import Perspectives.Parsing.Arc.Expression.AST (BinaryStep(..), ComputationStep(..), ComputedType(..), Operator(..), Step(..))
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.PhaseTwo (traverseDomain)
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseTwo, evalPhaseTwo', expandNamespace, runPhaseTwo', withNamespaces)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), RoleInContext(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.CalculatedProperty (CalculatedProperty(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..), defaultEnumeratedRole)
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..), defaultEnumeratedProperty, retainsFullHistory)
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.State (State(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..))
import Perspectives.Representation.TypeIdentifiers as TI
import Test.Parsing.DomeinFileSelectors (all, ensureERole, ensureEnumeratedProperty, ensureEnumeratedRoleHasProperty, ensureState, enumeratedPropertyHasRange, enumeratedPropertyIsFunctional, enumeratedPropertyIsMandatory, exists)
import Test.Unit (TestF, suite, test)
import Test.Unit.Assert (assert)
import Test.Unit.Main (runTest)
import Record as Record
import Simple.JSON (readJSON, writeJSON)
import Type.Proxy (Proxy(..))

evalPhaseTwo :: forall a. PhaseTwo a -> Aff (Either PerspectivesError a)
-- evalPhaseTwo = unwrap <<< evalPhaseTwo'
evalPhaseTwo = evalPhaseTwo' >=> case _ of
  Left errs -> pure $ Left (unsafePartial fromJust $ head errs)
  Right r -> pure $ Right r

theSuite :: Free TestF Unit
theSuite = suite "Perspectives.Parsing.Arc.PhaseTwo" do
  test "public filler metadata preserves the type restriction and ordinary defaults" do
    result <- runIndentParser
      "domain model://example.org#PublicFillers\n  thing Person\n  thing PublicItem filledBy public Person\n  thing OrdinaryItem filledBy Person\n"
      ARC.domain
    case result of
      Left err -> assert (show err) false
      Right ctxt -> evalPhaseTwo (traverseDomain ctxt) >>= case _ of
        Left err -> assert (show err) false
        Right (DomeinFile { enumeratedRoles }) ->
          case lookup "model://example.org#PublicFillers$PublicItem" enumeratedRoles, lookup "model://example.org#PublicFillers$OrdinaryItem" enumeratedRoles of
            Just (EnumeratedRole publicRole), Just (EnumeratedRole ordinaryRole) -> do
              assert "The qualifier must be compiled" (publicRole.publicFiller == Just true)
              assert "The ordinary role must remain unrestricted by publicness" (ordinaryRole.publicFiller == Nothing)
              assert "The type restrictions must be identical" (publicRole.binding == ordinaryRole.binding && isJust publicRole.binding)
            _, _ -> assert "Missing role definitions" false

  test "older role metadata without publicFiller still decodes" do
    let
      original = defaultEnumeratedRole "model://example.org#PublicFillers$Item" "Item"
        TI.RoleInContext
        "model://example.org#PublicFillers"
        (ArcPosition { line: 1, column: 1 })
      legacy = Record.delete (Proxy :: Proxy "publicFiller") (unwrap original)
    case (readJSON (writeJSON legacy) :: Either MultipleErrors EnumeratedRole) of
      Left err -> assert (show err) false
      Right (EnumeratedRole role) -> assert "Absent metadata must preserve ordinary binding behavior" (role.publicFiller == Nothing)
    case (readJSON (writeJSON $ EnumeratedRole $ (unwrap original) { publicFiller = Just true }) :: Either MultipleErrors EnumeratedRole) of
      Left err -> assert (show err) false
      Right (EnumeratedRole role) -> assert "The public requirement must survive serialization" (role.publicFiller == Just true)

  test "fullhistory is compiled independently of cardinality and permissions" do
    r <- runIndentParser
      "domain model://example.org#History\n  thing Item\n    property Recorded (fullhistory, mandatory, relational, String)\n    property Ordinary (String)\n"
      ARC.domain
    case r of
      Left e -> assert (show e) false
      Right ctxt -> evalPhaseTwo (traverseDomain ctxt) >>= case _ of
        Left e -> assert (show e) false
        Right (DomeinFile { enumeratedProperties }) -> do
          case lookup "model://example.org#History$Item$Recorded" enumeratedProperties of
            Just p@(EnumeratedProperty metadata) -> do
              assert "Stored metadata should request full history" (metadata.fullhistory == Just true && retainsFullHistory p)
              assert "Other attributes should be preserved" (metadata.mandatory && not metadata.functional)
              assert "History retention must not change visibility" (not metadata.selfonly && not metadata.authoronly)
            Nothing -> assert "Missing Recorded property" false
          case lookup "model://example.org#History$Item$Ordinary" enumeratedProperties of
            Just p -> assert "An unmodified property should not retain full history" (not $ retainsFullHistory p)
            Nothing -> assert "Missing Ordinary property" false

  test "selfonly and authoronly set distinct property facets" do
    r <- runIndentParser
      "domain model://example.org#PrivacyFacets\n  thing Item\n    property Self (Boolean, selfonly)\n    property Author (Boolean, authoronly)\n    property Both (Boolean, selfonly, authoronly)\n"
      ARC.domain
    case r of
      Left e -> assert (show e) false
      Right ctxt -> evalPhaseTwo (traverseDomain ctxt) >>= case _ of
        Left e -> assert (show e) false
        Right (DomeinFile { enumeratedProperties }) ->
          case
            lookup "model://example.org#PrivacyFacets$Item$Self" enumeratedProperties,
            lookup "model://example.org#PrivacyFacets$Item$Author" enumeratedProperties,
            lookup "model://example.org#PrivacyFacets$Item$Both" enumeratedProperties
            of
            Just (EnumeratedProperty self), Just (EnumeratedProperty author), Just (EnumeratedProperty both) -> do
              assert "selfonly must not imply authoronly" (self.selfonly && not self.authoronly)
              assert "authoronly must not imply selfonly" (author.authoronly && not author.selfonly)
              assert "Both facets can be specified" (both.selfonly && both.authoronly)
            _, _, _ -> assert "Missing privacy facet properties" false

  test "Older property metadata without fullhistory still decodes" do
    let
      original = defaultEnumeratedProperty "model://example.org#History$Item$Name" "Name"
        "model://example.org#History$Item"
        PString
        (ArcPosition { line: 1, column: 1 })
      legacy = Record.delete (Proxy :: Proxy "fullhistory") (unwrap original)
    case (readJSON (writeJSON legacy) :: Either MultipleErrors EnumeratedProperty) of
      Left e -> assert (show e) false
      Right p -> assert "Missing metadata should mean bounded history" (not $ retainsFullHistory p)
    case (readJSON (writeJSON $ EnumeratedProperty $ (unwrap original) { fullhistory = Just true }) :: Either MultipleErrors EnumeratedProperty) of
      Left e -> assert (show e) false
      Right p -> assert "Explicit fullhistory should survive serialization" (retainsFullHistory p)

  -- testOnly "Representing the Domain and a context with subcontext and role." do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Context : Case : MyCase\n    Role : RoleInContext : MyRoleInContext" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- (DomeinFile dr) <- pure defaultDomeinFile
  --       evalPhaseTwo (traverseDomain ctxt) >>=
  --       case _ of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           -- logShow context
  --           assert "The DomeinFile should have context 'model://perspectives.domains#MyTestDomain'."
  --             (isJust (lookup "model://perspectives.domains#MyTestDomain" dr'.contexts))
  --           assert "The DomeinFile should have context 'model://perspectives.domains#MyTestDomain$MyCase'."
  --             (isJust (lookup "model://perspectives.domains#MyTestDomain$MyCase" dr'.contexts))
  --           assert "The DomeinFile should have role 'model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext'."
  --             (isJust (lookup "model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext" dr'.enumeratedRoles))
  --           assert ("The Model should have MyCase as one of its sub-contexts")
  --             ((Just $ ContextType "model://perspectives.domains#MyTestDomain$MyCase") == (preview (prop (SProxy :: SProxy "contexts") <<< at "model://perspectives.domains#MyTestDomain" <<< traversed <<< _Newtype <<< (prop (SProxy :: SProxy "nestedContexts")) <<< ix 0) dr'))
  --           assert "'MyCase' should have 'MyRoleInContext' as a role in context"
  --             ((Just $ ENR $ EnumeratedRoleType "model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext") == (preview (prop (SProxy :: SProxy "contexts") <<< at "model://perspectives.domains#MyTestDomain$MyCase" <<< traversed <<< _Newtype <<< (prop (SProxy :: SProxy "rolInContext")) <<< ix 0) dr'))
  --           assert "The Domain should have the id 'MyTestDomain'" (id == "MyTestDomain")

  test "A domain should have an external role, too." do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- (DomeinFile dr) <- pure defaultDomeinFile
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              -- logShow context
              assert "The DomeinFile should have context 'model://perspectives.domains#MyTestDomain'."
                (isJust (lookup "model://perspectives.domains#MyTestDomain" dr'.contexts))
              assert "The DomeinFile should have role 'model://perspectives.domains#MyTestDomain$External'."
                (isJust (lookup "model://perspectives.domains#MyTestDomain$External" dr'.enumeratedRoles))

  test "Declaring the same context twice fails early" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain\n  case MyCase\n  case MyCase" ARC.domain
    case r of
      Left e -> assert (show e) false
      Right ctxt ->
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            Left (DuplicateContextDeclaration _ _ (ContextType contextId)) ->
              assert "The duplicate context error should identify the repeated context."
                (contextId == "model://perspectives.domains#MyTestDomain$MyCase")
            otherwise ->
              assert ("Expected DuplicateContextDeclaration, got: " <> show otherwise) false

  test "Declaring the same role twice fails early" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain\n  thing MyRole\n  thing MyRole" ARC.domain
    case r of
      Left e -> assert (show e) false
      Right ctxt ->
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            Left (DuplicateRoleDeclaration _ _ (ENR (EnumeratedRoleType roleId))) ->
              assert "The duplicate role error should identify the repeated role."
                (roleId == "model://perspectives.domains#MyTestDomain$MyRole")
            otherwise ->
              assert ("Expected DuplicateRoleDeclaration, got: " <> show otherwise) false

  -- test "A Context with a CalculatedRole and a position." do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Context : Case : MyCase\n    Role : RoleInContext : MyRoleInContext\n      Calculation : context >> Role" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The role MyRoleInContext should be a calculated role."
  --             (isJust (lookup "model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext" dr'.calculatedRoles))

  test "A Context with a Computed Role." do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain\n  thing MyRole = callExternal cdb:Models() returns sys:PerspectivesSystem$Modellen" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo
          ( do
              addAllExternalFunctions
              (traverseDomain ctxt)
          ) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr'@{ calculatedRoles })) -> do
              -- logShow dr'
              case lookup "model://perspectives.domains#MyTestDomain$MyRole" calculatedRoles of
                Nothing -> assert "There should be a role 'MyRole'" false
                Just (CalculatedRole { calculation }) -> do
                  -- logShow calculation
                  case calculation of
                    (Q (MQD _ f _ (RDOM (ST (RoleInContext { context: (ContextType "model://perspectives.domains#System$PerspectivesSystem"), role: (EnumeratedRoleType "model://perspectives.domains#System$PerspectivesSystem$Modellen") }))) _ _)) -> assert "The queryfunction of the calculation should be the registered Couchdb Models getter." (f == (ExternalCoreRoleGetter "model://perspectives.domains#Couchdb$Models"))
                    (Q _) -> assert "The calculation should have '(RDOM (ST EnumeratedRoleType Modellen))' as its Range" false
                    (S (Computation (ComputationStep { computedType })) _) ->
                      assert "The external call result type should match its declared return type."
                        (computedType == OtherType "model://perspectives.domains#System$PerspectivesSystem$Modellen")
                    otherwise -> assert ("Unexpected result: " <> show otherwise) false
  -- logShow calculation

  test "A Context with an external property and role." do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain\n  case MyCase\n    external\n      property MyProp (mandatory, String) " ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              assert "There should be an external role."
                (isJust (lookup "model://perspectives.domains#MyTestDomain$MyCase$External" dr'.enumeratedRoles))
              assert "The External Role of MyCase should have a property MyProp"
                case (lookup "model://perspectives.domains#MyTestDomain$MyCase$External" dr'.enumeratedRoles) of
                  Nothing -> false
                  (Just (EnumeratedRole { properties })) -> isJust (elemIndex (ENP $ EnumeratedPropertyType "model://perspectives.domains#MyTestDomain$MyCase$External$MyProp") properties)

  -- test "A role with a view" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Context : Case : MyCase\n    Role : RoleInContext : MyRoleInContext\n      View : View : MyView\n        PropertyRef : MyProp" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The DomeinFile should have the view 'MyView'" (isJust (lookup "model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext$MyView" dr'.views))
  --           assert "MyRoleInContext should have the view MyView"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole {views})) -> case (head views) of
  --                 Nothing -> false
  --                 (Just (ViewType v)) -> v == "model://perspectives.domains#MyTestDomain$MyCase$MyRoleInContext$MyView"

  -- test "A role with attributes" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Role : RoleInContext : MyRoleInContext\n    Functional : False\n    Mandatory : True" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The DomeinFile should have the role 'model://perspectives.domains#MyTestDomain$MyRoleInContext' with\
  --           \ attribute 'functional' equal to false"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole {functional, mandatory})) -> functional == false && mandatory == true

  test "A role withOUT attributes" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#Test\n  thing MyRole\n" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              assert
                "The DomeinFile should have the role 'model://example.org#Test$MyRole' with\
                \ attribute 'functional' equal to true and 'mandatory' false"
                case (lookup "model://example.org#Test$MyRole" dr'.enumeratedRoles) of
                  Nothing -> false
                  (Just (EnumeratedRole { functional, mandatory })) -> functional == true && mandatory == false

  -- test "A role with binding" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Role : RoleInContext : MyRoleInContext\n    FilledBy : model://perspectives.domains#MyTestDomain$MyOtherRole" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The DomeinFile should have the role 'model://perspectives.domains#MyTestDomain$MyRoleInContext' that is\
  --           \ filled with 'ST EnumeratedRoleType model://perspectives.domains#MyTestDomain$MyOtherRole'"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole {binding})) -> binding == (ST $ EnumeratedRoleType "model://perspectives.domains#MyTestDomain$MyOtherRole")

  test "A role with binding on a double segmented name" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain\n  use sys for model://perspectives.domains#System\n  user MyUser filledBy sys:PerspectivesSystem$User" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              case lookup "model://perspectives.domains#MyTestDomain$MyUser" dr'.enumeratedRoles of
                Nothing -> assert "The imported user role should be present." false
                Just (EnumeratedRole { binding }) ->
                  assert "The imported user filler should be stored as one qualified alternative."
                    (binding == Just (SUM [ UET $ RoleInContext { context: ContextType "", role: EnumeratedRoleType "model://perspectives.domains#System$PerspectivesSystem$User" } ]))

  -- test "Role has context" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Role : RoleInContext : MyRoleInContext\n    FilledBy : model://perspectives.domains#MyTestDomain$MyOtherRole" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The role 'model://perspectives.domains#MyTestDomain$MyRoleInContext' should have context 'model://perspectives.domains#MyTestDomain'"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole {context: cont})) -> cont == ContextType "model://perspectives.domains#MyTestDomain"

  -- test "Domain has no context, a context does" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Context : Case : MyCase" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The domain 'model://perspectives.domains#MyTestDomain' should have no context."
  --             case (lookup "model://perspectives.domains#MyTestDomain" dr'.contexts) of
  --               Nothing -> false
  --               (Just (Context {context: cont})) -> cont == Nothing
  --           assert "The context 'model://perspectives.domains#MyTestDomain$MyCase' should have context 'model://perspectives.domains#MyTestDomain'"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyCase" dr'.contexts) of
  --               Nothing -> false
  --               (Just (Context {context: cont})) -> cont == Just (ContextType "model://perspectives.domains#MyTestDomain")

  -- test "A role with a Number property with attributes 'Functional' and 'Mandatory'" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Role : RoleInContext : MyRoleInContext\n    Property : StringProperty : MyProp\n      Functional : False\n      Mandatory: False" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The DomeinFile should have the property 'MyProp'" (isJust (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp" dr'.enumeratedProperties))
  --           assert "MyRoleInContext should have the property MyProp"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole {properties})) -> case (head properties) of
  --                 Nothing -> false
  --                 (Just (ENP (EnumeratedPropertyType v))) -> v == "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp"
  --                 otherwise -> false
  --           assert "The property 'MyProp' should have attribute 'Functional' False and 'Mandatory' False."
  --             case lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp" dr'.enumeratedProperties of
  --               Nothing -> false
  --               (Just (EnumeratedProperty {functional, mandatory})) -> functional == false && mandatory == false
  --           assert "The property 'MyProp' should have 'PString' as 'range'."
  --             case lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp" dr'.enumeratedProperties of
  --               Nothing -> false
  --               (Just (EnumeratedProperty {range})) -> range == PString

  test "A role with a Number property withOUT attributes" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://perspectives.domains#MyTestDomain\n  thing MyRoleInContext\n    property MyProp" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt) -> do
        -- log "Entering phase two"
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr)) -> do
              ensureEnumeratedProperty "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp" dr >>= all
                [ (enumeratedPropertyIsFunctional true)
                , (enumeratedPropertyIsMandatory false)
                , (enumeratedPropertyHasRange PString)
                ]
              ensureERole "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr
                >>= ensureEnumeratedRoleHasProperty "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp"
                >>= exists

  -- test "A role with a CalculatedProperty" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Role : RoleInContext : MyRoleInContext\n    Property : StringProperty : MyProp\n      Calculation : Prop1 + Prop2" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The DomeinFile should have the property 'MyProp'" (isJust (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp" dr'.calculatedProperties))
  --           assert "MyRoleInContext should have the property MyProp"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole {properties})) -> case (head properties) of
  --                 Nothing -> false
  --                 (Just (CP (CalculatedPropertyType v))) -> v == "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp"
  --                 otherwise -> false
  --           assert "The property 'MyProp' should have a calculation"
  --             case lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext$MyProp" dr'.calculatedProperties of
  --               Nothing -> false
  --               -- TODO: check the actual calculation.
  --               (Just (CalculatedProperty {calculation})) -> true

  -- test "An Agent role for a Bot without a ForUser clause" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Agent : BotRole : MyBot" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left (e :: PerspectivesError)) -> do
  --           -- logShow e
  --           assert (show e) true
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "A BotRole should specify the user it represents with a 'ForUser' clause." false

  -- test "An Agent role for a Bot adds clauses to its represented user" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Agent : BotRole : MyBot\n    ForUser : MySelf" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) true
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "The BotRole for user 'MySelf' should give rise to an enumeratedRole 'model://perspectives.domains#MyTestDomain$MySelf'"
  --             case lookup "model://perspectives.domains#MyTestDomain$MySelf" dr'.enumeratedRoles of
  --               Nothing -> false
  --               (Just (EnumeratedRole{_id})) -> _id == EnumeratedRoleType "model://perspectives.domains#MyTestDomain$MySelf"

  -- test "Types should have positions in their definining texts." do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Agent : BotRole : MyBot\n    ForUser : MySelf\n    Property : StringProperty : NickName\n    Property : BooleanProperty : Happy\n      Calculation : Prop1 and Prop2\n    View : View : MyView\n  Role : RoleInContext : MyRoleInContext\n    Calculation : context >> Role" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) true
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           context <- pure $ unsafePartial $ fromJust $ lookup "model://perspectives.domains#MyTestDomain" dr'.contexts
  --           assert "The Domain should be on position (1, 20)"
  --             (case context of (Context{pos}) -> pos == ArcPosition {line: 1, column: 20})
  --           assert "The role MySelf should have position (2, 21)"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MySelf" dr'.enumeratedRoles) of
  --               Nothing -> false
  --               (Just (EnumeratedRole{pos})) -> pos == ArcPosition({line: 2, column: 21})
  --           assert "The role MyRoleInContext should have position (8,26)"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MyRoleInContext" dr'.calculatedRoles) of
  --               Nothing -> false
  --               (Just (CalculatedRole{pos})) -> pos == ArcPosition({line: 8, column: 26})
  --           assert "'MyView' should have position (7, 19)"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MySelf$MyView" dr'.views) of
  --               Nothing -> false
  --               (Just (View{pos})) -> pos == ArcPosition{line: 7, column: 19}
  --           assert "Property 'Nickname' should have position (4, 33)"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MySelf$NickName" dr'.enumeratedProperties) of
  --               Nothing -> false
  --               (Just (EnumeratedProperty{pos})) -> pos == ArcPosition{line: 4, column: 33}
  --           assert "Property 'Happy' should have position (5, 34)"
  --             case (lookup "model://perspectives.domains#MyTestDomain$MySelf$Happy" dr'.calculatedProperties) of
  --               Nothing -> false
  --               (Just (CalculatedProperty{pos})) -> pos == ArcPosition{line: 5, column: 34}

  -- test "Actions" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "Context : Domain : MyTestDomain\n  Agent : BotRole : MyBot\n    ForUser : MySelf\n    Perspective : Perspective : BotPerspective\n      ObjectRef : AnotherRole\n      Action : Consult : ConsultsAnotherRole\n      View : DefaultObjectViewRef : ViewOpWens\n      Action : Change : ChangeAnotherRole\n        View : ObjectViewRef : AnotherView" domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) true
  --         (Right (DomeinFile dr')) -> do
  --           -- logShow dr'
  --           assert "An Action in a Perspective should end up in the DomeinFile."
  --             (isJust (lookup "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole" dr'.actions))
  --           assert "The Role MySelf should have a Perspective on 'model://perspectives.domains#MyTestDomain$AnotherRole' that includes the Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole'."
  --             (let
  --               -- _p :: Traversal' DomeinFileRecord ActionType)
  --               -- NOTE: the index at the end of the Traversal' is very dependent on the order of the Actions!
  --               _p = prop (SProxy :: (SProxy "enumeratedRoles")) <<< at "model://perspectives.domains#MyTestDomain$MySelf" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "perspectives")) <<< ix 1
  --               in case (preview _p dr') of
  --                 (Just (ActionType "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole")) -> true
  --                 otherwise -> false)
  --           assert "The Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole' should have 'model://perspectives.domains#MyTestDomain$AnotherRole' as Object"
  --             (let
  --               _o = prop (SProxy :: (SProxy "actions")) <<< at "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "object"))
  --               in case (preview _o dr') of
  --                 (Just (S (Simple (AST.ArcIdentifier _ "AnotherRole")))) -> true
  --                 -- (Just (ENR (EnumeratedRoleType "AnotherRole"))) -> true
  --                 otherwise -> false
  --               )
  --           assert "The Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole' should be executed by the bot."
  --             (let
  --               _o = prop (SProxy :: (SProxy "actions")) <<< at "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "executedByBot"))
  --               in case (preview _o dr') of
  --                 (Just true) -> true
  --                 otherwise -> false
  --               )
  --           assert "The Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole' should have as Subject 'model://perspectives.domains#MyTestDomain$MySelf'."
  --             (let
  --               _s = prop (SProxy :: (SProxy "actions")) <<< at "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "subject"))
  --               in case (preview _s dr') of
  --                 (Just (ENR (EnumeratedRoleType "model://perspectives.domains#MyTestDomain$MySelf"))) -> true
  --                 otherwise -> false
  --               )
  --           assert "The Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole' should have as Verb 'Consult'."
  --             (let
  --               _s = prop (SProxy :: (SProxy "actions")) <<< at "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "verb"))
  --               in case (preview _s dr') of
  --                 (Just Consult) -> true
  --                 otherwise -> false
  --               )
  --           assert "The Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole' should have as requiredObjectProperties 'ViewOpWens'."
  --             (let
  --               _s = prop (SProxy :: (SProxy "actions")) <<< at "model://perspectives.domains#MyTestDomain$MySelf_bot$ConsultAnotherRole" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "requiredObjectProperties")) <<< _Just
  --               in case (preview _s dr') of
  --                 (Just (ViewType "ViewOpWens")) -> true
  --                 otherwise -> false
  --               )
  --           assert "The Action 'model://perspectives.domains#MyTestDomain$MySelf_bot$ChangeAnotherRole' should have as requiredObjectProperties the custom (non-default) View 'AnotherView'."
  --             (let
  --               _s = prop (SProxy :: (SProxy "actions")) <<< at "model://perspectives.domains#MyTestDomain$MySelf_bot$ChangeAnotherRole" <<< traversed <<< _Newtype <<< prop (SProxy :: (SProxy "requiredObjectProperties")) <<< _Just
  --               in case (preview _s dr') of
  --                 (Just (ViewType "AnotherView")) -> true
  --                 otherwise -> false
  --               )
  test "withNamespaces" do
    evalPhaseTwo
      ( unsafePartial $ withNamespaces (Cons (PREFIX "sys" "model:System$System") Nil)
          (expandNamespace "sys:User")
      ) >>=
      case _ of
        (Right eu) -> assert "The expansion of 'sys:User' should be 'model:System$System$User'" (eu == "model:System$System$User")
        (Left e) -> assert (show e) false

  test "versioned imports expand prefixed names against unversioned model URIs while preserving dependency versions" do
    result <- runPhaseTwo'
      ( unsafePartial $ withNamespaces (Cons (PREFIX "cdb" "model://perspectives.domains#Couchdb@4.0") Nil)
          (expandNamespace "cdb:Queries")
      )
    case result of
      Tuple (Right expandedName) state -> do
        assert "The expansion of 'cdb:Queries' should use the unversioned imported model URI." (expandedName == "model://perspectives.domains#Couchdb$Queries")
        assert "Versioned imports should still be tracked as referred models." (state.referredModels == [ ModelUri "model://perspectives.domains#Couchdb@4.0" ])
      Tuple (Left e) _ -> assert (show e) false

  test "Context with Aspect" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#Feest\n  aspect model://example.org#MyAspectModel$MyAspect" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              assert "The domain 'model://example.org#Feest' should be present."
                (isJust (lookup "model://example.org#Feest" dr'.contexts))
              case (lookup "model://example.org#Feest" dr'.contexts) of
                Nothing -> assert "Cannot find the domain" false
                (Just (Context { contextAspects })) -> assert "The domain aspect should retain its fully qualified type."
                  (isJust (elemIndex (ContextType "model://example.org#MyAspectModel$MyAspect") contextAspects))

  test "Role with Aspect" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#Feest\n  thing Wens (mandatory)\n    aspect model://example.org#MyAspectModel$MyAspect$MyAspectRole" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              case lookup "model://example.org#Feest$Wens" dr'.enumeratedRoles of
                Nothing -> assert "Cannot find the role 'model://example.org#Feest$Wens'" false
                (Just (EnumeratedRole { roleAspects })) -> assert "The role 'model:Feest$Wens' should have an aspect 'model:MyAspectModel$MyAspect$MyAspectRole'."
                  (isJust (elemIndex (RoleInContext { context: ContextType "model://example.org#MyAspectModel$MyAspect", role: (EnumeratedRoleType "model://example.org#MyAspectModel$MyAspect$MyAspectRole") }) roleAspects))

  test "Role with binding to Context" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#Feest\n  context Uitje (mandatory) filledBy model://example.org#Feest$Speeltuin" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr'@{ enumeratedRoles })) -> do
              -- logShow dr'
              case lookup "model://example.org#Feest$Uitje" enumeratedRoles of
                Just (EnumeratedRole { binding }) ->
                  assert "The binding of Uitje should be the generated External role."
                    (binding == Just (SUM [ UET $ RoleInContext { context: ContextType "", role: EnumeratedRoleType "model://example.org#Feest$Speeltuin$External" } ]))
                otherwise -> assert "The binding of Uitje should be an External Role" false

  test "Role with a state" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#Test\n  thing Party (mandatory)\n    property Prop1 (mandatory, Number)\n    state SomeState = Prop1 > 10\n" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr'@{ enumeratedRoles })) -> do
              ensureState "model://example.org#Test$Party$SomeState" dr' >>= \(State { query }) ->
                assert "The state condition should compile its greater-than comparison."
                  ( case query of
                      S (Binary (BinaryStep { operator: GreaterThan _ })) _ -> true
                      _ -> false
                  )

  -- test "Action with Condition" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "domain Test\n  user Gast (mandatory)\n    perspective on: Party\n      Consult with ViewOnGuest\n        subjectView: AnotherView\n        if Prop1 > 10" ARC.domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr'@{actions})) -> do
  --           -- logShow dr'
  --           case lookup "model:Test$Gast$ConsultParty" actions of
  --             (Just (Action{condition})) -> assert "The condition should have operator '>'"
  --               (case condition of
  --                 S (Binary (BinaryStep{operator})) -> case operator of
  --                   (GreaterThan _) -> true
  --                   otherwise -> false
  --                 otherwise -> false)
  --             otherwise -> assert "There should be an action Consult Party" false

  -- test "Action with a DateTime Condition" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "domain Test\n  user Gast (mandatory)\n    perspective on: Party\n      Consult with ViewOnGuest\n        subjectView: AnotherView\n        if MyProp > '1995-12-17'" ARC.domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr'@{actions})) -> do
  --           -- logShow dr'
  --           case lookup "model:Test$Gast$ConsultParty" actions of
  --             (Just (Action{condition})) -> assert "The condition should have operator '>'"
  --               (case condition of
  --                 S (Binary (BinaryStep{operator})) -> case operator of
  --                   (GreaterThan _) -> true
  --                   otherwise -> false
  --                 otherwise -> false)
  --             otherwise -> assert "There should be an action Consult Party" false

  -- test "Bot Action with if-then rule" do
  --   (r :: Either ParseError ContextE) <- {-pure $ unwrap $-} runIndentParser "domain Test\n  bot: for Gast\n    perspective on: Party\n      if Prop1 > 10 then Prop2 = 20\n" ARC.domain
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right ctxt@(ContextE{id})) -> do
  --       -- logShow ctxt
  --       case evalPhaseTwo (traverseDomain ctxt) of
  --         (Left e) -> assert (show e) false
  --         (Right (DomeinFile dr'@{actions})) -> do
  --           -- logShow dr'
  --           case lookup "model:Test$Gast_bot$ChangeParty" actions of
  --             (Just (Action{condition, effect})) -> do
  --               assert "The condition should have operator '>'"
  --                 (case condition of
  --                   S (Binary (BinaryStep{operator})) -> case operator of
  --                     (GreaterThan _) -> true
  --                     otherwise -> false
  --                   otherwise -> false)
  --               assert "There should be an effect"
  --                 (case effect of
  --                   Just (A _) -> true
  --                   otherwise -> false)
  --             otherwise -> assert "There should be an action Change Party" false

  test "A role with a CalculatedProperty" do
    (r :: Either ParseError ContextE) <- runIndentParser "domain model://example.org#Test\n  thing Guest (mandatory)\n    property NumberOfGuests = this >>= sum" ARC.domain
    case r of
      (Left e) -> assert (show e) false
      (Right ctxt@(ContextE { id })) -> do
        -- logShow ctxt
        evalPhaseTwo (traverseDomain ctxt) >>=
          case _ of
            (Left e) -> assert (show e) false
            (Right (DomeinFile dr')) -> do
              -- logShow dr'
              assert "The property 'NumberOfGuests' should have a calculation"
                case lookup "model://example.org#Test$Guest$NumberOfGuests" dr'.calculatedProperties of
                  (Just (CalculatedProperty { calculation })) -> case calculation of
                    (S (Binary (BinaryStep { operator })) _) -> case operator of
                      Sequence _ -> true
                      _ -> false
                    _ -> false
                  _ -> false

main :: Effect Unit
main = runTest theSuite
