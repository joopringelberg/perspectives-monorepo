module Test.Parsing.Arc.Expression where

import Prelude

import Control.Monad.Free (Free)
import Data.Array (length)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), isJust, isNothing)
import Parsing (ParseError(..), Position(..))
import Partial.Unsafe (unsafePartial)
import Perspectives.Parsing.Arc.Expression (computationStep, operator, simpleStep, step, unaryStep)
import Perspectives.Parsing.Arc.Expression.AST (BinaryStep(..), ComputationStep(..), ComputedType(..), Operator(..), PureLetStep(..), SimpleStep(..), Step(..), UnaryStep(..))
import Perspectives.Parsing.Arc.IndentParser (runIndentParser)
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Parsing.Arc.Statement (assignment, roleAssignment)
import Perspectives.Parsing.Arc.Statement.AST (Assignment(..)) as PAS
import Perspectives.Parsing.Arc.Statement.AST (Assignment(..), AssignmentOperator(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..))
import Perspectives.Representation.QueryFunction (FunctionName(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..)) as QF
import Perspectives.Representation.Range (Range(..))
import Simple.JSON (readJSON, writeJSON)
import Test.Unit (TestF, suite, test, testSkip)
import Test.Unit.Assert (assert)

theSuite :: Free TestF Unit
theSuite = suite "Perspectives.Parsing.Arc.Expression" do
  test "Sorting applies to the whole filtered query" do
    result <- runIndentParser "filter Participants with Active sorted descending by (binding >> Name)" step
    case result of
      Right (Unary (SortStep _ _ (Binary (BinaryStep { operator: Filter _ })) true (Just (Binary (BinaryStep { operator: Compose _ }))))) -> pure unit
      _ -> assert ("Expected filtered roles sorted by a property query, got " <> show result) false

  test "Sorting values defaults to ascending" do
    result <- runIndentParser "Names sorted" step
    case result of
      Right (Unary (SortStep _ _ (Simple (ArcIdentifier _ "Names")) false Nothing)) -> pure unit
      _ -> assert ("Expected ascending value sort, got " <> show result) false

  test "Parenthesized role sorting can be followed by navigation" do
    result <- runIndentParser "(Participants sorted by Name) >> binding" step
    case result of
      Right (Binary (BinaryStep { operator: Compose _, left: Unary (SortStep _ _ _ false (Just _)) })) -> pure unit
      _ -> assert ("Expected navigation after role sorting, got " <> show result) false

  test "Difference binds less tightly than navigation" do
    result <- runIndentParser "RoleA difference RoleB >> binding" step
    case result of
      Right (Binary (BinaryStep { operator: Difference _, left: Simple (ArcIdentifier _ "RoleA"), right: Binary (BinaryStep { operator: Compose _ }) })) -> pure unit
      _ -> assert ("Expected difference with navigation on the right, got " <> show result) false

  test "Parentheses group difference before navigation" do
    result <- runIndentParser "(RoleA difference RoleB) >> binding" step
    case result of
      Right (Binary (BinaryStep { operator: Compose _, left: Binary (BinaryStep { operator: Difference _ }) })) -> pure unit
      _ -> assert ("Expected navigation after difference, got " <> show result) false

  test "Difference query function survives serialisation" do
    let original = QF.BinaryCombinator DifferenceF
    case readJSON (writeJSON original) of
      Right parsed -> assert "Difference should round-trip" (parsed == original)
      Left err -> assert (show err) false

  test "SimpleStep: allfilledroles" do
    result <- runIndentParser "allfilledroles" simpleStep
    case result of
      Right (Simple (AllFilledRoles _)) -> pure unit
      _ -> assert ("Expected allfilledroles, got " <> show result) false

  test "SimpleStep: ArcIdentifier" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole' should be parsed as a the simple step ArcIdentifier" case id of
          (Simple (ArcIdentifier (ArcPosition { column: 1, line: 1 }) "MyRole")) -> true
          otherwise -> false

  test "SimpleStep: PublicRole without type assertion" do
    (r :: Either ParseError Step) <- runIndentParser "publicrole pub:https://perspectives.domains/cw_test/#role" simpleStep
    case r of
      Left e -> assert (show e) false
      Right (Simple (PublicRole _ identifier Nothing)) ->
        assert "The public resource identifier should be parsed" (identifier == "pub:https://perspectives.domains/cw_test/#role")
      _ -> assert "The unannotated public role should be parsed" false

  test "SimpleStep: PublicRole with type assertion" do
    (r :: Either ParseError Step) <- runIndentParser "publicrole pub:https://perspectives.domains/cw_test/#role (cm:Repository)" simpleStep
    case r of
      Left e -> assert (show e) false
      Right (Simple (PublicRole _ identifier (Just assertedType))) -> do
        assert "The public resource identifier should be parsed" (identifier == "pub:https://perspectives.domains/cw_test/#role")
        assert "The asserted role type should be parsed" (assertedType == "cm:Repository")
      _ -> assert "The annotated public role should be parsed" false

  test "PublicRole query function reads the legacy unannotated representation" do
    let legacy = "{\"constructor\":\"PublicRole\",\"arg1\":\"\\\"pub:cw_test#role\\\"\",\"arg2\":\"\"}"
    case readJSON legacy of
      Left e -> assert (show e) false
      Right (QF.PublicRole (RoleInstance identifier) Nothing) ->
        assert "The legacy PublicRole should have no type assertion" (identifier == "pub:cw_test#role")
      _ -> assert "The legacy PublicRole representation should remain readable" false

  test "SimpleStep: PublicContext without type assertion" do
    (r :: Either ParseError Step) <- runIndentParser "publiccontext pub:https://perspectives.domains/cw_test/#context" simpleStep
    case r of
      Left e -> assert (show e) false
      Right (Simple (PublicContext _ identifier Nothing)) ->
        assert "The public resource identifier should be parsed" (identifier == "pub:https://perspectives.domains/cw_test/#context")
      _ -> assert "The unannotated public context should be parsed" false

  test "SimpleStep: PublicContext with type assertion" do
    (r :: Either ParseError Step) <- runIndentParser "publiccontext pub:https://perspectives.domains/cw_test/#context (cm:Repository)" simpleStep
    case r of
      Left e -> assert (show e) false
      Right (Simple (PublicContext _ identifier (Just assertedType))) -> do
        assert "The public resource identifier should be parsed" (identifier == "pub:https://perspectives.domains/cw_test/#context")
        assert "The asserted context type should be parsed" (assertedType == "cm:Repository")
      _ -> assert "The annotated public context should be parsed" false

  test "PublicContext query function reads the legacy unannotated representation" do
    let legacy = "{\"constructor\":\"PublicContext\",\"arg1\":\"\\\"pub:cw_test#context\\\"\",\"arg2\":\"\"}"
    case readJSON legacy of
      Left e -> assert (show e) false
      Right (QF.PublicContext (ContextInstance identifier) Nothing) ->
        assert "The legacy PublicContext should have no type assertion" (identifier == "pub:cw_test#context")
      _ -> assert "The legacy PublicContext representation should remain readable" false

  test "PublicContext query function round-trips its type assertion" do
    let original = QF.PublicContext (ContextInstance "pub:cw_test#context") (Just "assertion")
    case readJSON (writeJSON original) of
      Left e -> assert (show e) false
      Right (parsed :: QF.QueryFunction) -> assert "The PublicContext should survive serialisation" (parsed == original)

  test "SimpleStep: Binding" do
    (r :: Either ParseError Step) <- runIndentParser "binding" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole' should be parsed as a the simple step Binding" case id of
          (Simple (Filler (ArcPosition { column: 1, line: 1 }) _)) -> true
          otherwise -> false

  test "SimpleStep: Variable" do
    (r :: Either ParseError Step) <- runIndentParser "someName" simpleStep
    case r of
      (Left (ParseError m _)) -> assert "A lowercase name should be parsed as a variable" false
      (Right v@(Simple (Variable _ _))) -> do
        -- logShow v
        assert "A lowercase name should be parsed as a variable" true
      otherwise -> do
        -- logShow otherwise
        assert "A lowercase name should be parsed as a variable" false

  test "UnaryStep: LogicalNot" do
    (r :: Either ParseError Step) <- runIndentParser "not MyProperty" unaryStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'not MyProperty' should be parsed as a the unary step LogicalNot" case id of
          (Unary (LogicalNot (ArcPosition { column: 1, line: 1 }) _)) -> true
          otherwise -> false

  test "FilterStep" do
    (r :: Either ParseError Step) <- runIndentParser "filter MyRole with ItsBooleanProp" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'filter MyRole with ItsBooleanProp' should be parsed as a a binary step with operator 'Filter'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Filter _) -> true
              otherwise -> false
            otherwise -> false

  test "letA is rejected in a query expression" do
    (r :: Either ParseError Step) <- runIndentParser "letA value <- MyRole in value" step
    case r of
      Left (ParseError message _) ->
        assert "letA should be rejected with a query-specific error" (message == "letA is not allowed in query expressions. Use letE instead. ")
      Right _ -> assert "letA should not be parsed as a query expression" false

  test "letA is rejected in a nested query expression" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole >> letA value <- AnotherRole in value" step
    case r of
      Left (ParseError message _) ->
        assert "Nested letA should be rejected with a query-specific error" (message == "letA is not allowed in query expressions. Use letE instead. ")
      Right _ -> assert "Nested letA should not be parsed as a query expression" false

  test "Malformed competing assignment keywords report the selected production" do
    (r :: Either ParseError Assignment) <- runIndentParser "remove widget MyRole" assignment
    case r of
      Left (ParseError message (Position position)) -> do
        assert "The consumed remove discriminator should own the error" (message == "Expected 'role', 'context', 'filler', or 'as' after 'remove'. ")
        assert "The malformed assignment should report its error after the unique keyword" (position.line == 1 && position.column == 8)
      Right _ -> assert "An unsupported remove form should fail" false

  test "Assignment classification distinguishes delete-role and delete-property forms" do
    deleteRole <- runIndentParser "delete role MyRole" assignment
    deleteProperty <- runIndentParser "delete property Name" assignment

    assert "delete role is routed to the role-assignment production" case deleteRole of
      Right (DeleteRole _) -> true
      _ -> false

    assert "delete property is routed to the property-assignment production" case deleteProperty of
      Right (DeleteProperty _) -> true
      _ -> false

  test "CompoundStep on filter with parens" do
    (r :: Either ParseError Step) <- runIndentParser "(filter MyRole with ItsBooleanProp)" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'(filter MyRole with ItsBooleanProp)' should be parsed as a a binary step with operator 'Filter'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Filter _) -> true
              otherwise -> false
            otherwise -> false

  testSkip "TypeFilterStep" do
    (r :: Either ParseError Step) <- runIndentParser "typeFilter MyRole with RoleA union RoleB" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        assert "'typeFilter MyRole with RoleA union RoleB' should be parsed as a binary step with operator 'TypeFilter'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (TypeFilter _) -> true
              otherwise -> false
            otherwise -> false

  test "BinaryStep with ==" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 == Prop2" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'Prop1 == Prop2' should be parsed as a a binary step with operator 'Equals'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Equals _) -> true
              otherwise -> false
            otherwise -> false
        assert "'Prop1 == Prop2' should have the operator starting at position (1, 6)"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Equals (ArcPosition { line: 1, column: 7 })) -> true
              otherwise -> false
            otherwise -> false

  test "BinaryStep with different SimpleSteps" do
    (r :: Either ParseError Step) <- runIndentParser "AnotherRole >> binding" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'AnotherRole >> binding' should be parsed as a a binary step with operator 'Compose'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Compose _) -> true
              otherwise -> false
            otherwise -> false

  test "BinaryStep that fails on operator" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 ? Prop2" step
    case r of
      (Left (ParseError m _)) -> do
        -- logShow m
        assert "In 'Prop1 ? Prop2', '?' is an invalid operator and that should be detected."
          (m == "with, or an operator: >>, ==, /=, <, <=, >, >=, and, or, +, -, /, *, >>=")
      (Right id) -> do
        -- logShow id
        assert "Of 'Prop1 ? Prop2', just the first term should be parsed." (id == (Simple (ArcIdentifier (ArcPosition { column: 1, line: 1 }) "Prop1")))

  test "Step on == with nested filter expression left" do
    (r :: Either ParseError Step) <- runIndentParser "(filter MyRole with ItsBooleanProp) == MyOtherRole" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'(filter MyRole with ItsBooleanProp) == MyOtherRole' should be parsed as a a binary step with operator 'Equals'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Equals _) -> true
              otherwise -> false
            otherwise -> false

  test "Filter with compound criterium" do
    (r :: Either ParseError Step) <- runIndentParser "filter MyRole with (MyOtherRole >> Criterium)" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        -- log $ prettyPrint id
        assert "'filter MyRole with (MyOtherRole >> Criterium)' should be parsed as a a binary step with operator 'Filter'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Filter _) -> true
              otherwise -> false
            otherwise -> false

  test "Step on recursive binaryStep" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole >> MyProp == MyOtherRole >> MyProp" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole >> MyProp == MyOtherRole >> MyProp' should be parsed as a a binary step with operator 'Equals'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Equals _) -> true
              otherwise -> false
            otherwise -> false

  test "Step on recursive binaryStep with last subexpression as filter" do
    (r :: Either ParseError Step) <- runIndentParser "(MyRole >> MyProp) == (filter MyRole with MyProp)" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'(MyRole >> MyProp) == (filter MyRole with MyProp)' should be parsed as a a binary step with operator 'Equals'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Equals _) -> true
              otherwise -> false
            otherwise -> false

  test "Step on unneccasary parens" do
    (r :: Either ParseError Step) <- runIndentParser "((MyRole) >> (MyProp))" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'(MyRole) >> (MyProp)' should be parsed as a a binary step with operator 'Compose'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Compose _) -> true
              otherwise -> false
            otherwise -> false

  test "Operator precedence on 'MyProp1 + MyProp2 * MyProp3'" do
    (r :: Either ParseError Step) <- runIndentParser "MyProp1 + MyProp2 * MyProp3" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyProp1 + MyProp2 * MyProp3' should be parsed as a a binary step with operator 'Add'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Add _) -> true
              otherwise -> false
            otherwise -> false

  test "Operator precedence on '(MyProp1 + MyProp2) * MyProp3'" do
    (r :: Either ParseError Step) <- runIndentParser "(MyProp1 + MyProp2) * MyProp3" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'(MyRole) >> (MyProp)' should be parsed as a a binary step with operator 'Multiply'"
          case id of
            (Binary (BinaryStep { operator })) -> case operator of
              (Multiply _) -> true
              otherwise -> false
            otherwise -> false

  test "Operator precedence keeps context composition scoped to parenthesised conjunction" do
    (r :: Either ParseError Step) <- runIndentParser "context >> (Role6A >> binding orElse Role6B >> binding == context >> Filler6 and Role6B >> binding orElse Role6A >> binding == context >> Filler6)" step
    case r of
      (Left e) -> assert (show e) false
      (Right parsedStep) -> do
        assert "top-level operator should remain Compose" case parsedStep of
          (Binary (BinaryStep { operator: Compose _, right })) -> true
          _ -> false

        assert "right side of top-level Compose should be a LogicalAnd between two Equals expressions" case parsedStep of
          ( Binary
              ( BinaryStep
                  { operator: Compose _
                  , right:
                      ( Binary
                          ( BinaryStep
                              { operator: LogicalAnd _
                              , left: (Binary (BinaryStep { operator: Equals _ }))
                              , right: (Binary (BinaryStep { operator: Equals _ }))
                              }
                          )
                      )
                  }
              )
          ) -> true
          _ -> false

  test "Operator precedence groups role-binding orElse before equals" do
    (r :: Either ParseError Step) <- runIndentParser "Role6A >> binding orElse Role6B >> binding == context >> Filler6" step
    case r of
      (Left e) -> assert (show e) false
      (Right parsedStep) -> do
        assert "top-level operator should be Equals" case parsedStep of
          (Binary (BinaryStep { operator: Equals _ })) -> true
          _ -> false

        assert "left side of equals should be OrElse over two Role->binding compositions" case parsedStep of
          ( Binary
              ( BinaryStep
                  { operator: Equals _
                  , left:
                      ( Binary
                          ( BinaryStep
                              { operator: OrElse _
                              , left: (Binary (BinaryStep { operator: Compose _ }))
                              , right: (Binary (BinaryStep { operator: Compose _ }))
                              }
                          )
                      )
                  }
              )
          ) -> true
          _ -> false

  test "Operator precedence preserves the existing mixed-operator grouping" do
    divisionThenMultiplication <- runIndentParser "A / B * C" step
    multiplicationThenDivision <- runIndentParser "A * B / C" step
    equalPrecedenceArithmetic <- runIndentParser "A + B - C" step
    equalPrecedenceLogic <- runIndentParser "A and B or C" step
    equalPrecedenceComparison <- runIndentParser "A == B < C" step

    assert "Division remains above a following multiplication in the current table" case divisionThenMultiplication of
      Right (Binary (BinaryStep { operator: Divide _, right: Binary (BinaryStep { operator: Multiply _ }) })) -> true
      _ -> false

    assert "A multiplication followed by division groups the multiplication on the left" case multiplicationThenDivision of
      Right (Binary (BinaryStep { operator: Divide _, left: Binary (BinaryStep { operator: Multiply _ }) })) -> true
      _ -> false

    assert "Equal-precedence arithmetic remains right nested" case equalPrecedenceArithmetic of
      Right (Binary (BinaryStep { operator: Add _, right: Binary (BinaryStep { operator: Subtract _ }) })) -> true
      _ -> false

    assert "And and or retain their shared precedence and right nesting" case equalPrecedenceLogic of
      Right (Binary (BinaryStep { operator: LogicalAnd _, right: Binary (BinaryStep { operator: LogicalOr _ }) })) -> true
      _ -> false

    assert "Comparisons retain their shared precedence and right nesting" case equalPrecedenceComparison of
      Right (Binary (BinaryStep { operator: Equals _, right: Binary (BinaryStep { operator: LessThan _ }) })) -> true
      _ -> false

  test "Parentheses and filter boundaries retain their AST markers and grouping" do
    parenthesised <- runIndentParser "A * (B + C)" step
    filtered <- runIndentParser "filter A with B and C" step

    assert "The parenthesised right operand must remain marked" case parenthesised of
      Right (Binary (BinaryStep { operator: Multiply _, right: Binary (BinaryStep { operator: Add _, parenthesised: true }) })) -> true
      _ -> false

    assert "Filter remains the outer operator with its predicate grouped to the right" case filtered of
      Right (Binary (BinaryStep { operator: Filter _, right: Binary (BinaryStep { operator: LogicalAnd _ }) })) -> true
      _ -> false

  test "Precedence parsing retains operator source positions" do
    parsed <- runIndentParser "A + B * C" step
    assert "Each operator retains its original source position" case parsed of
      Right
        ( Binary
            ( BinaryStep
                { operator: Add (ArcPosition { line: 1, column: 3 })
                , right:
                    Binary
                      ( BinaryStep
                          { operator: Multiply (ArcPosition { line: 1, column: 7 })
                          }
                      )
                }
            )
        ) -> true
      _ -> false

  test "Reassociated and explicitly parenthesised expressions retain their source spans" do
    reassociated <- runIndentParser "A * B + C" step
    parenthesised <- runIndentParser "(A * B) / C" step

    assert "A node moved to the left by precedence retains the legacy end position" case reassociated of
      Right (Binary (BinaryStep { operator: Add _, left: Binary (BinaryStep { operator: Multiply _, end: ArcPosition { line: 1, column: 2 } }) })) -> true
      _ -> false

    assert "An explicitly parenthesised left operand retains its complete span and marker" case parenthesised of
      Right (Binary (BinaryStep { operator: Divide _, left: Binary (BinaryStep { operator: Multiply _, end: ArcPosition { line: 1, column: 7 }, parenthesised: true }) })) -> true
      _ -> false

  test "number in equation" do
    (r :: Either ParseError Step) <- runIndentParser "MyProp > 10" step
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Binary (BinaryStep { operator, right }))) -> do
        -- logShow a
        assert "'MyProp > 10' should be parsed as a a GreaterThen with left operand the number 10"
          case operator of
            (GreaterThan _) -> true
            otherwise -> false
        assert "The right term should be '(Simple (Value _ PNumber \"10\"))'"
          case right of
            (Simple (Value _ PNumber "10")) -> true
            otherwise -> false
      otherwise -> assert "'MyProp > 10' should be parsed as a a GreaterThen" false

  test "boolean" do
    (r :: Either ParseError Step) <- runIndentParser "false" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Simple (Value _ PBool "false"))) -> do
        -- logShow a
        assert "bla" true
      otherwise -> assert "'false' should be parsed as a (Value _ PBoolean \"false\")" false

  test "string" do
    (r :: Either ParseError Step) <- runIndentParser "\"aap\"" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Simple (Value _ PString "aap"))) -> do
        -- logShow a
        assert "bla" true
      otherwise -> assert "'\"aap\"' should be parsed as a (Value _ PBoolean \"aap\")" false

  test "date" do
    (r :: Either ParseError Step) <- runIndentParser "'1995-12-17T03:24:00'" simpleStep
    -- logShow r
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Simple (Value _ PDateTime _))) -> do
        -- logShow a
        assert "bla" true
      otherwise -> assert "\"1995-12-17T03:24:00\" should be parsed as a (Simple (Value _ PDateTime ...))" false

  test "date" do
    (r :: Either ParseError Step) <- runIndentParser "'1995-12-17'" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Simple (Value _ PDateTime _))) -> do
        -- logShow a
        assert "bla" true
      otherwise -> assert "'1995-12-17' should be parsed as a (Simple (Value _ PDateTime ...))" false

  test "date in comparison" do
    (r :: Either ParseError Step) <- runIndentParser "MyProp > '1995-12-17'" step
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Binary (BinaryStep { operator, right }))) -> do
        -- logShow a
        assert "'MyProp > '1995-12-17'' should be parsed as a a GreaterThan with right operand the DateTime '1995-12-17'"
          case operator of
            (GreaterThan _) -> true
            otherwise -> false
        assert "The right term should be '(Simple (Value _ PDateTime \"1995-12-17...\"))'"
          case right of
            (Simple (Value _ PDateTime _)) -> true
            otherwise -> false
      otherwise -> assert "'MyProp > '1995-12-17'' should be parsed as a a GreaterThan" false

  test "SimpleStep: sum" do
    (r :: Either ParseError Step) <- runIndentParser "sum" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'sum' should be parsed as a the simple step SequenceFunction" case id of
          (Simple (SequenceFunction (ArcPosition { column: 1, line: 1 }) AddF)) -> true
          otherwise -> false

  test "Operator: >>=" do
    (r :: Either ParseError Operator) <- runIndentParser ">>=" (unsafePartial operator)
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'>>=' should be parsed as a the operator Sequence" case id of
          (Sequence (ArcPosition { column: 1, line: 1 })) -> true
          otherwise -> false

  test "sequenceStep" do
    (r :: Either ParseError Step) <- runIndentParser "MyProp >>= sum" step
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Binary (BinaryStep { operator }))) -> do
        -- logShow a
        assert "'MyProp >>= sum' should be parsed as a a BinaryStep with operator equal to 'Sequence'"
          case operator of
            Sequence _ -> true
            otherwise -> false
      otherwise -> do
        -- logShow otherwise
        assert "'MyProp >>= sum' should be parsed as a a SequenceFunction" false

  test "sequenceStep with non-existing sequenceFunction" do
    (r :: Either ParseError Step) <- runIndentParser " this >>= fantasy" step
    case r of
      (Left (ParseError m _)) -> do
        -- logShow m
        assert "bla" true
      (Right id) -> do
        -- logShow id
        assert "Should fail." false

  test "sequenceStep with complex left side" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole >> binding >> MyProp >>= sum" step
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Binary (BinaryStep { operator }))) -> do
        -- logShow a
        assert "'MyRole >> binding >> MyProp >>= sum' should be parsed as a BinaryStep with operator equal to 'Sequence'"
          case operator of
            Sequence _ -> true
            otherwise -> false
      x -> do
        -- logShow x
        assert "'MyRole >> binding >> MyProp >>= sum' should be parsed as a a Sequence" false

  test "sequenceStep with complex left side" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole >> binding >> MyProp >>= sum + 1" step
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Binary (BinaryStep { operator }))) -> do
        assert "'MyRole >> binding >> MyProp >>= sum + 1' should be parsed as a a BinaryStep with operator equal to 'add'"
          case operator of
            Add _ -> true
            otherwise -> false
      x -> do
        -- logShow x
        assert
          "'MyRole >> binding >> MyProp >>= sum + 1' should be parsed \
          \as a BinaryStep with operator equal to add"
          false

  -- test "LetStep" do
  --   (r :: Either ParseError Step) <- runIndentParser "let*\n  a <- MyProp\n  b <- SecondProp\nin\n  AnotherProp = a\n  SomeProp = 1" letStep
  --   case r of
  --     (Left e) -> assert (show e) false
  --     (Right a@(Let (LetStep {bindings, assignments}))) -> do
  --       -- logShow a
  --       assert "There should be two bindings" (length bindings == 2)
  --       assert "There should be two statements" (length assignments == 2)
  --     x -> do
  --       -- logShow x
  --       assert "'let*\n  a <- MyProp\n  b <- SecondProp\nin\n  AnotherProp = a' should be parsed as a LetStep" false
  -----------------------------------------------------------------------------------
  ---- ASSIGNMENT
  -----------------------------------------------------------------------------------
  test "Assignment: remove" do
    (r :: Either ParseError Assignment) <- runIndentParser "remove role MyRole" roleAssignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.RemoveRole _)) -> do
        -- logShow a
        assert "'remove role MyRole' should be parsed as a Remove assignment" true
      otherwise -> assert ("'remove role MyRole' should be parsed as a Remove assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: createRole" do
    (r :: Either ParseError Assignment) <- runIndentParser "create role MyRole" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.CreateRole { contextExpression })) -> do
        -- logShow a
        assert "There should be no contextExpression" (isNothing contextExpression)
      otherwise -> assert ("'create role MyRole' should be parsed as a CreateRole assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: createRole in an embedded context" do
    (r :: Either ParseError Assignment) <- runIndentParser "create role MyRole in SomeContextRole >> binding >> context" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.CreateRole { contextExpression })) -> do
        -- logShow a
        assert "There should be a contextExpression" (isJust contextExpression)
      otherwise -> assert ("'create role MyRole in SomeContextRole >> binding >> context' should be parsed as a CreateRole assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: move" do
    (r :: Either ParseError Assignment) <- runIndentParser "move MyRole" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.Move { roleExpression: Simple (ArcIdentifier _ "MyRole"), contextExpression })) -> do
        -- logShow a
        assert "test ok" (isNothing contextExpression)
      otherwise -> assert ("'move MyRole' should be parsed as a Move assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: move to an embedded context" do
    (r :: Either ParseError Assignment) <- runIndentParser "move MyRole to SomeContextRole >> binding >> context" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.Move { contextExpression })) -> do
        -- logShow a
        assert "There should be a contextExpression" (isJust contextExpression)
      otherwise -> assert ("'move MyRole to SomeContextRole >> binding >> context' should be parsed as a Move assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: bind" do
    (r :: Either ParseError Assignment) <- runIndentParser "bind MyRole to AnotherRole" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.Bind { bindingExpression: Simple (ArcIdentifier _ "MyRole"), roleIdentifier })) -> do
        -- logShow a
        assert "roleIdentifier should be 'AnotherRole'" (roleIdentifier == "AnotherRole")
      otherwise -> assert ("'bind MyRole to AnotherRole' should be parsed as a Bind assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: bind in an embedded context" do
    (r :: Either ParseError Assignment) <- runIndentParser "bind MyRole to AnotherRole in SomeContextRole >> binding >> context" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PAS.Bind { bindingExpression: Simple (ArcIdentifier _ "MyRole"), roleIdentifier, contextExpression })) -> do
        -- logShow a
        assert "roleIdentifier should be 'AnotherRole'" (isJust contextExpression)
      otherwise -> assert ("'bind MyRole to AnotherRole in SomeContextRole >> binding >> context' should be parsed as a Bind assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: bind with path as second term should fail" do
    (r :: Either ParseError Assignment) <- runIndentParser "bind MyRole to (SomeContextRole >> binding >> context >> AnotherRole)" assignment
    case r of
      (Left e) -> assert "failure expected" true
      otherwise -> assert "'bind MyRole to SomeContextRole >> binding >> context >> AnotherRole' should fail because the second term must be an identifier" false

  test "Assignment: propertyAssignment" do
    (r :: Either ParseError Assignment) <- runIndentParser "MyProp = 10" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PropertyAssignment { propertyIdentifier, operator, valueExpression, roleExpression })) -> do
        -- logShow a
        assert "propertyIdentifier should be 'MyProp'" (propertyIdentifier == "MyProp")
        assert "operator should be Set"
          ( case operator of
              (Set _) -> true
              otherwise -> false
          )
        assert "valueExpression should be Simple" (valueExpression == (Simple (Value (ArcPosition { column: 10, line: 1 }) PNumber "10")))
        assert "There should be no roleExpression" (isNothing roleExpression)
      otherwise -> assert ("'MyProp = 10' should be parsed as a PropertyAssignment assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: propertyAssignment for another role" do
    (r :: Either ParseError Assignment) <- runIndentParser "MyProp = 10 for AnotherRole" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(PropertyAssignment { roleExpression })) -> do
        assert "There should be a roleExpression" (isJust roleExpression)
      otherwise -> assert ("'MyProp = 10 for AnotherRole' should be parsed as a PropertyAssignment assignment, instead this was returned: " <> show otherwise) false

  test "Assignment: callEffect" do
    (r :: Either ParseError Assignment) <- runIndentParser "callEffect cdb:LoadModel()" assignment
    case r of
      (Left e) -> assert (show e) false
      (Right a@(ExternalEffect { effectName, arguments })) -> do
        -- logShow a
        assert "functionName should be 'cbd:LoadModel'" (effectName == "cdb:LoadModel")
        assert "no arguments" (arguments == [])
      otherwise -> assert ("'callEffect cdb:LoadModel()' should be parsed as an ExternalEffect assignment, instead this was returned: " <> show otherwise) false

  test "callExternal" do
    (r :: Either ParseError Step) <- runIndentParser "callExternal ser:SerialiseFor( \"model:System$Invitation$Invitee\", context ) returns String" computationStep
    case r of
      (Left e) -> assert (show e) false
      (Right a@(Computation (ComputationStep { functionName, arguments, computedType }))) -> do
        -- logShow a
        assert "functionName should be 'cbd:LoadModel'" (functionName == "ser:SerialiseFor")
        assert "two arguments" (length arguments == 2)
        assert "ComputedType should be 'String'" (computedType == ComputedRange PString)
      otherwise -> assert ("'callExternal ser:SerialiseFor( \"model:System$Invitation$Invitee\", context ) returns String' should be parsed as an ComputationStep, instead this was returned: " <> show otherwise) false

  -----------------------------------------------------------------------------------
  ---- ADDITIONAL SIMPLE STEPS
  -----------------------------------------------------------------------------------

  test "SimpleStep: Filled (binder)" do
    (r :: Either ParseError Step) <- runIndentParser "binder MyRole" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'binder MyRole' should be parsed as the simple step Filled" case id of
          (Simple (Filled (ArcPosition { column: 1, line: 1 }) "MyRole" Nothing)) -> true
          otherwise -> false

  test "SimpleStep: Context" do
    (r :: Either ParseError Step) <- runIndentParser "context" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'context' should be parsed as the simple step Context" case id of
          (Simple (Context (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: Extern" do
    (r :: Either ParseError Step) <- runIndentParser "extern" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'extern' should be parsed as the simple step Extern" case id of
          (Simple (Extern (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: Identity (this)" do
    (r :: Either ParseError Step) <- runIndentParser "this" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'this' should be parsed as the simple step Identity" case id of
          (Simple (Identity (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: Me" do
    (r :: Either ParseError Step) <- runIndentParser "me" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'me' should be parsed as the simple step Me" case id of
          (Simple (Me (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: IndexedName" do
    (r :: Either ParseError Step) <- runIndentParser "indexedName" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'indexedName' should be parsed as the simple step IndexedName" case id of
          (Simple (IndexedName (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: TypeOfContext" do
    (r :: Either ParseError Step) <- runIndentParser "contextType" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'contextType' should be parsed as the simple step TypeOfContext" case id of
          (Simple (TypeOfContext (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: TypeOfRole" do
    (r :: Either ParseError Step) <- runIndentParser "roleType" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'roleType' should be parsed as the simple step TypeOfRole" case id of
          (Simple (TypeOfRole (ArcPosition { column: 1, line: 1 }))) -> true
          otherwise -> false

  test "SimpleStep: IsInState" do
    (r :: Either ParseError Step) <- runIndentParser "isInState SomeState" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'isInState SomeState' should be parsed as the simple step IsInState" case id of
          (Simple (IsInState (ArcPosition { column: 1, line: 1 }) "SomeState")) -> true
          otherwise -> false

  test "SimpleStep: SpecialisesRoleType" do
    (r :: Either ParseError Step) <- runIndentParser "specialisesRoleType MyRole" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'specialisesRoleType MyRole' should be parsed as the simple step SpecialisesRoleType" case id of
          (Simple (SpecialisesRoleType (ArcPosition { column: 1, line: 1 }) "MyRole")) -> true
          otherwise -> false

  test "SimpleStep: ContextTypeIndividual" do
    (r :: Either ParseError Step) <- runIndentParser "[context MyContextType]" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'[context MyContextType]' should be parsed as the simple step ContextTypeIndividual" case id of
          (Simple (ContextTypeIndividual (ArcPosition { column: 1, line: 1 }) "MyContextType")) -> true
          otherwise -> false

  test "SimpleStep: RoleTypeIndividual" do
    (r :: Either ParseError Step) <- runIndentParser "[role MyRoleType]" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'[role MyRoleType]' should be parsed as the simple step RoleTypeIndividual" case id of
          (Simple (RoleTypeIndividual (ArcPosition { column: 1, line: 1 }) "MyRoleType")) -> true
          otherwise -> false

  -----------------------------------------------------------------------------------
  ---- ADDITIONAL SEQUENCE FUNCTIONS
  -----------------------------------------------------------------------------------

  test "SimpleStep: product" do
    (r :: Either ParseError Step) <- runIndentParser "product" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> assert "'product' should be parsed as SequenceFunction MultiplyF" case id of
        (Simple (SequenceFunction _ MultiplyF)) -> true
        otherwise -> false

  test "SimpleStep: minimum" do
    (r :: Either ParseError Step) <- runIndentParser "minimum" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> assert "'minimum' should be parsed as SequenceFunction MinimumF" case id of
        (Simple (SequenceFunction _ MinimumF)) -> true
        otherwise -> false

  test "SimpleStep: maximum" do
    (r :: Either ParseError Step) <- runIndentParser "maximum" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> assert "'maximum' should be parsed as SequenceFunction MaximumF" case id of
        (Simple (SequenceFunction _ MaximumF)) -> true
        otherwise -> false

  test "SimpleStep: count" do
    (r :: Either ParseError Step) <- runIndentParser "count" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> assert "'count' should be parsed as SequenceFunction CountF" case id of
        (Simple (SequenceFunction _ CountF)) -> true
        otherwise -> false

  test "SimpleStep: first" do
    (r :: Either ParseError Step) <- runIndentParser "first" simpleStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> assert "'first' should be parsed as SequenceFunction FirstF" case id of
        (Simple (SequenceFunction _ FirstF)) -> true
        otherwise -> false

  -----------------------------------------------------------------------------------
  ---- ADDITIONAL UNARY STEPS
  -----------------------------------------------------------------------------------

  test "UnaryStep: Exists" do
    (r :: Either ParseError Step) <- runIndentParser "exists MyRole" unaryStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'exists MyRole' should be parsed as the unary step Exists" case id of
          (Unary (Exists (ArcPosition { column: 1, line: 1 }) _)) -> true
          otherwise -> false

  test "UnaryStep: FilledBy (unary prefix)" do
    (r :: Either ParseError Step) <- runIndentParser "filledBy MyRole" unaryStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'filledBy MyRole' should be parsed as the unary step FilledBy" case id of
          (Unary (FilledBy (ArcPosition { column: 1, line: 1 }) _)) -> true
          otherwise -> false

  test "UnaryStep: Fills (unary prefix)" do
    (r :: Either ParseError Step) <- runIndentParser "fills MyRole" unaryStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'fills MyRole' should be parsed as the unary step Fills" case id of
          (Unary (Fills (ArcPosition { column: 1, line: 1 }) _)) -> true
          otherwise -> false

  test "UnaryStep: Available" do
    (r :: Either ParseError Step) <- runIndentParser "available MyRole" unaryStep
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'available MyRole' should be parsed as the unary step Available" case id of
          (Unary (Available (ArcPosition { column: 1, line: 1 }) _)) -> true
          otherwise -> false

  -----------------------------------------------------------------------------------
  ---- ADDITIONAL BINARY OPERATORS
  -----------------------------------------------------------------------------------

  test "BinaryStep with 'and' (LogicalAnd)" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 and Prop2" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'Prop1 and Prop2' should be parsed as a binary step with operator LogicalAnd" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (LogicalAnd _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with 'or' (LogicalOr)" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 or Prop2" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'Prop1 or Prop2' should be parsed as a binary step with operator LogicalOr" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (LogicalOr _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with /= (NotEquals)" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 /= Prop2" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'Prop1 /= Prop2' should be parsed as a binary step with operator NotEquals" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (NotEquals _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with - (Subtract)" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 - Prop2" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'Prop1 - Prop2' should be parsed as a binary step with operator Subtract" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (Subtract _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with / (Divide)" do
    (r :: Either ParseError Step) <- runIndentParser "Prop1 / Prop2" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'Prop1 / Prop2' should be parsed as a binary step with operator Divide" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (Divide _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with 'union'" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole union OtherRole" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole union OtherRole' should be parsed as a binary step with operator Union" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (Union _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with 'intersection'" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole intersection OtherRole" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole intersection OtherRole' should be parsed as a binary step with operator Intersection" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (Intersection _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with 'orElse'" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole orElse OtherRole" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole orElse OtherRole' should be parsed as a binary step with operator OrElse" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (OrElse _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with 'filledBy' (BindsOp)" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole filledBy AnotherRole" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole filledBy AnotherRole' should be parsed as a binary step with operator BindsOp" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (BindsOp _) -> true
            otherwise -> false
          otherwise -> false

  test "BinaryStep with 'fills' (FillsOp)" do
    (r :: Either ParseError Step) <- runIndentParser "MyRole fills AnotherRole" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'MyRole fills AnotherRole' should be parsed as a binary step with operator FillsOp" case id of
          (Binary (BinaryStep { operator })) -> case operator of
            (FillsOp _) -> true
            otherwise -> false
          otherwise -> false

  test "DurationOperator: 'year' postfix" do
    (r :: Either ParseError Step) <- runIndentParser "SomeDateProp year" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'SomeDateProp year' should be parsed as a unary DurationOperator Year" case id of
          (Unary (DurationOperator _ (Year _) _)) -> true
          otherwise -> false

  -----------------------------------------------------------------------------------
  ---- PURELETS
  -----------------------------------------------------------------------------------

  test "PureLetStep: letE with single binding" do
    (r :: Either ParseError Step) <- runIndentParser "letE\n  a <- MyProp\nin AnotherProp" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'letE a <- MyProp in AnotherProp' should be parsed as a PureLet step" case id of
          (PureLet (PureLetStep { bindings })) -> (length bindings == 1)
          otherwise -> false

  test "PureLetStep: letE with two bindings" do
    (r :: Either ParseError Step) <- runIndentParser "letE\n  a <- MyProp\n  b <- OtherProp\nin AnotherProp" step
    case r of
      (Left e) -> assert (show e) false
      (Right id) -> do
        -- logShow id
        assert "'letE a <- MyProp  b <- OtherProp in AnotherProp' should have two bindings" case id of
          (PureLet (PureLetStep { bindings })) -> (length bindings == 2)
          otherwise -> false
