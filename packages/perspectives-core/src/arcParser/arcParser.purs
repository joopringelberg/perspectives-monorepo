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

module Perspectives.Parsing.Arc where

import Control.Alt (map, void, (<|>))
import Control.Lazy (defer)
import Control.Monad.Trans.Class (lift)
import Data.Array (fromFoldable, snoc)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.JSDate (toISOString)
import Data.List (List(..), concat, elem, filter, find, intercalate, many, null, singleton, some, (:))
import Data.List.NonEmpty (toList) as LNE
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.String (indexOf, splitAt, trim, Pattern(..)) as STRING
import Data.String.CodeUnits (fromCharArray)
import Data.String.Regex (Regex)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple (Tuple(..), fst, snd)
import Data.Unit (Unit, unit)
import Effect.Class (liftEffect)
import Parsing (fail, failWithPosition)
import Parsing.Combinators (between, lookAhead, option, optionMaybe, sepBy, try, (<?>))
import Parsing.Indent.Monadic (checkIndent, sameOrIndented, withPos)
import Parsing.String (char, satisfy, string)
import Partial.Unsafe (unsafePartial)
import Perspectives.Identifiers (getFirstMatch, isModelUri)
import Perspectives.Parsing.Arc.AST (ActionE(..), AuthorOnly(..), IdentityAnnotation(..), AutomaticEffectE(..), ChatE(..), ColumnE(..), ContextActionE(..), ContextE(..), ContextPart(..), FieldConstraintE, FillPropertyValueE, FormE(..), FreeFormScreenE(..), MarkDownE(..), NotificationE(..), PerspectivePosition(..), PropertyE(..), PropertyFacet(..), PropertyMapping(..), PropertyPart(..), PropertyVerbE(..), PropsOrView(..), RoleE(..), RoleIdentification(..), RolePart(..), RoleVerbE(..), RowE(..), ScreenE(..), ScreenElement(..), SelfOnly(..), SentenceE(..), SentencePartE(..), StateE(..), StateQualifiedPart(..), StateSpecification(..), TabE(..), TableE(..), TableFormE(..), TableFormOrWhenE(..), TableFormSectionE(..), TypeAheadFillerE(..), TypeAheadFormE(..), ViewE(..), WhatE(..), WhenE(..), WhenTableFormE(..), WhiteSpaceRegime(..), WhoWhatWhereScreenE(..), WidgetCommonFields, roleIdentification2subject)
import Perspectives.Parsing.Arc.AST.ReplaceIdentifiers (replaceIdentifier)
import Perspectives.Parsing.Arc.Expression (parseJSDate, propertyRange, regexExpression, startOf, step, typeCombinations)
import Perspectives.Parsing.Arc.Identifiers (lowerCaseAlphaNumName)
import Perspectives.Parsing.Arc.AST (ActionParameterE, ActionParameterTypeE(..))
import Perspectives.Parsing.Arc.Expression.AST (SimpleStep(..), Step(..))
import Perspectives.Parsing.Arc.Identifiers (arcIdentifier, boolean, email, lowerCaseName, prefixedName, qualifiedName, reserved, stringUntilNewline)
import Perspectives.Parsing.Arc.IndentParser (IP, arcPosition2Position, ensureNoTabs, entireBlock, entireBlock1, getArcParserState, getCurrentContext, getCurrentState, getObject, getPosition, getStateIdentifier, getSubject, inSubContext, isEof, recordIdentityAnnotation, isIndented, isNextLine, nestedBlock, protectObject, protectOnEntry, protectOnExit, protectSubject, sameOrOutdented', setObject, setOnEntry, setOnExit, setSubject, withArcParserState, withEntireBlock)
import Perspectives.Parsing.Arc.Position (ArcPosition)
import Perspectives.Parsing.Arc.Statement (assignment, letWithAssignment, stagedStatements)
import Perspectives.Parsing.Arc.Statement.AST (Statements(..))
import Perspectives.Parsing.Arc.Token (reservedIdentifier, token, twoReservedWords)
import Perspectives.Persistent.PublicStore (PublicStore(..))
import Perspectives.Repetition (Duration(..), Repeater(..))
import Perspectives.Representation.Action (StartMoment(..))
import Perspectives.Representation.Context (ContextKind(..))
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Range (Range(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), ContextType(..), EnumeratedRoleType(..), RoleKind(..), RoleType(..))
import Perspectives.Representation.Verbs (RoleVerb(..), PropertyVerb(..), RoleVerbList(..))
import Prelude (bind, discard, flip, not, pure, show, ($), (&&), (*>), (<$>), (<*), (<*>), (<<<), (<>), (==), (>>=), (||), (/=), (+), (<=))

contextE :: IP ContextPart
contextE = withPos do
  -- | log "contextE"
  knd <- contextKind
  pos <- getPosition
  uname <- arcIdentifier
  identityAnnotation pos uname
  mpublicStore <- optionMaybe (reserved "public" *> publicStore)
  -- | ook hier geldt: als op de volgende regel en geïndenteerd, dan moet de deelparser slagen en het hele blok consumeren.
  isIndented' <- isIndented
  isNextLine' <- isNextLine
  isEndOfFile <- isEof
  contextParts <-
    if isIndented' && isNextLine' && not isEndOfFile then inSubContext (unversionedIdentifier uname)
      ( getCurrentContext >>= \subContext ->
          withArcParserState (ContextState subContext Nothing)
            -- | The state identifier is fully qualified.
            -- | The parser starts with StateIdentifier ""
            -- | `domain` results in StateIdentifier model:<ModelName>
            -- | Each context results in: StateIdentifier model:ModelName$<ContextName>
            ( withPos do
                uses <- many $ checkIndent *> useE
                ind <- option Nil $ checkIndent *> contextIndexedE
                aspects <- many $ checkIndent *> contextAspectE
                otherContextParts <-
                  if null uses && null ind && null aspects then entireBlock1 contextPart
                  else entireBlock contextPart
                -- The parts nested below `on entry` or `on exit`:
                stateQualifiedParts <- pure $ filter
                  ( case _ of
                      CSQP _ -> true
                      _ -> false
                  )
                  otherContextParts
                -- All substates
                subStates <- pure $ (unsafePartial \(STATE s) -> s) <$> filter
                  ( case _ of
                      STATE _ -> true
                      _ -> false
                  )
                  otherContextParts
                -- Nested contexts and roles.
                rolesAndContexts <- pure $ filter
                  ( case _ of
                      CSQP _ -> false
                      STATE _ -> false
                      _ -> true
                  )
                  otherContextParts
                enumeratedPublicDuplicates <- do
                  publicRoles <- pure $ filter
                    ( case _ of
                        RE (RoleE { kindOfRole }) -> kindOfRole == Public
                        _ -> false
                    )
                    otherContextParts
                  pure (enumeratedPublicDuplicate <$> publicRoles)
                -- The root state of this context. Every context has a root state; it may be empty.
                state <- pure $ STATE $ StateE
                  { id: (ContextState subContext Nothing)
                  , condition: Simple $ Value pos PBool "true"
                  , stateParts: concat (map (unsafePartial \(CSQP l) -> l) stateQualifiedParts)
                  , subStates
                  }
                pure $
                  ( state :
                      ( ind
                          <> uses
                          <> aspects
                          <> enumeratedPublicDuplicates
                          <>
                            rolesAndContexts
                      )
                  )
            )
      )
    else inSubContext (unversionedIdentifier uname)
      ( getCurrentContext >>= \subContext ->
          pure $ singleton $ STATE $ StateE
            { id: (ContextState subContext Nothing)
            , condition: Simple $ Value pos PBool "true"
            , stateParts: Nil
            , subStates: Nil
            }
      )
  -- | Notice: uname is unqualified.
  pure $ CE $ ContextE { id: uname, kindOfContext: knd, contextParts, pos: pos, public: mpublicStore }

  where

  -- | Remove the version from a model URI. E.g. "model://joopringelberg.nl#TestQueries@1.0" becomes "model://joopringelberg.nl#TestQueries"
  unversionedIdentifier :: String -> String
  unversionedIdentifier s = case STRING.indexOf (STRING.Pattern "@") s of
    Nothing -> s
    Just u -> case STRING.splitAt u s of
      { before } -> before

  -- Remove the Calculation, a Screen (if any)
  enumeratedPublicDuplicate :: ContextPart -> ContextPart
  enumeratedPublicDuplicate (RE (RoleE r@({ id }))) = RE $ replaceIdentifier id "Proxy" $ RoleE r
    { roleParts = filter
        ( case _ of
            Calculation _ _ -> false
            Screen _ -> false
            _ -> true
        )
        r.roleParts
    , kindOfRole = PublicProxy
    }
  -- This case is redundant in the sense that we only apply enumeratedPublicDuplicate to RE parts anyway.
  enumeratedPublicDuplicate p = p

  contextPart :: IP ContextPart
  contextPart = do
    keyword <- scanIdentifier
    case keyword of
      "domain" -> contextE
      "case" -> contextE
      "party" -> contextE
      "activity" -> contextE
      "thing" -> explicitObjectState >>= flip withArcParserState thingRoleE
      "user" -> explicitSubjectState >>= flip withArcParserState userRoleE
      "public" -> getCurrentState >>= flip withArcParserState publicRoleE
      "context" -> explicitObjectState >>= flip withArcParserState contextRoleE
      "external" -> externalRoleState >>= flip withArcParserState externalRoleE
      "state" -> STATE <$> stateE
      "action" -> CSQP <$> declaredContextActionE
      "aspect" -> aspectRole
      "on" -> do
        (Tuple first second) <- twoReservedWords
        case first, second of
          "on", "entry" -> CSQP <$> onEntryE
          "on", "exit" -> CSQP <$> onExitE
          _, _ -> fail "Expected 'entry' or 'exit' after 'on', "
      _ -> do
        (Tuple first second) <- twoReservedWords
        case first, second of
          "perspective", "on" -> CSQP <$> perspectiveOn
          "perspective", "of" -> CSQP <$> perspectiveOf
          _, _ -> case first of
            "" -> do
              thisWord <- stringUntilNewline
              fail ("Expected: domain, case, party, activity; or thing, user, context, external, state, on entry, on exit (but found '" <> thisWord <> "'), ")
            otherwise -> fail ("Expected: domain, case, party, activity; or thing, user, context, external, state, on entry, on exit (but found '" <> otherwise <> "'), ")

  explicitSubjectState :: IP StateSpecification
  explicitSubjectState = do
    (Tuple segments calculated) <- lookAhead (Tuple <$> (reserved "user" *> token.identifier <* optionMaybe identityAnnotationSyntax) <*> isCalculated)
    ctxt@(ContextType ccontext) <- getCurrentContext
    pos <- getPosition
    if calculated then getCurrentState
    else pure $ SubjectState (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ ccontext <> "$" <> segments) pos) Nothing

  explicitObjectState :: IP StateSpecification
  explicitObjectState = do
    (Tuple segments calculated) <- lookAhead (Tuple <$> (reservedIdentifier *> token.identifier <* optionMaybe identityAnnotationSyntax) <*> isCalculated)
    ctxt@(ContextType ccontext) <- getCurrentContext
    pos <- getPosition
    if calculated then getCurrentState
    else pure $ ObjectState (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ ccontext <> "$" <> segments) pos) Nothing

  externalRoleState :: IP StateSpecification
  externalRoleState = do
    ctxt@(ContextType ccontext) <- getCurrentContext
    pos <- getPosition
    pure $ ObjectState (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ ccontext <> "$External") pos) Nothing

  contextKind :: IP ContextKind
  contextKind =
    ( reserved "domain" *> pure Domain
        <|> reserved "case" *> pure Case
        <|> reserved "party" *> pure Party
        <|> reserved "activity" *> pure Activity
    ) <?> "domain, case, party or activity, "

  aspectRole :: IP ContextPart
  aspectRole = do
    roleKind <- reserved "aspect" *> kind
    pos <- getPosition
    roleId <- qualifiedName <|> prefixedName
    pure $ AspectRole roleId roleKind pos

    where
    kind :: IP RoleKind
    kind = reserved "user" *> pure UserRole
      <|> reserved "thing" *> pure RoleInContext
      <|> reserved "context" *> pure ContextRole

  contextAspectE :: IP ContextPart
  contextAspectE = try do
    void $ reserved "aspect"
    pos <- getPosition
    aspect <- qualifiedName <|> prefixedName
    pure $ ContextAspect aspect pos

  contextIndexedE :: IP (List ContextPart)
  contextIndexedE = do
    void $ reserved "indexed"
    pos <- getPosition
    indexedName <- arcIdentifier
    sameOrOutdented'
    pure $ singleton $ IndexedContext indexedName pos

  useE :: IP ContextPart
  useE = do
    prefix <- reserved "use" *> lowerCaseName
    void $ reserved "for"
    pos <- getPosition
    modelName <- arcIdentifier
    sameOrOutdented'
    if isModelUri modelName then pure $ PREFIX prefix modelName
    else fail ("(NotWellFormedName) The name '" <> modelName <> "' is not well-formed (it cannot be expanded to a fully qualified name), ")

  -- Returns one of a limited set of symbolic store names
  publicStore :: IP PublicStore
  publicStore = reserved "NAMESPACESTORE" *> pure NAMESPACESTORE

-- | identityAnnotation = <<new>> | <previously: <ident>>
-- | Written directly after the name of a context, role, property or view declaration.
identityAnnotationSyntax :: IP { annotation :: IdentityAnnotation, start :: ArcPosition, end :: ArcPosition }
identityAnnotationSyntax = do
  start <- getPosition
  void $ lookAhead (char '<')
  annotation <-
    ( (try (string "<<") *> string "new" *> string ">>" *> pure NewIdentity)
        <|> (char '<' *> token.whiteSpace *> reserved "previously" *> token.symbol ":" *> (PreviouslyNamed <$> arcIdentifier) <* char '>')
    ) <?> "an identity annotation: <<new>> or <previously: Name>, "
  end <- getPosition
  token.whiteSpace
  pure { annotation, start, end }

identityAnnotation :: ArcPosition -> String -> IP Unit
identityAnnotation declaration name = optionMaybe identityAnnotationSyntax >>= case _ of
  Nothing -> pure unit
  Just { annotation, start, end } -> recordIdentityAnnotation { declaration, name, annotation, start, end }

domain :: IP ContextE
domain = do
  ensureNoTabs
  r <- token.whiteSpace *> contextE
  isEndOfFile <- isEof
  case r of
    (CE d@(ContextE { kindOfContext })) ->
      if isEndOfFile then case kindOfContext of
        Domain -> pure d
        otherwise -> fail "The kind of the context must be 'Domain', "
      else fail "There is text beyond the domain context that has not been parsed. Possibly you need to change its indentation: otherwise remove it. "
    otherwise -> fail "Domain must be a context, "

--------------------------------------------------------------------------------------------------
-- ROLE
--------------------------------------------------------------------------------------------------
-- | role = <calculatedRole> | <enumeratedRole> | <externalRole>
-- |
-- | calculatedRole =
-- |   <roleKind> <ident> = <expression>
-- |     <rolePart>*
-- |
-- | enumeratedRole =
-- |   <roleKind> <ident> [(roleAttribute [, roleAttribute])] [filledBy <ident>]
-- |     <rolePart>*
-- |
-- | roleKind = user | thing | context | external

-- | Either fails with consumed=false if the input stream does not start with "user",
-- | or fails with consumed=true,
-- | or succeeds with consumed=true.
userRoleE :: IP ContextPart
userRoleE = do
  -- `state` will be a role state specification.
  { state } <- getArcParserState
  protectSubject $ withEntireBlock
    ( \{ uname, knd, pos, parts, isEnumerated } elements -> RE $ RoleE
        { id: uname
        , kindOfRole: knd
        , roleParts:
            if isEnumerated then (createRoleState pos state elements) <> parts
            else elements <> parts
        , pos
        }
    )
    user_
    rolePart
  where
  user_ :: IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
  user_ = do
    pos <- getPosition
    kind <- reserved "user" *> pure UserRole
    uname <- arcIdentifier
    identityAnnotation pos uname
    -- | We've added the role name to the state before running userRoleE.
    ct@(ContextType ctxt) <- getCurrentContext
    calculated <- isCalculated
    if calculated then do
      setSubject (ExplicitRole ct (CR $ CalculatedRoleType (ctxt <> "$" <> uname)) pos)
      calculatedRole_ uname kind pos
    else do
      setSubject (ExplicitRole ct (ENR $ EnumeratedRoleType (ctxt <> "$" <> uname)) pos)
      enumeratedRole_ uname kind pos

publicRoleE :: IP ContextPart
publicRoleE = do
  state <- publicState
  protectSubject $ withEntireBlock
    ( \{ uname, knd, pos, parts, isEnumerated } elements -> RE $ RoleE
        { id: uname
        , kindOfRole: knd
        -- Notice that we add a state, even though we consider a public role to be calculated.
        -- This is because we need the Enumerated duplicate (the proxy) to have a state.
        -- We'll filter it away from the Calculated version.
        , roleParts: (createRoleState pos (state) elements) <> elements <> parts
        , pos
        }
    )
    public_
    rolePart
  where
  public_ :: IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
  public_ = do
    pos <- getPosition
    knd <- reserved "public" *> pure Public
    uname <- arcIdentifier
    identityAnnotation pos uname
    calcAttributes <- calculatedRoleAttributes
    -- at <expression>
    -- where <expression> should evaluate to a url.
    url <- PublicUrl <$> (reserved "at" *> step)
    ct@(ContextType ctxt) <- getCurrentContext
    setSubject (ExplicitRole ct (CR $ CalculatedRoleType (ctxt <> "$" <> uname)) pos)
    token.reservedOp "="
    calculation <- step
    let baseParts = url : (Calculation calculation calcAttributes.isFunctional) : Nil
    let parts = if calcAttributes.isDefault then Cons DefaultUserRole baseParts else baseParts
    pure { uname, knd, pos, parts, isEnumerated: false }

  publicState :: IP StateSpecification
  publicState = do
    segments <- lookAhead (reserved "public" *> token.identifier)
    ctxt@(ContextType ccontext) <- getCurrentContext
    pos <- getPosition
    pure $ SubjectState (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ ccontext <> "$" <> segments) pos) Nothing

thingRoleE :: IP ContextPart
thingRoleE = do
  -- `state` will be a role state specification.
  { state } <- getArcParserState
  protectObject $ withEntireBlock
    ( \{ uname, knd, pos, parts, isEnumerated } elements -> RE $ RoleE
        { id: uname
        , kindOfRole: knd
        , roleParts:
            if isEnumerated then (createRoleState pos state elements) <> parts
            else elements <> parts
        , pos
        }
    )
    thing_
    rolePart
  where
  thing_ :: IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
  thing_ = do
    pos <- getPosition
    kind <- reserved "thing" *> pure RoleInContext
    uname <- arcIdentifier
    identityAnnotation pos uname
    ct@(ContextType ctxt) <- getCurrentContext
    calculated <- isCalculated
    if calculated then do
      setObject (ExplicitRole ct (CR $ CalculatedRoleType (ctxt <> "$" <> uname)) pos)
      calculatedRole_ uname kind pos
    else do
      setObject (ExplicitRole ct (ENR $ EnumeratedRoleType (ctxt <> "$" <> uname)) pos)
      enumeratedRole_ uname kind pos

isCalculated :: IP Boolean
isCalculated = do
  hasIs <- option false (lookAhead (reserved "=") *> pure true)
  hasAttrs <- option false (lookAhead (calcAttributes *> (reserved "=") *> pure true))
  pure (hasIs || hasAttrs)
  where
  calcAttributes :: IP (List Unit)
  calcAttributes = token.parens ((reserved "functional" <|> reserved "default") `sepBy` token.symbol ",")

contextRoleE :: IP ContextPart
contextRoleE = do
  -- `state` will be a role state specification.
  { state } <- getArcParserState
  protectObject $ withEntireBlock
    ( \{ uname, knd, pos, parts, isEnumerated } elements -> RE $ RoleE
        { id: uname
        , kindOfRole: knd
        , roleParts:
            if isEnumerated then (createRoleState pos state elements) <> parts
            else elements <> parts
        , pos
        }
    )
    context_
    rolePart
  where
  context_ :: IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
  context_ = do
    pos <- getPosition
    kind <- reserved "context" *> pure ContextRole
    uname <- arcIdentifier
    identityAnnotation pos uname
    ct@(ContextType ctxt) <- getCurrentContext
    -- | Het is niet noodzakelijk een EnumeratedRole!
    calculated <- isCalculated
    if calculated then do
      setObject (ExplicitRole ct (CR $ CalculatedRoleType (ctxt <> "$" <> uname)) pos)
      calculatedRole_ uname kind pos
    else do
      setObject (ExplicitRole ct (ENR $ EnumeratedRoleType (ctxt <> "$" <> uname)) pos)
      enumeratedRole_ uname kind pos

externalRoleE :: IP ContextPart
externalRoleE = do
  -- `state` will be a role state specification.
  { state } <- getArcParserState
  protectObject $ withEntireBlock
    ( \{ uname, knd, pos, parts } elements -> RE $ RoleE
        { id: uname
        , kindOfRole: knd
        , roleParts: (createRoleState pos state elements) <> parts
        , pos
        }
    )
    external_
    rolePart
  where
  external_ :: IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
  external_ = do
    pos <- getPosition
    knd <- reserved "external" *> pure ExternalRole
    ct@(ContextType ctxt) <- getCurrentContext
    setObject (ExplicitRole ct (ENR $ EnumeratedRoleType (ctxt <> "$External")) pos)
    pure { uname: "External", knd, pos, parts: Nil, isEnumerated: true }

calculatedRole_
  :: String
  -> RoleKind
  -> ArcPosition
  -> IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
calculatedRole_ uname knd pos = do
  calcAttributes <- calculatedRoleAttributes
  token.reservedOp "="
  calculation <- step
  let baseParts = Cons (Calculation calculation calcAttributes.isFunctional) Nil
  let parts = if calcAttributes.isDefault then Cons DefaultUserRole baseParts else baseParts
  pure { uname, knd, pos, parts, isEnumerated: false }

-- | Calculated roles and properties are by default relational.
functionalCalculation :: IP Boolean
functionalCalculation = option false ((try $ token.parens (reserved "functional")) *> (pure true))

-- | Parse optional attributes for calculated roles: (functional), (default), or (functional, default) etc.
calculatedRoleAttributes :: IP { isFunctional :: Boolean, isDefault :: Boolean }
calculatedRoleAttributes = option { isFunctional: false, isDefault: false } (try $ token.parens parseAttrs)
  where
  parseAttrs :: IP { isFunctional :: Boolean, isDefault :: Boolean }
  parseAttrs = do
    attrs <- (calcAttr `sepBy` token.symbol ",")
    pure (foldAttrs attrs)

  calcAttr :: IP String
  calcAttr = (reserved "functional" *> pure "functional") <|> (reserved "default" *> pure "default")

  foldAttrs :: List String -> { isFunctional :: Boolean, isDefault :: Boolean }
  foldAttrs = foldl
    ( \acc a -> case a of
        "functional" -> acc { isFunctional = true }
        "default" -> acc { isDefault = true }
        _ -> acc
    )
    { isFunctional: false, isDefault: false }

enumeratedRole_
  :: String
  -> RoleKind
  -> ArcPosition
  -> IP (Record (uname :: String, knd :: RoleKind, pos :: ArcPosition, parts :: List RolePart, isEnumerated :: Boolean))
enumeratedRole_ uname knd pos = do
  attributes <- option Nil roleAttributes
  filledBy' <- filledBy
  pure { uname, knd, pos, parts: attributes <> filledBy', isEnumerated: true }
  where
  -- | We cannot use token.commaSep or sebBy to separate the role attributes;
  -- | it will cause looping as long as it is used
  -- | both in userRoleE and thingRoleE. I do not understand why.
  roleAttributes :: IP (List RolePart)
  roleAttributes = token.parens (((mandatory <|> functional <|> relational <|> unlinked) <?> "mandatory, functional/relational, unlinked. ") `sepBy` token.symbol ",")

  mandatory :: IP RolePart
  mandatory = (reserved "mandatory" *> (pure (MandatoryAttribute true)))

  -- | Roles are by default functional.
  functional :: IP RolePart
  functional = (reserved "functional" *> (pure (FunctionalAttribute true)))

  -- | Roles are by default functional.
  relational :: IP RolePart
  relational = (reserved "relational" *> (pure (FunctionalAttribute false)))

  unlinked :: IP RolePart
  unlinked = (reserved "unlinked" *> (pure UnlinkedAttribute))

-- | This parser always succeeds.
-- | If it detects no filledBy clause, it leaves consumed state as it is and returns Nil.
-- | filledBy public SomeRole requires a public instance as the immediate filler.
-- | filledBy SomeRole, AnotherRole
-- | Here `SomeRole` and `AnotherRole` are alternatives.
-- | filledBy SomeRole + AnotherRole
-- | Here both are required: that is, only instances that have both types are allowed to fill this role.
-- | filledBy (SomeRole + AnotherRole), ThirdRole
-- | Here `SomeRole + AnotherRole` is a combination (conjunction) and `ThirdRole` is a single alternative;
-- | the result is a disjunction of conjunctions.
-- Implementation note: we cannot know, here, whether the filler is Calculated or
-- Enumerated. This will be fixed in PhaseThree.
filledBy :: IP (List RolePart)
filledBy = option Nil do
  void $ reserved "filledBy"
  publicFiller <- option false (reserved "public" *> pure true)
  specification <- FilledBySpecifications <$> typeCombinations
  pure $ specification : if publicFiller then PublicFillerAttribute : Nil else Nil

-- | rolePart =
-- |   <perspectiveOn> |
-- |   <perspectiveOf> |
-- |   <inState> |
-- |   <onEntry> |
-- |   <onExit> |
-- |   <state> |
-- |   <aspect> |
-- |   <indexed> |
-- |   <property> |
-- |   <view>
rolePart :: IP RolePart
rolePart = do
  (Tuple first second) <- twoReservedWords
  case first, second of
    "perspective", "on" -> SQP <$> perspectiveOn
    "perspective", "of" -> SQP <$> perspectiveOf
    "in", _ -> SQP <$> inState
    "on", "entry" -> SQP <$> onEntryE
    "on", "exit" -> SQP <$> onExitE
    "state", _ -> ROLESTATE <$> stateE
    -- When `second` is non-empty, twoReservedWords found a reserved word immediately
    -- after the keyword. Consume the keyword first so this becomes a committed (consumed)
    -- error that propagates even through any `try` wrapper around the inner parser.
    "aspect", second' | second' /= "" -> void (reserved "aspect") *> failReservedWord second'
    "aspect", _ -> aspectE
    "indexed", second' | second' /= "" -> void (reserved "indexed") *> failReservedWord second'
    "indexed", _ -> indexedE
    "property", second' | second' /= "" -> void (reserved "property") *> failReservedWord second'
    "property", _ -> propertyE
    "view", second' | second' /= "" -> void (reserved "view") *> failReservedWord second'
    "view", _ -> viewE
    "action", _ -> SQP <$> actionE
    "screen", _ -> Screen <$> screenE
    _, _ -> case first of
      "" -> do
        thisWord <- stringUntilNewline
        fail ("Expected: perspective (on/of), in state, on (entry/exit), state, aspect, indexed, property, view (but found '" <> thisWord <> "'), ")
      otherwise -> fail ("Expected: perspective (on/of), in state, on (entry/exit), state, aspect, indexed, property, view (but found '" <> otherwise <> "'), ")

-- | Produce a parse failure whose message names the offending reserved word.
-- | Used in `rolePart` to surface a clear error when a reserved word is used where
-- | an identifier is expected (e.g. `property Date (String)`).
failReservedWord :: String -> IP RolePart
failReservedWord word = fail (show word <> " is a reserved word in this language. Please use another capitalized name, a prefixed name, or a fully qualified name")

-- | Combine the RolePart elements that result from "on entry", "on exit" and "state" into a root state for the role.
-- | The elements we combine are: NotificationE, AutomaticEffectE and StateE.
createRoleState :: ArcPosition -> StateSpecification -> List RolePart -> List RolePart
createRoleState pos stateSpec roleParts =
  let
    -- The parts nested below `on entry` or `on exit`:
    stateQualifiedParts = filter
      ( case _ of
          SQP _ -> true
          _ -> false
      )
      roleParts
    -- All substates
    subStates = (unsafePartial \(ROLESTATE s) -> s) <$> filter
      ( case _ of
          ROLESTATE _ -> true
          _ -> false
      )
      roleParts
    otherParts = filter
      ( case _ of
          SQP _ -> false
          ROLESTATE _ -> false
          _ -> true
      )
      roleParts
    state = ROLESTATE $ StateE
      { id: stateSpec
      , condition: Simple $ Value pos PBool "true"
      , stateParts: concat (map (unsafePartial \(SQP l) -> l) stateQualifiedParts)
      , subStates
      }
  in
    (state : otherParts)

aspectE :: IP RolePart
aspectE = withPos do
  void $ reserved "aspect"
  pos <- getPosition
  aspect <- arcIdentifier
  (mPropertyMapping :: Maybe PropertyMapping) <- optionMaybe ((reserved "where") *> propertyMapping)
  -- There may be no indented source beyond this, so the next line must have the same or less indentation.
  sameOrOutdented'
  pure $ RoleAspect aspect pos mPropertyMapping

propertyMapping :: IP PropertyMapping
propertyMapping = do
  -- moet geïndenteerd zijn
  PropertyMapping <$> nestedBlock mapping
  where
  mapping :: IP ((Tuple String String))
  mapping = do
    aspectProp <- arcIdentifier
    void $ reserved "is"
    void $ reserved "replaced"
    void $ reserved "by"
    replacingProp <- arcIdentifier
    pure $ Tuple aspectProp replacingProp

indexedE :: IP RolePart
indexedE = do
  void $ reserved "indexed"
  pos <- getPosition
  indexedName <- arcIdentifier
  sameOrOutdented'
  pure $ IndexedRole indexedName pos

propertyE :: IP RolePart
propertyE = do
  pos <- getPosition
  uname <- reserved "property" *> arcIdentifier
  identityAnnotation pos uname
  (calculatedProperty pos uname) <|> (enumeratedProperty pos uname)
  where
  calculatedProperty :: ArcPosition -> String -> IP RolePart
  calculatedProperty pos uname = do
    isFunctional <- option false functionalCalculation
    token.reservedOp "="
    calc <- step
    facets <- option Nil (propertyFacets PString)
    -- Only the role facets are valid.
    onlyRoleFacets facets
    pure $ PE $ PropertyE
      { id: uname
      , range: Nothing
      , propertyParts: Cons (Calculation' calc isFunctional) Nil
      , pos: pos
      , propertyFacets: facets
      }

  -- | This parser always succeeds, either with or without consuming part of the input stream.
  enumeratedProperty :: ArcPosition -> String -> IP RolePart
  enumeratedProperty pos uname = do
    attributes <- option Nil propertyAttributes
    (ran :: Maybe Range) <- pure $ (unsafePartial case _ of Ran r -> r) <$> find
      ( case _ of
          Ran r -> true
          _ -> false
      )
      attributes
    facets <- option Nil
      ( propertyFacets
          ( case ran of
              Just r -> r
              otherwise -> PString
          )
      )
    pure $ PE $ PropertyE
      { id: uname
      , range: ran
      , propertyParts: filter
          ( case _ of
              Ran _ -> false
              _ -> true
          )
          attributes
      , propertyFacets: facets
      , pos: pos
      }

  -- the opening parenthesis functions as the recognizer: when found, the rest of the stream **must** start on
  -- a valid property attribute specification.
  propertyAttributes :: IP (List PropertyPart)
  propertyAttributes = token.parens (((mandatory <|> relational <|> selfonly <|> authoronly <|> fullhistory <|> (Ran <$> propertyRange)) <?> "a property range or modifier (mandatory, relational, selfonly, authoronly, fullhistory), ") `sepBy` token.symbol ",")
    where
    mandatory :: IP PropertyPart
    mandatory = (reserved "mandatory" *> (pure (MandatoryAttribute' true)))

    -- | Properties are by default functional.
    relational :: IP PropertyPart
    relational = (reserved "relational" *> (pure (FunctionalAttribute' false)))

    selfonly :: IP PropertyPart
    selfonly = (reserved "selfonly" *> (pure SelfonlyAttribute))

    authoronly :: IP PropertyPart
    authoronly = (reserved "authoronly" *> (pure AuthoronlyAttribute))

    fullhistory :: IP PropertyPart
    fullhistory = reserved "fullhistory" *> pure FullhistoryAttribute

  onlyRoleFacets :: List PropertyFacet -> IP Unit
  onlyRoleFacets facets =
    if
      filter
        ( case _ of
            MessageProperty -> false
            MediaProperty -> false
            ReadableNameProperty -> false
            _ -> true
        )
        facets /= Nil then fail ("Only property facets `messageProperty`, `mediaProperty` and `readableName` are allowed in a Calculated Property. ")
    else pure unit

  propertyFacets :: Range -> IP (List PropertyFacet)
  propertyFacets r = nestedBlock (propertyFacet r)
    where

    propertyFacet :: Range -> IP PropertyFacet
    propertyFacet r'' = do
      facet <- reservedIdentifier
      case facet of
        "minLength" -> reserved "=" *> (MinLength <$> token.integer)
        "maxLength" -> reserved "=" *> (MaxLength <$> token.integer)
        "pattern" -> reserved "=" *> (Pattern <$> regexExpression <*> token.stringLiteral)
        "whiteSpace" -> reserved "=" *> (WhiteSpace <$> whiteSpaceRegime)
        "enumeration" -> reserved "=" *> (Enumeration <<< fromFoldable <$> token.parens (token.commaSep1 (unsafePartial typedValue r'')))
        "maxInclusive" -> reserved "=" *> (MaxInclusive <$> boundaryValue r'')
        "minInclusive" -> reserved "=" *> (MinInclusive <$> boundaryValue r'')
        "maxExclusive" -> reserved "=" *> (MaxExclusive <$> boundaryValue r'')
        "minExclusive" -> reserved "=" *> (MinExclusive <$> boundaryValue r'')
        "totalDigits" -> reserved "=" *> (TotalDigits <$> token.integer)
        "fractionDigits" -> reserved "=" *> (FractionDigits <$> token.integer)
        "messageProperty" -> pure MessageProperty
        "mediaProperty" -> pure MediaProperty
        "readableName" -> pure ReadableNameProperty
        "setting" -> pure SettingProperty
        kw -> fail ("Expected `minLength`, `maxLength`, `enumeration`, `settings` but got: " <> kw <> ". ")

      where
      whiteSpaceRegime :: IP WhiteSpaceRegime
      whiteSpaceRegime = (reserved "preserve" *> pure Preserve)
        <|> (reserved "replace" *> pure Replace)
        <|> (reserved "collapse" *> pure Collapse)

    -- Partial, because we cannot have File instances in the ARC syntax.
    typedValue :: Partial => Range -> IP String
    typedValue r' = case r' of
      PString -> token.stringLiteral
      PBool -> boolean
      PNumber -> show <$> token.integer
      PDate -> parseDateString
      PEmail -> email

    boundaryValue :: Range -> IP String
    boundaryValue r' = case r' of
      PNumber -> show <$> token.integer
      PDate -> parseDateString
      _ -> fail "minInclusive and maxInclusive can only be applied to numbers and dates. "

    -- Returns a string formatted as YYYY-MM-DD.
    parseDateString :: IP String
    parseDateString = do
      d <- parseJSDate
      iso <- liftToIP $ toISOString d
      case getFirstMatch dateRegex iso of
        Nothing -> fail "Enter a valid date in the form `YYYY-MM-DD`. "
        Just dstring -> pure dstring

    liftToIP = lift <<< lift <<< liftEffect

    dateRegex :: Regex
    dateRegex = unsafeRegex "^(.*)T" noFlags

viewE :: IP RolePart
viewE = do
  pos <- getPosition
  uname <- reserved "view" *> arcIdentifier
  identityAnnotation pos uname
  refs <- sameOrIndented *> (token.parens (token.commaSep1 arcIdentifier))
  pure $ VE $ ViewE { id: uname, viewParts: LNE.toList refs, pos: pos }

-- Nothing `appendSegment` s = Just s
-- Just m `appendSegment` s = Just m$s
appendSegment :: Maybe String -> String -> Maybe String
appendSegment Nothing s = Just s
appendSegment (Just m) s = Just (m <> "$" <> s)

addSubState :: StateSpecification -> String -> StateSpecification
-- | append the local substate name to the segments we (maybe) already have.
addSubState (ContextState (ContextType cid) s) localSubStateName = ContextState
  (ContextType cid)
  (s `appendSegment` localSubStateName)
-- | append the local substate name to the segments we maybe already have.
addSubState (SubjectState roleIdent s) localSubStateName = SubjectState roleIdent (s `appendSegment` localSubStateName)
addSubState (ObjectState roleIdent s) localSubStateName = ObjectState roleIdent (s `appendSegment` localSubStateName)

-- | state =
-- |   state <ident> = <expression>
-- |     <state>*
-- |     <onEntry>
-- |     <onExit>
-- |     <perspectiveOn>
-- |     <perspectiveOf>
stateE :: IP StateE
stateE = withPos do
  id <- reserved "state" *> token.identifier
  -- | Can be ContextState, SubjectState and ObjectState.
  { state } <- getArcParserState
  withArcParserState (state `addSubState` id)
    do
      -- | In IP, defined as an IntendParser on top of StateT ArcParserState Identity, we now have a
      -- | new ArcParserState object with member 'state' being StateIdentifier "{previousStateIdentifier}$id".
      condition <- sameOrIndented *> reserved "=" *> step
      allParts <- option Nil (concat <$> nestedBlock statePart)
      stateParts <- pure $ filter
        ( case _ of
            SUBSTATE _ -> false
            _ -> true
        )
        allParts
      subStates <- pure $ (unsafePartial case _ of SUBSTATE s -> s) <$> filter
        ( case _ of
            SUBSTATE _ -> true
            _ -> false
        )
        allParts
      nestedStateId <- getStateIdentifier
      pure $ StateE { id: nestedStateId, condition, stateParts, subStates }
  where
  statePart :: IP (List StateQualifiedPart)
  statePart = do
    (Tuple first second) <- twoReservedWords
    case first, second of
      "state", _ -> singleton <<< SUBSTATE <$> stateE
      "action", _ -> actionE
      "on", "entry" -> onEntryE
      "on", "exit" -> onExitE
      "perspective", "on" -> perspectiveOn
      "perspective", "of" -> perspectiveOf
      _, _ -> case first of
        "" -> do
          thisWord <- stringUntilNewline
          fail ("Expected: on (entry/exit), perspective (on/of), state, action, on entry, on exit (but found '" <> thisWord <> "'.) ")
        otherwise -> fail ("Expected: on (entry/exit), perspective (on/of), state, action, on entry, on exit (but found '" <> otherwise <> "'.) ")

-- We need to use `try` because this parser will consume "perspective" from the
-- expression "perspective of".
-- | perspectiveOn =
-- |   perspective on <expression>
-- |     <roleVerbs>
-- |     <perspectivePart>*
perspectiveOn :: IP (List StateQualifiedPart)
perspectiveOn = try $ withPos do
  (stp :: Step) <- perspectiveOnKeywords *> step
  protectObject do
    ctxt <- getCurrentContext
    -- If the step is a simple arc identifier step, create an explicit role.
    case stp of
      Simple (ArcIdentifier ps ident) -> setObject (ExplicitRole ctxt (ENR $ EnumeratedRoleType ident) ps)
      _ -> setObject (ImplicitRole ctxt stp)
    subject <- getSubject
    object <- getObject
    let perspectiveStart = roleIdentificationStart object
    -- TODO. Ik denk dat hier ook de state gezet moet worden.
    -- If 'perspectivePart' fails, nestedBlock will fail and thus perspectiveOn will fail.
    parts <- concat <$> nestedBlock perspectivePart
    pure $ singleton (PP (PerspectivePosition { subject, object, start: perspectiveStart })) <> parts

-- In contrast, with the non-determinate expression outcommented below,
-- if perspectivePart fails, perspectiveOn succeeds.
-- option Nil (indented' *> (concat <$> entireBlock perspectivePart))

-- | perspectiveOf =
-- |   perspective of <ident>
-- |     <perspectivePart>*
-- We need to use `try` because this parser will consume "perspective" from the
-- expression "perspective of".
perspectiveOf :: IP (List StateQualifiedPart)
perspectiveOf = try $ withPos do
  pos <- getPosition
  (subject :: String) <- perspectiveOfKeywords *> arcIdentifier
  protectSubject do
    ctxt <- getCurrentContext
    -- We cannot establish, at this point, whether the string that identifies the role we carry out the effect for
    -- is calculated or enumerated. Hence we arbitrarily choose enumerated and fix it in PhaseThree.
    setSubject (ExplicitRole ctxt (ENR $ EnumeratedRoleType subject) pos)
    -- No object is in scope here (it is set by a nested `perspective on`, which records its own PerspectivePosition).
    concat <$> nestedBlock perspectivePart

roleIdentificationStart :: RoleIdentification -> ArcPosition
roleIdentificationStart (ExplicitRole _ _ position) = position
roleIdentificationStart (ImplicitRole _ stp) = startOf stp

-- | perspectivePart =
-- |   defaults
-- |   <propertyVerbs> |
-- |   <roleVerbs> |
-- |   <inState> |
-- |   <onEntry> |
-- |   <onExit> |
-- |   <action> |
-- |   <perspectiveOn> |
-- |   <perspectiveOf>
perspectivePart :: IP (List StateQualifiedPart)
perspectivePart = do
  (Tuple first second) <- twoReservedWords
  case first, second of
    "defaults", _ -> roleAndPropertyDefaults
    "view", _ -> singleton <<< P <$> propertyVerbs
    "props", _ -> singleton <<< P <$> propertyVerbs
    "verbs", _ -> singleton <<< P <$> propertyVerbs
    "only", _ -> singleton <<< R <$> roleVerbs
    "except", _ -> singleton <<< R <$> roleVerbs
    "all", "roleverbs" -> singleton <<< R <$> roleVerbs
    "all", "props" -> singleton <<< P <$> propertyVerbs
    "in", _ -> inState
    "on", "entry" -> onEntryE
    "on", "exit" -> onExitE
    "action", _ -> actionE
    "perspective", "on" -> perspectiveOn
    "perspective", "of" -> perspectiveOf
    "selfonly", _ -> singleton <<< SO <$> selfOnly
    "authoronly", _ -> singleton <<< PO <$> authorOnly
    _, _ -> case first of
      "" -> do
        thisWord <- stringUntilNewline
        fail ("Expected: view, props, verbs, only, except, all, in, on, action, perspective, selfonly, authoronly (but found '" <> thisWord <> "'.) ")
      otherwise -> fail ("Expected: view, props, verbs, only, except, all, in, on, action, perspective, selfonly, authoronly (but found '" <> otherwise <> "'.) ")

-- | inState =
-- |  in [{subject | object | context}] state [<ident>]
-- |     defaults
-- |     <propertyVerbs>
-- |     <roleVerbs>
-- |     <perspectiveOn>
-- |     <perspectiveOf>
-- |     <action>
inState :: IP (List StateQualifiedPart)
inState = do
  reserved "in"
  mspecifier <- optionMaybe (reserved' "subject" <|> reserved' "object" <|> reserved' "context")
  mstateId <- reserved "state" *> optionMaybe arcIdentifier
  currentState <- getCurrentState
  stateSpec <- case mspecifier, mstateId of
    Nothing, Nothing -> pure currentState
    -- These may be fully qualified aspect state names. We must check later whether they belong to the object, subject or context.
    Just "object", _ -> ObjectState <$> getObject <*> pure mstateId
    Just "subject", _ -> SubjectState <$> getSubject <*> pure mstateId
    Just "context", _ -> ContextState <$> getCurrentContext <*> pure mstateId
    Nothing, Just stateId -> pure $ addSubState currentState stateId
    -- This case will never occur.
    _, _ -> fail "This will never occur. "
  -- We can use withArcParserState here. It will concatenate the local
  -- state identifier to the state identifier provided by the surrounding context.
  -- The assumption being that we do not refer to states out of the context that the
  -- user or role is defined in.
  withArcParserState stateSpec
    (concat <$> nestedBlock statePart)
  where
  statePart :: IP (List StateQualifiedPart)
  statePart = do
    (Tuple first second) <- twoReservedWords
    case first, second of
      "defaults", _ -> roleAndPropertyDefaults
      "view", _ -> singleton <<< P <$> propertyVerbs
      "props", _ -> singleton <<< P <$> propertyVerbs
      "verbs", _ -> singleton <<< P <$> propertyVerbs
      "only", _ -> singleton <<< R <$> roleVerbs
      "except", _ -> singleton <<< R <$> roleVerbs
      "all", "roleverbs" -> singleton <<< R <$> roleVerbs
      "perspective", "on" -> perspectiveOn
      "perspective", "of" -> perspectiveOf
      "action", _ -> actionE
      _, _ -> case first of
        "" -> do
          thisWord <- stringUntilNewline
          fail ("Expected: view, props, only, except, all roleverbs, perspective (on/of), action (but found '" <> thisWord <> "'), ")
        otherwise -> fail ("Expected: view, props, only, except, all roleverbs, perspective (on/of), action (but found '" <> otherwise <> "'), ")

inStateKeywords :: IP String
inStateKeywords = reserved "in" *> reserved "state" *> pure "inState"

onExitKeywords :: IP String
onExitKeywords = reserved "on" *> reserved "exit" *> pure "onExit"

onEntryKeywords :: IP String
onEntryKeywords = reserved "on" *> reserved "entry" *> pure "onEntry"

perspectiveOfKeywords :: IP String
perspectiveOfKeywords = reserved "perspective" *> reserved "of" *> pure "perspectiveOf"

perspectiveOnKeywords :: IP String
perspectiveOnKeywords = reserved "perspective" *> reserved "on" *> pure "perspectiveOn"

-- | onEntry =
-- |  on entry [of {subject | object | context} state [<ident>]]
-- |    {<notification> | <automaticEffect>}*
onEntryE :: IP (List StateQualifiedPart)
onEntryE = do
  void $ onEntryKeywords
  stateSpec <- optionMaybe (reserved "of") >>= case _ of
    Just _ -> (subjectState <|> objectState <|> contextState <|> subState) <?> "one of subject, object or context or a state name, "
    Nothing -> getCurrentState
  protectOnEntry do
    setOnEntry stateSpec
    concat <$> nestedBlock stateTransitionPart

subState :: IP StateSpecification
subState = addSubState <$> getCurrentState <*> arcIdentifier

subjectState :: IP StateSpecification
subjectState = reserved "subject" *> reserved "state" *> do
  { subject } <- getArcParserState
  case subject of
    Nothing -> fail "A subject is required for 'in state X of subject', "
    Just s -> do
      msubState <- optionMaybe arcIdentifier
      pure $ SubjectState s msubState

objectState :: IP StateSpecification
objectState = reserved "object" *> reserved "state" *> do
  { object } <- getArcParserState
  case object of
    Nothing -> fail "An object is required for 'in state X of object', "
    Just s -> do
      msubState <- optionMaybe arcIdentifier
      pure $ ObjectState s msubState

contextState :: IP StateSpecification
contextState = reserved "context" *> reserved "state" *> do
  { currentContext } <- getArcParserState
  msubState <- optionMaybe arcIdentifier
  pure $ ContextState currentContext msubState

-- | onExit =
-- |   on exit [ of {subject | object | context} state <ident>]
-- |     {<notification> | <automaticEffect>}*
onExitE :: IP (List StateQualifiedPart)
onExitE = do
  void $ onExitKeywords
  stateSpec <-
    ( optionMaybe (reserved "of") >>= case _ of
        Just _ -> (subjectState <|> objectState <|> contextState <|> subState) <?> "one of subject, object or context or a state name, "
        Nothing -> getCurrentState
    )
  protectOnExit do
    setOnExit stateSpec
    concat <$> nestedBlock stateTransitionPart

stateTransitionPart :: IP (List StateQualifiedPart)
stateTransitionPart = do
  keyword <- scanIdentifier
  case keyword of
    "do" -> automaticEffectE
    "notify" -> notificationE
    _ -> fail "Expected: do, notify, "

-- | automaticEffect =
-- |   do [for <Identifier>]
-- |     <statement>*
-- |     |
-- |     letA
-- |       {<lowercaseName> <- <expression>}*
-- |     in
-- |       <statement>*
automaticEffectE :: IP (List StateQualifiedPart)
automaticEffectE = do
  start <- getPosition
  reserved "do"
  -- User role either specified here or taken from state.
  usr <- optionMaybe (reserved "for" *> arcIdentifier)
  startMoment <- startMomentE
  endMoment <- optionMaybe (reserved "until" *> duration)
  repeats <- repeatsE
  case endMoment, repeats of
    Just _, Never -> fail "`until` must be followed by `every`. "
    _, _ -> do
      isIndented >>=
        if _ then do
          keyword <- scanIdentifier
          effect <- case keyword of
            "letE" -> fail "letE does not allow assignment operators, so this will not have an effect. Did you mean 'letA'? "
            "letA" -> Let <$> letWithAssignment
            _ -> stagedStatements
          end <- getPosition
          { subject, object, onEntry, onExit, currentContext } <- getArcParserState
          case usr of
            Nothing -> case subject, onEntry, onExit of
              Just sb, Just transition, Nothing -> pure $ singleton $ AE $ AutomaticEffectE
                { subject: sb
                , object
                , transition
                , effect
                , startMoment
                , endMoment
                , repeats
                , start
                , end
                }
              Just sb, Nothing, Just transition -> pure $ singleton $ AE $ AutomaticEffectE
                { subject: sb
                , object
                , transition
                , effect
                , startMoment
                , endMoment
                , repeats
                , start
                , end
                }
              Nothing, _, _ -> failWithPosition "A subject is required" (arcPosition2Position start)
              _, Nothing, Nothing -> fail "A state transition is required, "

              _, Just entry, Just exit -> fail ("State transition inside state transition is not allowed: " <> show entry <> show exit <> ", ")
            Just ident -> case onEntry, onExit of
              -- We cannot establish, at this point, whether the string that identifies the role we carry out the effect for
              -- is calculated or enumerated. Hence we arbitrarily choose enumerated and fix it in PhaseThree.
              Just transition, Nothing -> pure $ singleton $ AE $ AutomaticEffectE
                { subject: ExplicitRole currentContext (ENR $ EnumeratedRoleType ident) start
                , object
                , transition
                , effect
                , startMoment
                , endMoment
                , repeats
                , start
                , end
                }
              Nothing, Just transition -> pure $ singleton $ AE $ AutomaticEffectE
                { subject: ExplicitRole currentContext (ENR $ EnumeratedRoleType ident) start
                , object
                , transition
                , effect
                , startMoment
                , endMoment
                , repeats
                , start
                , end
                }
              Nothing, Nothing -> fail "A state transition is required, "
              entry, exit -> fail ("State transition inside state transition is not allowed: " <> show entry <> show exit <> ", ")
        else pure Nil

-- [every N Milliseconds|Seconds|Minutes|Hours|Days [maximally N times]]
repeatsE :: IP Repeater
repeatsE = option Never
  do
    interval <- reserved "every" *> duration
    max <- optionMaybe (reserved "maximally" *> token.integer <* reserved "times")
    case max of
      Nothing -> pure $ Forever interval
      Just m -> pure $ RepeatFor m interval

-- | <integer> Milliseconds|Seconds|Minutes|Hours|Days
duration :: IP Duration
duration = do
  interval <- toNumber <$> token.integer
  nomination <- reservedIdentifier
  case nomination of
    "Milliseconds" -> pure $ Millisecond interval
    "Seconds" -> pure $ Second interval
    "Minutes" -> pure $ Minute interval
    "Hours" -> pure $ Hour interval
    "Days" -> pure $ Day interval
    _ -> fail "Expected `Milliseconds`, `Seconds`, `Minutes`, `Hours` or `Days`. "

-- | notification =
-- |  notify [<ident>] sentence
-- | sentence = " { <charString> | '{' <expression> '}' }* "
-- |
-- | charString = a string of any character that is not { or ".
notificationE :: IP (List StateQualifiedPart)
notificationE = do
  start <- getPosition
  reserved "notify"
  -- User role either specified here or taken from state.
  usr <- optionMaybe arcIdentifier
  message <- sentenceE
  end <- getPosition
  { subject, onEntry, onExit, currentContext, object } <- getArcParserState
  case usr of
    Nothing -> case subject, onEntry, onExit of
      Just u, Just transition, Nothing -> pure $ singleton $ N $ NotificationE
        { user: u
        , transition
        , message
        , object
        , startMoment: Immediately
        , endMoment: Nothing
        , repeats: Never
        , start
        , end
        }
      Just u, Nothing, Just transition -> pure $ singleton $ N $ NotificationE
        { user: u
        , transition
        , message
        , object
        , startMoment: Immediately
        , endMoment: Nothing
        , repeats: Never
        , start
        , end
        }
      Nothing, _, _ -> fail "A subject is required, "
      _, Nothing, Nothing -> fail "A state transition is required, "
      _, Just _, Just _ -> fail "State transition inside state transition is not allowed, "
    Just ident -> case onEntry, onExit of
      -- | We cannot establish, at this point, whether the string that identifies the role we carry out the effect for
      -- | is calculated or enumerated. Hence we arbitrarily choose enumerated and fix it in PhaseThree.
      Just transition, Nothing -> pure $ singleton $ N $ NotificationE
        { user: ExplicitRole currentContext (ENR $ EnumeratedRoleType ident) start
        , transition
        , message
        , object
        , startMoment: Immediately
        , endMoment: Nothing
        , repeats: Never
        , start
        , end
        }
      Nothing, Just transition -> pure $ singleton $ N $ NotificationE
        { user: ExplicitRole currentContext (ENR $ EnumeratedRoleType ident) start
        , transition
        , message
        , object
        , startMoment: Immediately
        , endMoment: Nothing
        , repeats: Never
        , start
        , end
        }
      Nothing, Nothing -> fail "A state transition is required, "
      _, _ -> fail "State transition inside state transition is not allowed, "

startMomentE :: IP StartMoment
startMomentE =
  (After <$> (reserved "after" *> duration))
    <|> (reserved "once" *> reserved "settled" *> pure OnceSettled)
    <|> pure Immediately

roleAndPropertyDefaults :: IP (List StateQualifiedPart)
roleAndPropertyDefaults = do
  reserved "defaults"
  -- subject and object must be present.
  { subject, object, state } <- getArcParserState
  case subject, object of
    Just s, Just o -> do
      start <- getPosition
      end <- getPosition
      pure $
        ( R (RoleVerbE { subject: s, object: o, state, roleVerbs: All, start, end })
            : P (PropertyVerbE { subject: s, object: o, state, propertyVerbs: Universal, propsOrView: AllProperties, start, end })
            :
              Nil
        )
    Nothing, Nothing -> fail "User role and object of perspective must be given, "
    Nothing, (Just _) -> fail "User role must be given, "
    (Just _), Nothing -> fail "Object of perspective must be given, "

-- | roleVerbs =
-- |  only ( <RoleVerb> {, <roleVerb>}+ )
-- |  |
-- |  excluding ( <RoleVerb> {, <roleVerb>}+ )
-- |  |
-- |  all roleverbs
roleVerbs :: IP RoleVerbE
roleVerbs = do
  -- | subject and object must be present.
  { subject, object, state } <- getArcParserState
  case subject, object of
    Just s, Just o -> do
      start <- getPosition
      (rv :: RoleVerbList) <- roleVerbList
      end <- getPosition
      sameOrOutdented'
      pure $ RoleVerbE { subject: s, object: o, state, roleVerbs: rv, start, end }
    Nothing, Nothing -> fail "User role and object of perspective must be given, "
    Nothing, (Just _) -> fail "User role must be given, "
    (Just _), Nothing -> fail "Object of perspective must be given, "
  where
  roleVerbList :: IP RoleVerbList
  roleVerbList = inclusive <|> exclusive <|> (reserved "all" *> reserved "roleverbs" *> pure All) <|> (reserved "no" *> reserved "roleverbs" *> pure None) <?> "only, except, all roleverbs, no roleverbs, "
    where
    inclusive :: IP RoleVerbList
    inclusive = do
      (reserved "only" *> (Including <<< fromFoldable <$> lotsOfVerbs))

    exclusive :: IP RoleVerbList
    exclusive = do
      (reserved "except" *> (Excluding <<< fromFoldable <$> lotsOfVerbs))

    lotsOfVerbs :: IP (List RoleVerb)
    lotsOfVerbs = do
      token.parens (roleVerb `sepBy` token.symbol ",") <?> "a list of role verbs between parenthesis, "

roleVerb :: IP RoleVerb
roleVerb = do
  v <- token.identifier
  case v of
    "RemoveFiller" -> pure RemoveFiller
    "Remove" -> pure Remove
    "RemoveContext" -> pure RemoveContext
    "RemoveContextLocally" -> pure RemoveContextLocally
    "Delete" -> pure Delete
    "DeleteContext" -> pure DeleteContext
    "CreateAndFill" -> pure CreateAndFill
    "Create" -> pure Create
    "Fill" -> pure Fill
    "Unbind" -> pure Unbind
    "Move" -> pure Move
    _ -> fail "Not a role verb, "

selfOnly :: IP SelfOnly
selfOnly = do
  reserved "selfonly"
  -- | subject and object must be present.
  { subject, object, state } <- getArcParserState
  case subject, object of
    Just s, Just o -> do
      start <- getPosition
      end <- getPosition
      sameOrOutdented'
      pure $ SelfOnly { subject: s, object: o, state, start, end }
    Nothing, Nothing -> fail "User role and object of perspective must be given, "
    Nothing, (Just _) -> fail "User role must be given, "
    (Just _), Nothing -> fail "Object of perspective must be given, "

authorOnly :: IP AuthorOnly
authorOnly = do
  reserved "authoronly"
  -- | subject and object must be present.
  { subject, object, state } <- getArcParserState
  case subject, object of
    Just s, Just o -> do
      start <- getPosition
      end <- getPosition
      sameOrOutdented'
      pure $ AuthorOnly { subject: s, object: o, state, start, end }
    Nothing, Nothing -> fail "User role and object of perspective must be given, "
    Nothing, (Just _) -> fail "User role must be given, "
    (Just _), Nothing -> fail "Object of perspective must be given, "

-- | propertyVerbs =
-- |   view <ident> [ ( <propertyVerb>{, <propertyVerb>}+ )]
-- |   |
-- |   props [(<ident> {, <ident>}+) ] [ verbs ( <propertyVerb>{, <propertyVerb>}+)]
-- | The default has propertyVerbs = Universal and propsOrView = AllProperties!
propertyVerbs :: IP PropertyVerbE
propertyVerbs = do
  { subject, object, state } <- getArcParserState
  case subject, object of
    Just s, Just o -> do
      start <- getPosition
      { selection } <- propertySelection false
      (pv :: ExplicitSet PropertyVerb) <- option Universal (propertyVerbClause)
      end <- getPosition
      sameOrOutdented'
      pure $ PropertyVerbE { subject: s, object: o, state, propertyVerbs: pv, propsOrView: selection, start, end }
    _, _ -> fail "User role and object of perspective must be given, "
  where
  propertyVerbClause :: IP (ExplicitSet PropertyVerb)
  propertyVerbClause =
    ((reserved "verbs") <|> (reserved "without"))
      *> (PSet <<< fromFoldable <$> token.parens (propertyVerb `sepBy` token.symbol ","))

type PropertySelection =
  { selection :: PropsOrView
  , properties :: List { propertyName :: String, position :: ArcPosition }
  }

propertySelection :: Boolean -> IP PropertySelection
propertySelection optionalProperties = basedOnView <|> basedOnProps
  where
  basedOnView :: IP PropertySelection
  basedOnView = do
    selection <- reserved "view" *> (View <$> arcIdentifier)
    pure { selection, properties: Nil }

  basedOnProps :: IP PropertySelection
  basedOnProps = do
    allProps <- if optionalProperties then pure false else option false allProperties
    if allProps then pure { selection: AllProperties, properties: Nil }
    else do
      namedProperties <-
        if optionalProperties then
          optionMaybe (reserved "props" *> token.parens (propertyNamesAndPositions `sepBy` token.symbol ","))
        else
          Just <$> (reserved "props" *> token.parens (propertyNamesAndPositions `sepBy` token.symbol ","))
      let
        properties = case namedProperties of
          Nothing -> Nil
          Just selectedProperties -> selectedProperties
        selection = case namedProperties of
          Nothing -> AllProperties
          Just selectedProperties -> Properties (map _.propertyName selectedProperties)
      pure { selection, properties }

  propertyNamesAndPositions :: IP { propertyName :: String, position :: ArcPosition }
  propertyNamesAndPositions = do
    position <- getPosition
    propertyName <- arcIdentifier
    pure { propertyName, position }

allProperties :: IP Boolean
allProperties = do
  (Tuple first second) <- twoReservedWords
  case first, second of
    "all", "props" -> reserved "all" *> reserved "props" *> pure true
    _, _ -> pure false

withoutProperties :: IP PropsOrView
withoutProperties = do
  ensurePropertySelectorScope
  selected <- propertySelection true
  sameOrOutdented'
  pure selected.selection

-- | Inclusive counterpart for withoutProperties.
-- | Parses either `with view <ArcIdentifier>` or `with props (<ArcIdentifier>{, <ArcIdentifier>}*)`.
withPropertiesAndPositions
  :: IP PropertySelection
withPropertiesAndPositions = do
  ensurePropertySelectorScope
  selected <- propertySelection true
  sameOrOutdented'
  pure selected

ensurePropertySelectorScope :: IP Unit
ensurePropertySelectorScope = do
  { subject, object } <- getArcParserState
  case subject, object of
    Just _, Just _ -> pure unit
    _, _ -> fail "User role and object of perspective must be given, "

allPropertyVerbs :: List PropertyVerb
allPropertyVerbs = (Consult : (RemovePropertyValue : (DeleteProperty : (AddPropertyValue : (SetPropertyValue : Nil)))))

propertyVerb :: IP PropertyVerb
propertyVerb = do
  v <- token.identifier
  case v of
    "RemovePropertyValue" -> pure RemovePropertyValue
    "DeleteProperty" -> pure DeleteProperty
    "AddPropertyValue" -> pure AddPropertyValue
    "SetPropertyValue" -> pure SetPropertyValue
    "Consult" -> pure Consult
    _ -> fail "Not a property verb. Use only 'RemovePropertyValue', 'AddPropertyValue', 'SetPropertyValue' and 'DeleteProperty', "

-- | action =
-- |   action <ident>
-- |     <statement>*
-- |     |
-- |     letA
-- |       {<lowercaseName> <- <expression>}*
-- |     in
-- |       <statement>*
actionE :: IP (List StateQualifiedPart)
actionE = do
  start <- getPosition
  id <- reserved "action" *> token.identifier
  parameters <- actionParameters
  { subject, state, object, currentContext } <- getArcParserState
  case subject, object of
    Nothing, _ -> fail "User role is not specified, "
    Just s, Nothing -> do
      kw <- option "" (lookAhead reservedIdentifier)
      effect <-
        if kw == "letA" then Let <$> letWithAssignment
        else stagedStatements
      end <- getPosition
      pure $ singleton $ CA $ ContextActionE { id, parameters, explicitSignature: false, subject: s, object: currentContext, state, effect, start, end }
    Just s, Just o ->
      if subjectIsCalculated s && stateIsSubjectState state then do
        -- For a Calculated User role, we can not use SubjectState. Hence we use ContextState.
        let effectiveState = ContextState currentContext Nothing
        kw <- option "" (lookAhead reservedIdentifier)
        effect <-
          if kw == "letA" then Let <$> letWithAssignment
          else stagedStatements
        end <- getPosition
        pure $ singleton $ AC $ ActionE { id, parameters, subject: s, object: o, state: effectiveState, effect, start, end }
      else do
        kw <- option "" (lookAhead reservedIdentifier)
        effect <-
          if kw == "letA" then Let <$> letWithAssignment
          else stagedStatements
        end <- getPosition
        pure $ singleton $ AC $ ActionE { id, parameters, subject: s, object: o, state, effect, start, end }
  where
  subjectIsCalculated :: RoleIdentification -> Boolean
  subjectIsCalculated r = case unsafePartial roleIdentification2subject r of
    CR _ -> true
    _ -> false

  stateIsSubjectState :: StateSpecification -> Boolean
  stateIsSubjectState s = case s of
    SubjectState _ _ -> true
    _ -> false

declaredContextActionE :: IP (List StateQualifiedPart)
declaredContextActionE = withPos do
  start <- getPosition
  owner <- getCurrentContext
  name <- reserved "action" *> token.identifier
  parameters <- actionParameters
  indented <- isIndented
  nextLine <- isNextLine
  if not (indented && nextLine) then fail "Expected an indented action signature: 'for <user-role>' and 'in <context-type>'. "
  else withPos do
    subject <- reserved "for" *> arcIdentifier
    checkIndent
    target <- ContextType <$> (reserved "in" *> arcIdentifier)
    checkIndent
    kw <- option "" (lookAhead reservedIdentifier)
    effect <- if kw == "letA" then Let <$> letWithAssignment else stagedStatements
    end <- getPosition
    pure $ singleton $ CA $ ContextActionE
      { id: unwrap owner <> "$" <> name
      , parameters
      , explicitSignature: true
      , subject: ExplicitRole target (ENR $ EnumeratedRoleType subject) start
      , object: target
      , state: ContextState target Nothing
      , effect
      , start
      , end
      }

actionParameters :: IP (Array ActionParameterE)
actionParameters = option [] $
  token.symbol "(" *> (fromFoldable <$> sepBy parameter token.comma) <* token.symbol ")"
  where
  parameter = do
    position <- getPosition
    name <- lowerCaseAlphaNumName <* token.whiteSpace
    _ <- token.symbol ":"
    parameterType <-
      (reserved "context" *> (ContextParameter <$> arcIdentifier))
        <|> (reserved "role" *> (RoleParameter <$> arcIdentifier))
        <|> (ValueParameter <$> propertyRange)
    pure { name, parameterType, position }

sentenceE :: IP SentenceE
sentenceE = do
  start <- getPosition
  allparts <- between (char '"') (char '"') (many (sentencePart <|> exprPart))
  _ <- token.whiteSpace
  end <- getPosition
  -- Build the sentence while numbering only the computation parts (CPpart)
  -- sequentially. Previously we used the overall index in allparts, which
  -- caused gaps when HRpart segments were present. We fold to keep a counter
  -- of how many CPpart values we have emitted so far.
  let
    Tuple _ numberedParts =
      foldl
        ( \(Tuple n acc) part -> case part of
            HRpart s -> Tuple n (snoc acc s)
            CPpart _ -> Tuple (n + 1) (snoc acc ("$" <> show n))
        )
        (Tuple 0 [])
        allparts
  sentence <- pure $ intercalate " " numberedParts
  parts <- pure $ filter
    ( \p -> case p of
        CPpart _ -> true
        _ -> false
    )
    allparts
  pure $ SentenceE { parts: (fromFoldable parts), sentence }
  where
  sentencePart :: IP SentencePartE
  sentencePart = do
    chars <- some (satisfy (\c -> not (c == '{') && not (c == '"')))
    pure $ HRpart $ STRING.trim $ fromCharArray $ fromFoldable chars

  exprPart :: IP SentencePartE
  exprPart = CPpart <$> (between (token.symbol "{") (token.symbol "}") step)

reserved' :: String -> IP String
reserved' name = token.reserved name *> pure name

-- | This parser always succeeds with a string but does not consume any input.
-- | If no reserved word is found, restores the parser state (uses try internally).
scanIdentifier :: IP String
scanIdentifier = option "" (lookAhead reservedIdentifier)

--------------------------------------------------------------------------------
---- SCREENS
--------------------------------------------------------------------------------
screenE :: IP ScreenE
screenE = withPos do
  start <- getPosition
  reserved "screen"
  title <- optionMaybe token.stringLiteral
  keyword <- scanIdentifier
  if keyword == "who" then do
    whoWhatWhereScreenE start
  else do
    classicScreenE title start

classicScreenE :: Maybe String -> ArcPosition -> IP ScreenE
classicScreenE title start = do
  subject <- getSubject
  context <- getCurrentContext
  keyword <- scanIdentifier
  case keyword of
    "tab" -> tabScreen subject context
    "when" -> tabScreen subject context
    "row" -> do
      rows <- Just <$> nestedBlock rowE
      end <- getPosition
      pure $ ClassicScreen $ FreeFormScreenE { title, tabs: Nothing, rows, columns: Nothing, subject, context, start, end }
    "column" -> do
      columns <- Just <$> nestedBlock columnE
      end <- getPosition
      pure $ ClassicScreen $ FreeFormScreenE { title, tabs: Nothing, columns, rows: Nothing, subject, context, start, end }
    _ -> fail "Expected: tab, when, row, column. "
  where
  tabScreen subject context = do
    tabs <- Just <<< concat <$> nestedBlock tabOrWhenE
    end <- getPosition
    pure $ ClassicScreen $ FreeFormScreenE { title, tabs, rows: Nothing, columns: Nothing, subject, context, start, end }

whoWhatWhereScreenE :: ArcPosition -> IP ScreenE
whoWhatWhereScreenE start = do
  subject <- getSubject
  context <- getCurrentContext
  who <- whoE <?> "who clause is required."
  what <- whatE <?> "what clause is required."
  whereTo <- whereE <?> "where clause is required."
  end <- getPosition
  pure $ WWW $ WhoWhatWhereScreenE { who, what, whereTo, subject, context, start, end }

whoE :: IP TableFormSectionE
whoE = reserved "who" *> (TableFormSectionE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> option Nil (entireBlock tableFormOrWhenE))

whatE :: IP WhatE
whatE = reserved "what" *>
  do
    start <- getPosition
    title <- optionMaybe token.stringLiteral
    keyword <- scanIdentifier
    case keyword of
      "tab" -> classicSubscreenE start
      "when" -> try (classicSubscreenE start) <|> whatProperE
      "row" -> classicSubscreenE start
      "column" -> classicSubscreenE start
      "markdown" -> whatProperE
      _ -> whatProperE
  where
  classicSubscreenE :: ArcPosition -> IP WhatE
  classicSubscreenE start = do
    subscreen <- classicScreenE Nothing start
    lookAhead (reserved "where")
    case subscreen of
      ClassicScreen s -> pure $ FreeFormScreen s
      _ -> fail "Expected ClassicScreen"

  whatProperE :: IP WhatE
  whatProperE = do
    tforms <- TableForms <$> (TableFormSectionE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> option Nil (entireBlock tableFormOrWhenE))
    lookAhead (reserved "where")
    case tforms of
      TableForms tf -> pure $ tforms
      _ -> fail "Expected: tab, row, column for a classic screen, or markdown or master for a who-what-where screen. "

whereE :: IP TableFormSectionE
whereE = reserved "where" *> (TableFormSectionE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> option Nil (entireBlock tableFormOrWhenE))

-- | Parses either a `when`-conditional block of table form items, or a plain table form item.
tableFormOrWhenE :: IP TableFormOrWhenE
tableFormOrWhenE = withPos do
  keyword <- scanIdentifier
  case keyword of
    "when" -> WhenTableFormItem <$> whenTableFormE
    _ -> PlainTableFormE <$> tableFormE

-- | Parses a `when <step> <tableFormItems>` conditional block in a who/what/where section.
whenTableFormE :: IP WhenTableFormE
whenTableFormE = do
  void $ reserved "when"
  condition <- step
  context <- getCurrentContext
  items <- nestedBlock (defer \_ -> tableFormOrWhenE)
  pure $ WhenTableFormE condition context items

--  | Position is just before the keyword 'markdown' or a role identifier.
tableFormE :: IP TableFormE
tableFormE = withPos do
  pos <- getPosition
  -- Markdown right above the TableForm (i.e. above the accordion).
  markdownAboveTableForm <- option Nil (reserved "markdown" *> entireBlock markdownE)
  -- MISSCHIEN VOLGT HIER NIETS.
  roleName <- arcIdentifier
  reserved "master"
  ctxt <- getCurrentContext
  -- We cannot know, at this point, whether the role is Calculated or Enumerated.
  -- Like with the filledBy clause, we assume Enumerated and repair that later.
  perspective <- pure (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ roleName) pos)
  -- Markdown right above the table (inside the accordion on the master part).
  table <- TableE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> tableFormFields perspective false
  reserved "detail"
  -- Markdown right above the form (in the detail part).
  form <- FormE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> tableFormFields perspective true
  pure $ TableFormE markdownAboveTableForm table form

tabE :: IP TabE
tabE = reserved "tab" *> (TabE <$> token.stringLiteral <*> option false (reserved "default" *> pure true) <*> nestedBlock (defer \_ -> screenElementE))

-- | Lower conditional tabs to conditional contents; contextualisation removes empty tabs.
tabOrWhenE :: IP (List TabE)
tabOrWhenE = withPos do
  keyword <- scanIdentifier
  case keyword of
    "when" -> do
      reserved "when"
      condition <- step
      context <- getCurrentContext
      tabs <- concat <$> nestedBlock (defer \_ -> tabOrWhenE)
      pure $ map (\(TabE title isDefault elements) -> TabE title isDefault (singleton $ WhenElement $ WhenE condition context elements)) tabs
    _ -> singleton <$> tabE

rowE :: IP RowE
rowE = reserved "row" *> (RowE <$> nestedBlock (defer \_ -> screenElementE))

columnE :: IP ColumnE
columnE = reserved "column" *> (ColumnE <$> nestedBlock (defer \_ -> screenElementE))

screenElementE :: IP ScreenElement
screenElementE = withPos do
  keyword <- scanIdentifier
  case keyword of
    "row" -> RowElement <$> rowE
    "column" -> ColumnElement <$> columnE
    "table" -> reserved "table" *> (TableElement <$> tableE)
    "form" -> reserved "form" *> (FormElement <$> formE)
    "markdown" -> reserved "markdown" *> (MarkDownElement <$> markdownE)
    "chat" -> reserved "chat" *> (ChatElement <$> chatE)
    "when" -> WhenElement <$> whenE
    "typeaheadfiller" -> reserved "typeaheadfiller" *> (TypeAheadFillerElement <$> typeAheadFillerE)
    "typeaheadform" -> reserved "typeaheadform" *> (TypeAheadFormElement <$> typeAheadFormE)
    -- NOTE: extend message when a new widget is added.
    _ -> fail "Only `row`, `column`, `table`, `form`, `markdown`, `chat`, `when`, `typeaheadfiller`, or `typeaheadform` are allowed here. "

whenE :: IP WhenE
whenE = do
  void $ reserved "when"
  condition <- step
  context <- getCurrentContext
  elements <- nestedBlock (defer \_ -> screenElementE)
  pure $ WhenE condition context elements

widgetCommonFields :: IP WidgetCommonFields
widgetCommonFields = widgetCommonFieldsFor false false

widgetCommonFieldsFor :: Boolean -> Boolean -> IP WidgetCommonFields
widgetCommonFieldsFor isForm isTable = do
  start <- getPosition
  title <- optionMaybe token.stringLiteral
  pos <- getPosition
  roleName <- arcIdentifier
  ctxt <- getCurrentContext
  -- We cannot know, at this point, whether the role is Calculated or Enumerated.
  -- Like with the filledBy clause, we assume Enumerated and repair that later.
  perspective <- pure (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ roleName) pos)
  widgetFieldsBody perspective start title false isForm isTable

-- | Parses a single field constraint entry: a property name followed by optional
-- | line-count and relative column-width sub-constraints.
fieldConstraintE :: IP FieldConstraintE
fieldConstraintE = do
  start <- getPosition
  propertyName <- arcIdentifier
  subConstraints <- nestedBlock fieldSubConstraintItem
  end <- getPosition
  let minLines = findConstraintValue "minLines" subConstraints
  let maxLines = findConstraintValue "maxLines" subConstraints
  let columnWeight = findConstraintValue "columnWeight" subConstraints
  pure { propertyName, minLines, maxLines, columnWeight, start, end }
  where
  fieldSubConstraintItem :: IP (Tuple String Int)
  fieldSubConstraintItem = do
    kw <- reservedIdentifier
    reserved "="
    n <- token.integer
    if kw == "columnWeight" && n <= 0 then fail "columnWeight must be a positive integer"
    else pure (Tuple kw n)

  findConstraintValue :: String -> List (Tuple String Int) -> Maybe Int
  findConstraintValue key = foldl (\acc (Tuple k v) -> if k == key then Just v else acc) Nothing

fillPropertyValueE :: IP FillPropertyValueE
fillPropertyValueE = do
  start <- getPosition
  void $ reserved "fillproperty"
  propertyName <- arcIdentifier
  void $ reserved "from"
  valuesQuery <- step
  end <- getPosition
  pure { propertyName, valuesQuery, start, end }

-- | When `isDetail` is true, `fillfrom` and `typeaheadfillfrom` are rejected: only the master table
-- | offers fillers, so these clauses would silently have no effect in the detail form.
tableFormFields :: RoleIdentification -> Boolean -> IP WidgetCommonFields
tableFormFields perspective isDetail = do
  start <- getPosition
  title <- optionMaybe token.stringLiteral
  widgetFieldsBody perspective start title true isDetail (not isDetail)

-- Display options may occur between ordinary widget clauses.
displayOptions :: Boolean -> Boolean -> IP (List String)
displayOptions isForm isTable =
  if isForm then many (checkIndent *> (reserved' "norolecard" <|> reserved' "noidentifier"))
  else if isTable then many (checkIndent *> reserved' "nocolumntitles")
  else pure Nil

widgetFieldsBody :: RoleIdentification -> ArcPosition -> Maybe String -> Boolean -> Boolean -> Boolean -> IP WidgetCommonFields
widgetFieldsBody perspective start title isTableForm isForm isTable = do
  isIndented' <- isIndented
  protectObject do
    setObject perspective
    if isIndented'
    -- Set the reference position to the indented position following 'master' or 'detail'.
    then withPos do
      optionsBefore <- displayOptions isForm isTable
      if isTableForm && isForm then do
        fillClausePos <- getPosition
        -- Consume the keyword (rather than using lookAhead) so the failure counts as consuming
        -- input and is not swallowed by backtracking in enclosing blocks.
        mFillClause <- optionMaybe ((reserved "fillfrom" *> pure "fillfrom") <|> (reserved "typeaheadfillfrom" *> pure "typeaheadfillfrom"))
        case mFillClause of
          Just keyword -> failWithPosition
            ("`" <> keyword <> "` is not allowed in the `detail` part of a table-form item; move it to the `master` part (directly after an optional `markdown`, before `with`/`without`). Note that a clause at the same indentation as `detail` belongs to `detail`. ")
            (arcPosition2Position fillClausePos)
          Nothing -> pure unit
      else pure unit
      mFillFrom <- optionMaybe (reserved "fillfrom" *> step)
      optionsAfterFill <- displayOptions isForm isTable
      mTypeAheadFillFromRole <- if isTableForm then optionMaybe (reserved "typeaheadfillfrom" *> arcIdentifier) else pure Nothing
      optionsAfterTypeAhead <- displayOptions isForm isTable
      -- Parse at most one selector: either `with …` or `without …`.
      mSelection <- optionMaybe
        ( (Right <$> (reserved "with" *> withPropertiesAndPositions))
            <|>
              (Left <$> (reserved "without" *> withoutProperties))
        )
      let
        withProps = case mSelection of
          Just (Right { selection }) -> Just selection
          _ -> Nothing
        withPropsPositions = case mSelection of
          Just (Right { properties }) -> properties
          _ -> Nil
        withoutProps = case mSelection of
          Just (Left p) -> Just p
          _ -> Nothing
      optionsAfterSelection <- displayOptions isForm isTable
      fillPropertyEntries <- many (checkIndent *> (Tuple <$> fillPropertyValueE <*> displayOptions isForm isTable))
      let fillPropertyValues = fst <$> fillPropertyEntries
      -- The default of parser propertyVerbs has propertyVerbs = Universal and propsOrView = AllProperties!
      -- entireBlock expects the same indentation, i.e. the position taken up after parsing the optional 'without' clause.
      -- This may be outdented! 
      -- Because propertyVerbs always succeeds, we must explicitly check the indentation.
      verbEntries <- many (checkIndent *> (Tuple <$> propertyVerbs <*> displayOptions isForm isTable))
      let withoutVerbs = fst <$> verbEntries
      mroleVerbs <- optionMaybe roleVerbs
      optionsAfterVerbs <- displayOptions isForm isTable
      fieldConstraints <- option Nil (reserved "fields" *> nestedBlock fieldConstraintE)
      optionsAfterFields <- displayOptions isForm isTable
      end <- getPosition
      let
        options = optionsBefore <> optionsAfterFill <> optionsAfterTypeAhead <> optionsAfterSelection
          <> concat (snd <$> fillPropertyEntries)
          <> concat (snd <$> verbEntries)
          <> optionsAfterVerbs
          <> optionsAfterFields
      pure
        { title
        , perspective
        , fillFrom: mFillFrom
        , typeAheadFillFromRole: mTypeAheadFillFromRole
        , fillPropertyValues
        , withProps
        , withPropsPositions
        , withoutProps
        , withoutVerbs
        , roleVerbs: _.roleVerbs <<< unwrap <$> mroleVerbs
        , fieldConstraints
        , noRoleCard: elem "norolecard" options
        , noIdentifier: elem "noidentifier" options
        , noColumnTitles: elem "nocolumntitles" options
        , start
        , end
        }
    else do
      end <- getPosition
      pure
        { title
        , perspective
        , fillFrom: Nothing
        , typeAheadFillFromRole: Nothing
        , fillPropertyValues: Nil
        , withProps: Nothing
        , withPropsPositions: Nil
        , withoutProps: Nothing
        , withoutVerbs: Nil
        , roleVerbs: Nothing
        , fieldConstraints: Nil
        , noRoleCard: false
        , noIdentifier: false
        , noColumnTitles: false
        , start
        , end
        }

formE :: IP FormE
formE = FormE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> widgetCommonFieldsFor true false

tableE :: IP TableE
tableE = TableE <$> option Nil (reserved "markdown" *> nestedBlock markdownE) <*> widgetCommonFieldsFor false true

typeAheadFillerE :: IP TypeAheadFillerE
typeAheadFillerE = TypeAheadFillerE <$> widgetCommonFields

typeAheadFormE :: IP TypeAheadFormE
typeAheadFormE = TypeAheadFormE <$> widgetCommonFieldsFor true false

markdownE :: IP MarkDownE
markdownE = do
  s <- lookAhead step
  start <- getPosition
  case s of
    (Simple (ArcIdentifier pos id)) -> do
      widgetFields <- widgetCommonFields
      condition <- optionMaybe (try (sameOrIndented *> reserved "when") *> arcIdentifier)
      sameOrOutdented'
      end <- getPosition
      pure $ MarkDownPerspective { widgetFields, condition, start, end }
    Simple (Value pos PMarkDown _) -> do
      text <- step
      condition <- optionMaybe (try (sameOrIndented *> reserved "when") *> step)
      context <- getCurrentContext
      sameOrOutdented'
      end <- getPosition
      pure $ MarkDownConstant { text, condition, context, start, end }
    _ -> do
      text <- step
      condition <- optionMaybe (try (sameOrIndented *> reserved "when") *> step)
      context <- getCurrentContext
      sameOrOutdented'
      end <- getPosition
      pure $ MarkDownExpression { text, condition, context, start, end }

chatE :: IP ChatE
chatE = do
  -- We cannot know, at this point, whether the role is Calculated or Enumerated.
  -- Like with the filledBy clause, we assume Enumerated and repair that later.
  ctxt <- getCurrentContext
  start <- getPosition
  roleName <- arcIdentifier
  chatRole <- pure (ExplicitRole ctxt (ENR $ EnumeratedRoleType $ roleName) start)
  messagesProperty <- reserved "messages" *> arcIdentifier
  mediaProperty <- reserved "media" *> arcIdentifier
  end <- getPosition
  pure $ ChatE { chatRole, messagesProperty, mediaProperty, start, end }
