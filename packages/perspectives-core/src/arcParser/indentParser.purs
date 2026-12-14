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

module Perspectives.Parsing.Arc.IndentParser
  ( ArcParser
  , ArcParserState
  , IP
  , arcPosition2Position
  , ensureNoTabs
  , entireBlock
  , entireBlock1
  , get'
  , getArcParserState
  , getCurrentContext
  , getCurrentState
  , getObject
  , getPosition
  , getStateIdentifier
  , getSubject
  , inSubContext
  , initialArcParserState
  , isEof
  , isIndented
  , isNextLine
  , isSameOrIndented
  , modifyArcParserState
  , nestedBlock
  , nextLine
  , onSameLine
  , optionalNestedBlock
  , outdented'
  , position2ArcPosition
  , protectLabel
  , protectObject
  , protectOnEntry
  , protectOnExit
  , protectSubject
  , put'
  , recordIdentityAnnotation
  , runIndentParser
  , runIndentParserWithIdentityAnnotations
  , sameOrOutdented'
  , setLabel
  , setObject
  , setOnEntry
  , setOnExit
  , setSourceLine
  , setSubject
  , sourceColumn
  , sourceLine
  , unlessOutdented
  , upperLeft
  , withArcParserState
  , withEntireBlock
  ) where

import Prim.Row

import Control.Alt (void, (<|>))
import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.State (StateT, evalStateT, lift, modify, runStateT)
import Control.Monad.State.Trans (get, put)
import Data.Either (Either)
import Data.Array (fromFoldable, nubByEq, reverse) as Array
import Data.List (List(..), many, singleton, some)
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), indexOf)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff)
import Parsing (ParseError, ParseState(..), fail, getParserT, runParserT, Position)
import Parsing.Indent.Monadic (IndentParser, checkIndent, runIndent, sameLine, withPos)
import Parsing.String (eof)
import Perspectives.Parsing.Arc.AST (IdentityAnnotationE, RoleIdentification, StateSpecification(..), StateTransitionE(..))
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..))
import Prelude (class Monad, Unit, bind, discard, flip, not, pure, show, unit, ($), (&&), (*>), (<), (<*), (<<<), (<=), (<>), (==), (>), (>>=), (||), (>=), (<$>))
import Record (get, set) as Record
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

-- type IndentParser m s a = ParserT s (StateT Position m) a
-- type IP a = IndentParser Identity String a

-- | The StateIdentifier holds a fully qualified context name directly after parsing the
-- | context declaration.
-- | Directly after parsing the state declaration, the StateIdentifier holds a fully qualified name
-- | consisting of the surrounding context name and the state identifier given in the declaration.
-- | (if we allow States to be nested, their names will be nested, too, providing a kind of scope).
-- | Subject may be a qualified name (from the role declaration). However, it may also be unqualified or partly
-- | qualified (from the "perspective of" expression).
-- type ArcParserState =
--   { subject :: Maybe Step
--   , object :: Maybe Step
--   , state :: StateDeterminant
--   , onEntry :: Maybe StateTransitionE
--   , onExit :: Maybe StateTransitionE
--   }

type ArcParserState =
  { currentContext :: ContextType
  -- TODO. #7 subject in ArcParserState is always an ExplicitRole.
  , subject :: Maybe RoleIdentification
  , object :: Maybe RoleIdentification
  , state :: StateSpecification
  , onEntry :: Maybe StateTransitionE
  , onExit :: Maybe StateTransitionE
  -- Identity annotations survive leaving a scope, but not backtracking out of it.
  , identityAnnotations :: List IdentityAnnotationE
  }

type ArcParser = StateT ArcParserState Aff

-- IP a :: ParserT String (StateT Position ArcParser) a
type IP a = IndentParser ArcParser String a

initialArcParserState :: ArcParserState
initialArcParserState =
  { currentContext: ContextType ""
  , subject: Nothing
  , object: Nothing
  , state: ContextState (ContextType "") Nothing
  , onEntry: Nothing
  , onExit: Nothing
  , identityAnnotations: Nil
  }

getArcParserState :: IP ArcParserState
getArcParserState = lift $ lift $ get

modifyArcParserState :: (ArcParserState -> ArcParserState) -> IP ArcParserState
modifyArcParserState f = lift $ lift $ modify f

-- Parser backtracking resets input but not this underlying state transformer.
withScopedArcParserState
  :: forall a
   . (ArcParserState -> ArcParserState)
  -> (ArcParserState -> ArcParserState -> ArcParserState)
  -> IP a
  -> IP a
withScopedArcParserState update restore parser = do
  oldState <- getArcParserState
  void $ modifyArcParserState update
  result <- catchError parser \err -> do
    void $ modifyArcParserState \current -> (restore oldState current) { identityAnnotations = oldState.identityAnnotations }
    throwError err
  void $ modifyArcParserState \current -> (restore oldState current) { identityAnnotations = current.identityAnnotations }
  pure result

getCurrentContext :: IP ContextType
getCurrentContext = getArcParserState >>= pure <<< _.currentContext

getCurrentState :: IP StateSpecification
getCurrentState = getArcParserState >>= pure <<< _.state

getObject :: IP RoleIdentification
getObject = getArcParserState >>= \{ object } -> case object of
  Nothing -> fail "No object is in scope. "
  Just o -> pure o

getSubject :: IP RoleIdentification
getSubject = getArcParserState >>= \{ subject } -> case subject of
  Nothing -> fail "No subject is in scope. "
  Just s -> pure s

inSubContext :: forall a. String -> IP a -> IP a
inSubContext subContextName =
  withScopedArcParserState
    ( \s -> s
        { currentContext = case unwrap s.currentContext of
            "" -> ContextType subContextName
            m -> ContextType (m <> "$" <> subContextName)
        }
    )
    (\oldState _ -> oldState)

withArcParserState :: forall a. StateSpecification -> IP a -> IP a
withArcParserState stateDeterminant =
  withScopedArcParserState
    (\s -> s { state = stateDeterminant })
    (\oldState _ -> oldState)

getStateIdentifier :: IP StateSpecification
getStateIdentifier = getArcParserState >>= pure <<< _.state

setLabel
  :: forall a l r'
   . IsSymbol l
  => Cons l (Maybe a) r'
       ( currentContext :: ContextType
       , subject :: Maybe RoleIdentification
       , object :: Maybe RoleIdentification
       , state :: StateSpecification
       , onEntry :: Maybe StateTransitionE
       , onExit :: Maybe StateTransitionE
       , identityAnnotations :: List IdentityAnnotationE
       )
  => Proxy l
  -> a
  -> IP Unit
setLabel l newValue = do
  (oldValue :: Maybe a) <- getArcParserState >>= pure <<< Record.get l
  if isNothing oldValue then void $ modifyArcParserState \s -> Record.set l (Just newValue) s
  else do
    -- log ("failing in setLabel with " <> reflectSymbol l)
    fail (reflectSymbol l <> " is already specified in the context. ")

-- | Referring to the lexical analysis of the source text,
-- | sets the current user (the user having a perspective).
-- | 'subject' is a misnomer: it should be 'user', i.e. setUser.
setSubject :: RoleIdentification -> IP Unit
setSubject = setLabel (Proxy :: Proxy "subject")

-- | Referring to the lexical analysis of the source text,
-- | sets the current object (the object of the perspective).
setObject :: RoleIdentification -> IP Unit
setObject = setLabel (Proxy :: Proxy "object")

protectLabel
  :: forall a l r' b
   . IsSymbol l
  => Cons l (Maybe a) r'
       ( currentContext :: ContextType
       , subject :: Maybe RoleIdentification
       , object :: Maybe RoleIdentification
       , state :: StateSpecification
       , onEntry :: Maybe StateTransitionE
       , onExit :: Maybe StateTransitionE
       , identityAnnotations :: List IdentityAnnotationE
       )
  => Proxy l
  -> IP b
  -> IP b
protectLabel l =
  withScopedArcParserState
    (Record.set l Nothing)
    (\oldState currentState -> Record.set l (Record.get l oldState) currentState)

protectSubject :: forall a. IP a -> IP a
protectSubject = protectLabel (Proxy :: Proxy "subject")

protectObject :: forall a. IP a -> IP a
protectObject = protectLabel (Proxy :: Proxy "object")

protectOnEntry :: forall a. IP a -> IP a
protectOnEntry = protectLabel (Proxy :: Proxy "onEntry")

protectOnExit :: forall a. IP a -> IP a
protectOnExit = protectLabel (Proxy :: Proxy "onExit")

-- | Stores a fully qualified state identifier.
setOnEntry :: StateSpecification -> IP Unit
setOnEntry stateId = do
  { onEntry } <- getArcParserState
  if isNothing onEntry then void $ modifyArcParserState \s -> s { onEntry = Just (Entry stateId) }
  else fail "on entry is already specified. "

-- | Stores a fully qualified state identifier.
setOnExit :: StateSpecification -> IP Unit
setOnExit stateId = do
  { onExit } <- getArcParserState
  if isNothing onExit then void $ modifyArcParserState \s -> s { onExit = Just (Exit stateId) }
  else fail "on exit is already specified. "

-- | Apply a parser, keeping only the parsed result.
runIndentParser :: forall a. String -> IP a -> Aff (Either ParseError a)
runIndentParser s p = flip evalStateT initialArcParserState (runIndent (runParserT s p))

-- | Apply a parser and also return the identity annotations, in source order.
-- | ArcPosition equality ignores positions, so duplicates are detected on the raw positions.
runIndentParserWithIdentityAnnotations :: forall a. String -> IP a -> Aff (Tuple (Either ParseError a) (Array IdentityAnnotationE))
runIndentParserWithIdentityAnnotations s p = do
  Tuple result state <- flip runStateT initialArcParserState (runIndent (runParserT s p))
  pure $ Tuple result (Array.nubByEq (\a b -> unwrap a.start == unwrap b.start) (Array.reverse (Array.fromFoldable state.identityAnnotations)))

recordIdentityAnnotation :: IdentityAnnotationE -> IP Unit
recordIdentityAnnotation annotation = void $ modifyArcParserState \s -> s { identityAnnotations = Cons annotation s.identityAnnotations }

onSameLine :: forall m s a. Monad m => IndentParser m s a -> IndentParser m s a
onSameLine p = withPos (p <* sameLine)

-- | Returns the position as recorded in `ParseState`
-- type IP a = IndentParser ArcParser String a
-- IP a :: ParserT String (StateT Position ArcParser) a
-- type ArcParser = StateT ArcParserState Aff
-- IP a :: ParserT String (StateT Position (StateT ArcParserState Aff )) a
-- data ParseState s = ParseState s Position Boolean

getPosition :: IP ArcPosition
-- getPosition = gets \(ParseState _ pos _) -> position2ArcPosition pos
getPosition = (\(ParseState _ pos _) -> position2ArcPosition pos) <$> getParserT

-- | Returns the position as recorded by the IndentParser.
get' :: IP ArcPosition
get' = do
  g <- lift get
  pure $ position2ArcPosition g

-- | Records the position with the IndentParser.
put' :: ArcPosition -> IP Unit
put' p = lift (put $ arcPosition2Position p)

upperLeft :: ArcPosition
upperLeft = ArcPosition { line: 0, column: 0 }

arcPosition2Position :: ArcPosition -> Position
arcPosition2Position = unsafeCoerce

position2ArcPosition :: Position -> ArcPosition
position2ArcPosition = unsafeCoerce

data BlockRequirement = BlockMayBeEmpty | BlockMustBeNonEmpty

-- | `withBlock f a p` parses `a`
-- | followed by an indented block of `p` (possibly none), where the entire block must have been
-- | consumed, combining them with `f`.
withEntireBlock :: forall a b c. (a -> List b -> c) -> IP a -> IP b -> IP c
withEntireBlock f a p = withPos $ do
  r1 <- a
  startsBlock <- indentedOnNextLine
  r2 <- if startsBlock then entireBlock1 p else pure Nil
  pure (f r1 r2)

-- | Parses a block of lines at the same indentation level with pr.
-- | All lines at that level, or until the end of file, must be consumed by pr.
-- | If a line is reached that cannot be parsed by pr, fails with the message generated by pr.
-- | Notice that if pr succeeds without consuming anything, entireBlock also succeeds without consuming anything.
-- | Also, if pr fails but consumes input and leaves the parser position to the left of the reference, the entire block
-- | succeeds.
entireBlock :: forall x. IP x -> IP (List x)
entireBlock = parseBlock BlockMayBeEmpty

-- | Applies parser `p` iff the current location of the parser is not outdented with respect
-- | to the reference position stored previously by the IndentParser (and the end of the input
-- | has not been reached). Otherwise returns a.
unlessOutdented :: forall a. IP a -> a -> IP a
unlessOutdented p a = do
  (indentParserPosition :: ArcPosition) <- get'
  (parserPosition :: ArcPosition) <- getPosition
  if
    sourceColumn parserPosition < sourceColumn indentParserPosition &&
      sourceLine parserPosition > sourceLine indentParserPosition then pure a
  else (eof *> pure a <|> p)

-- | Parses a block of lines at the same indentation level with pr, at least one line.
-- | All lines at that level, or until the end of file, must be consumed by pr.
-- | If a line is reached that cannot be parsed by pr, fails with the message generated by pr.
-- | Notice that if pr succeeds without consuming anything, entireBlock1 also succeeds without consuming anything.
-- | Also, if pr fails but consumes input and leaves the parser position to the left of the reference, the entire block
-- | succeeds.
entireBlock1 :: forall x. IP x -> IP (List x)
entireBlock1 = parseBlock BlockMustBeNonEmpty

parseBlock :: forall x. BlockRequirement -> IP x -> IP (List x)
parseBlock requirement pr = withPos do
  entries <- case requirement of
    BlockMayBeEmpty -> many (checkIndent *> pr)
    BlockMustBeNonEmpty -> some (checkIndent *> pr)
  unlessOutdented (pr >>= pure <<< singleton) entries

indentedOnNextLine :: IP Boolean
indentedOnNextLine = do
  indented <- isIndented
  nextLine' <- isNextLine
  pure (indented && nextLine')

-- | If the current position is on a line below and to the right of the reference point,
-- | p must succeed at least once and must parse all lines until the current position is
-- | outdented with respect to the reference point.
-- | If p fails, nestedBlock fails.
-- | If the current position is on the same line or not indented, succeeds with Nil.
nestedBlock :: forall x. IP x -> IP (List x)
nestedBlock p = do
  startsBlock <- indentedOnNextLine
  if startsBlock then entireBlock1 p
  else pure Nil

optionalNestedBlock :: forall x. IP x -> IP (List x)
optionalNestedBlock p = do
  startsBlock <- indentedOnNextLine
  if startsBlock then entireBlock p
  else pure Nil

-- | True iff the Parser Position is further to the right than the reference position.
-- NOTE: this is the same as Parsing.Indent.indented' but returns a Boolean.
isIndented :: IP Boolean
isIndented = do
  (indentParserPosition :: ArcPosition) <- get'
  (parserPosition :: ArcPosition) <- getPosition
  pure $ not (sourceColumn parserPosition <= sourceColumn indentParserPosition)

isSameOrIndented :: IP Boolean
isSameOrIndented = do
  -- The stored position.
  (indentParserPosition :: ArcPosition) <- get'
  -- The current position.
  (parserPosition :: ArcPosition) <- getPosition
  pure
    ( (not (sourceColumn parserPosition <= sourceColumn indentParserPosition)) ||
        (sourceLine parserPosition == sourceLine indentParserPosition)
    )

-- | Parses only when outdented with respect to the level of reference, but does not change internal state
outdented' :: IP Unit
outdented' = do
  -- The stored position.
  indentParserPosition <- get'
  -- The current position.
  parserPosition <- getPosition
  if (sourceColumn parserPosition >= sourceColumn indentParserPosition) then fail "not outdented. " else pure unit

-- | Parses only when the same or outdented with respect to the level of reference, but does not change internal state
sameOrOutdented' :: IP Unit
sameOrOutdented' = do
  -- The stored position.
  indentParserPosition <- get'
  -- The current position.
  parserPosition <- getPosition
  isEndOfFile <- isEof
  -- fail when indented.
  if (sourceColumn parserPosition > sourceColumn indentParserPosition && not isEndOfFile) then fail "Expected the line to end at this position and then continue in the same column on the next line, or indented, or that we have reached the end of the file. Maybe could not parse the rest of the line? At " else pure unit

isNextLine :: IP Boolean
isNextLine = do
  (indentParserPosition :: ArcPosition) <- get'
  (parserPosition :: ArcPosition) <- getPosition
  pure (sourceLine parserPosition > sourceLine indentParserPosition)

sourceColumn :: ArcPosition -> Int
sourceColumn (ArcPosition { line: _, column: c }) = c

sourceLine :: ArcPosition -> Int
sourceLine (ArcPosition { line: l, column: _ }) = l

setSourceLine :: ArcPosition -> Int -> ArcPosition
setSourceLine (ArcPosition { line: _, column: c }) l = ArcPosition { line: l, column: c }

-- | Parses only on lines that are lower than the reference (unless the end of the input stream has been reached).
nextLine :: IP Unit
nextLine = do
  pos <- getPosition
  s <- get'
  if sourceLine pos > sourceLine s then pure unit else (eof <|> fail "not on the next line. ")

ensureNoTabs :: IP Unit
ensureNoTabs = do
  input <- (\(ParseState input _ _) -> input) <$> getParserT
  case indexOf (Pattern "\t") input of
    Nothing -> pure unit
    Just pos -> fail $ "Tab found at string position " <> (show pos) <> ". Remove all tabs as they confuse the index computation, leading to errors in parsing your model. "

isEof :: IP Boolean
isEof = eof *> pure true <|> pure false
