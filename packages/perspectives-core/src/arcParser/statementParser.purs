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

module Perspectives.Parsing.Arc.Statement where

import Control.Alt ((<|>))
import Data.Array (fromFoldable)
import Data.List (List(..), many)
import Data.Maybe (Maybe(..), isJust)
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple (Tuple(..))
import Parsing (fail)
import Parsing.Combinators (lookAhead, manyTill, option, optionMaybe, sepBy, (<?>))
import Parsing.Indent.Monadic (indented', withPos)
import Perspectives.Parsing.Arc.Expression (parseLetVariableName, step)
import Perspectives.Parsing.Arc.Expression.AST (Step, VarBinding(..))
import Perspectives.Parsing.Arc.Identifiers (arcIdentifier, reserved)
import Perspectives.Parsing.Arc.IndentParser (IP, getPosition, outdented', sameOrOutdented')
import Perspectives.Parsing.Arc.Statement.AST (Assignment(..), AssignmentOperator(..), LetABinding(..), LetStep(..), StatementStage, Statements(..))
import Perspectives.Parsing.Arc.Token (reservedIdentifier, token, twoReservedWords)
import Prelude (bind, discard, pure, ($), (*>), (<$>), (<*), (<*>), (<>), (>>=))

assignment :: IP Assignment
assignment = isPropertyAssignment >>=
  if _ then propertyAssignment
  else roleAssignment

roleAssignment :: IP Assignment
roleAssignment = do
  keyword <- lookAhead reservedIdentifier <?> "Expected remove, create, create_, move, bind, bind_, delete, callEffect, callDestructiveEffect, runContextAction or runRoleAction. "
  case keyword of
    "remove" -> do
      (Tuple first second) <- twoReservedWords
      case first, second of
        "remove", "role" -> roleRemoval
        "remove", "context" -> contextRemoval
        "remove", "filler" -> removeFiller
        "remove", "as" -> removeAsFiller
        _, _ -> reserved "remove" *> fail "Expected 'role', 'context', 'filler', or 'as' after 'remove'. "
    "move" -> move
    "bind" -> bind'
    "bind_" -> bind_
    "delete" -> do
      (Tuple first second) <- twoReservedWords
      case first, second of
        "delete", "role" -> roleDeletion
        "delete", "context" -> contextDeletion
        _, _ -> reserved "delete" *> fail "Expected 'role' or 'context' after 'delete'. "
    "callEffect" -> callEffect
    "callDestructiveEffect" -> callDestructiveEffect
    "runContextAction" -> runContextActionP
    "runRoleAction" -> runRoleActionP
    "create" -> do
      (Tuple first second) <- twoReservedWords
      case first, second of
        "create", "role" -> roleCreation
        "create", "context" -> createContext
        _, _ -> reserved "create" *> fail "Expected 'role' or 'context' after 'create'. "
    "create_" -> do
      (Tuple first second) <- twoReservedWords
      case first, second of
        "create_", "context" -> createContext_
        _, _ -> reserved "create_" *> fail "Expected 'context' after 'create_'."
    s -> fail ("Expected remove, create, create_, move, bind, bind_, delete, callDestructiveEffect, callEffect, runContextAction or runRoleAction but found '" <> s <> "'. ")

roleRemoval :: IP Assignment
roleRemoval = do
  start <- getPosition
  reserved "remove"
  reserved "role"
  roleExpression <- step
  end <- getPosition
  pure $ RemoveRole { start, end, roleExpression }

-- remove context [locally] <roleExpression>
contextRemoval :: IP Assignment
contextRemoval = do
  start <- getPosition
  reserved "remove"
  reserved "context"
  locally <- isJust <$> optionMaybe (reserved "locally")
  roleExpression <- step
  end <- getPosition
  pure $
    if locally then RemoveContextLocally { start, end, roleExpression }
    else RemoveContext { start, end, roleExpression }

roleCreation :: IP Assignment
roleCreation = do
  start <- getPosition
  roleIdentifier <- reserved "create" *> reserved "role" *> arcIdentifier
  localName <- optionMaybe (reserved "named" *> step)
  -- Check indentiation to prevent confusion of 'in' with the 'in' of the letA.
  contextExpression <- optionMaybe (indented' *> reserved "in" *> step)
  end <- getPosition
  pure $ CreateRole { start, end, roleIdentifier, localName, contextExpression }

-- createContext ContextType [bound to RoleType] [in <contextExpression>]
createContext :: IP Assignment
createContext = withPos do
  start <- getPosition
  contextTypeIdentifier <- reserved "create" *> reserved "context" *> arcIdentifier
  localName <- optionMaybe (reserved "named" *> step)
  roleTypeIdentifier <- optionMaybe (reserved "bound" *> reserved "to" *> arcIdentifier)
  -- Check indentiation to prevent confusion of 'in' with the 'in' of the letA.
  contextExpression <- optionMaybe (indented' *> reserved "in" *> step)
  end <- getPosition
  pure $ CreateContext { start, end, contextTypeIdentifier, localName, roleTypeIdentifier, contextExpression }

-- createContext_ ContextType bound to <roleExpression>
createContext_ :: IP Assignment
createContext_ = do
  start <- getPosition
  contextTypeIdentifier <- reserved "create_" *> reserved "context" *> arcIdentifier
  localName <- optionMaybe (reserved "named" *> step)
  roleExpression <- reserved "bound" *> reserved "to" *> step
  end <- getPosition
  pure $ CreateContext_ { start, end, contextTypeIdentifier, localName, roleExpression }

move :: IP Assignment
move = do
  start <- getPosition
  roleExpression <- (reserved "move" *> step)
  contextExpression <- optionMaybe (reserved "to" *> step)
  end <- getPosition
  pure $ Move { start, end, roleExpression, contextExpression }

bind' :: IP Assignment
bind' = do
  start <- getPosition
  bindingExpression <- (reserved "bind" *> step)
  roleIdentifier <- reserved "to" *> arcIdentifier
  contextExpression <- optionMaybe (reserved "in" *> step)
  end <- getPosition
  pure $ Bind { start, end, bindingExpression, roleIdentifier, contextExpression }

bind_ :: IP Assignment
bind_ = do
  start <- getPosition
  bindingExpression <- (reserved "bind_" *> step)
  binderExpression <- reserved "to" *> step
  end <- getPosition
  pure $ Bind_ { start, end, bindingExpression, binderExpression }

-- remove filler of <filled-role-expression>  →  RemoveFiller (UQD)
-- remove filler <filler-role-expression> from <filled-role-expression>  →  RemoveFillerWith (BQD)
removeFiller :: IP Assignment
removeFiller = do
  start <- getPosition
  reserved "remove"
  reserved "filler"
  hasOf <- isJust <$> optionMaybe (reserved "of")
  if hasOf then do
    filledExpression <- step
    end <- getPosition
    pure $ RemoveFiller { start, end, filledExpression }
  else do
    fillerExpression <- step
    filledExpression <- reserved "from" *> step
    end <- getPosition
    pure $ RemoveFillerWith { start, end, fillerExpression, filledExpression }

-- remove as filler of <RoleType> <filler-role-expression>  →  RemoveAsFillerOfType (UQD)
-- remove as filler <filler-role-expression>  →  RemoveAsFiller (UQD)
removeAsFiller :: IP Assignment
removeAsFiller = do
  start <- getPosition
  reserved "remove"
  reserved "as"
  reserved "filler"
  hasOf <- isJust <$> optionMaybe (reserved "of")
  if hasOf then do
    roleIdentifier <- arcIdentifier
    fillerExpression <- step
    end <- getPosition
    pure $ RemoveAsFillerOfType { start, end, roleIdentifier, fillerExpression }
  else do
    fillerExpression <- step
    end <- getPosition
    pure $ RemoveAsFiller { start, end, fillerExpression }

isPropertyAssignment :: IP Boolean
isPropertyAssignment = do
  keyword <- option "" (lookAhead reservedIdentifier)
  case keyword of
    "delete" -> do
      (Tuple _ second) <- twoReservedWords
      case second of
        "property" -> pure true
        _ -> pure false
    "create" -> do
      (Tuple _ second) <- twoReservedWords
      case second of
        "file" -> pure true
        _ -> pure false
    _ -> isJust <$> optionMaybe (lookAhead (arcIdentifier *> assignmentOperator))

-- keyword <- option "" (lookAhead reservedIdentifier)
-- case keyword of
--   "delete" -> pure true
--   otherwise -> isJust <$> optionMaybe (lookAhead (arcIdentifier *> assignmentOperator))

propertyAssignment :: IP Assignment
propertyAssignment = do
  keyword <- option "" (lookAhead reservedIdentifier)
  case keyword of
    "delete" -> propertyDeletion
    "create" -> fileCreation
    _ -> propertyAssignment'
  where
  propertyAssignment' :: IP Assignment
  propertyAssignment' = do
    start <- getPosition
    propertyIdentifier <- arcIdentifier
    op <- assignmentOperator
    val <- step
    end <- getPosition
    roleExpression <- optionMaybe (reserved "for" *> step)
    pure $ PropertyAssignment { start, end, propertyIdentifier, operator: op, valueExpression: val, roleExpression }

  propertyDeletion :: IP Assignment
  propertyDeletion = do
    start <- getPosition
    reserved "delete"
    reserved "property"
    propertyIdentifier <- arcIdentifier
    roleExpression <- optionMaybe (reserved "from" *> step)
    end <- getPosition
    pure $ DeleteProperty { start, end, propertyIdentifier, roleExpression }

  -- create file "myModel.arc" as "text/arc" in Model [for origin]
  --    "domain ..."
  fileCreation :: IP Assignment
  fileCreation = do
    start <- getPosition
    reserved "create"
    reserved "file"
    fileNameExpression <- step
    mimeType <- reserved "as" *> parseMimeType
    propertyIdentifier <- reserved "in" *> arcIdentifier
    roleExpression <- optionMaybe (reserved "for" *> step)
    -- next line, indented
    contentExpression <- indented' *> step
    end <- getPosition
    pure $ CreateFile
      { start
      , end
      , fileNameExpression
      , mimeType
      , propertyIdentifier
      , roleExpression
      , contentExpression
      }
    where
    fileRegex :: Regex
    fileRegex = unsafeRegex "^[^\\./]+\\.[^\\./]+$" noFlags

    mimeRegex :: Regex
    mimeRegex = unsafeRegex "^[^\\./]+/[^\\./]+$" noFlags

    parseMimeType :: IP String
    parseMimeType = do
      m <- token.stringLiteral
      case match mimeRegex m of
        Nothing -> fail ("The string '" <> m <> "' is not a valid text MIME type. ")
        Just _ -> pure m

assignmentOperator :: IP AssignmentOperator
assignmentOperator =
  (DeleteFrom <$> (getPosition <* token.reservedOp "=-"))
    <|>
      (AddTo <$> (getPosition <* token.reservedOp "=+"))
    <|>
      ( (Set <$> (getPosition <* token.reservedOp "="))
      ) <?> "=, =+, =-. "

roleDeletion :: IP Assignment
roleDeletion = do
  start <- getPosition
  reserved "delete"
  reserved "role"
  roleIdentifier <- arcIdentifier
  contextExpression <- optionMaybe (reserved "from" *> step)
  end <- getPosition
  pure $ DeleteRole { start, end, roleIdentifier, contextExpression }

contextDeletion :: IP Assignment
contextDeletion = do
  start <- getPosition
  reserved "delete"
  reserved "context"
  reserved "bound"
  reserved "to"
  contextRoleIdentifier <- arcIdentifier
  contextExpression <- optionMaybe (reserved "from" *> step)
  end <- getPosition
  pure $ DeleteContext { start, end, contextRoleIdentifier, contextExpression }

callEffect :: IP Assignment
callEffect = do
  start <- getPosition
  effectName <- reserved "callEffect" *> arcIdentifier
  arguments <- token.symbol "(" *>
    ( ((token.symbol ")") *> pure Nil)
        <|>
          do
            first <- step
            -- By using manyTill we get the error messages inside arguments to the end user.
            -- sepBy would hide them.
            rest <- manyTill (token.comma *> step) (token.symbol ")")
            pure (Cons first rest)
    )
  end <- getPosition
  pure $ ExternalEffect { start, end, effectName, arguments: (fromFoldable arguments) }

callDestructiveEffect :: IP Assignment
callDestructiveEffect = do
  start <- getPosition
  effectName <- reserved "callDestructiveEffect" *> arcIdentifier
  arguments <- token.symbol "(" *>
    ( ((token.symbol ")") *> pure Nil)
        <|>
          do
            first <- step
            -- By using manyTill we get the error messages inside arguments to the end user.
            -- sepBy would hide them.
            rest <- manyTill (token.comma *> step) (token.symbol ")")
            pure (Cons first rest)
    )
  end <- getPosition
  pure $ ExternalDestructiveEffect { start, end, effectName, arguments: (fromFoldable arguments) }

-- | runContextAction <ArcIdentifier> for <ArcIdentifier> in <step>
runContextActionP :: IP Assignment
runContextActionP = do
  start <- getPosition
  actionIdentifier <- reserved "runContextAction" *> arcIdentifier
  arguments <- actionArguments
  userRoleIdentifier <- reserved "for" *> arcIdentifier
  contextExpression <- reserved "in" *> step
  end <- getPosition
  pure $ RunContextAction { start, end, actionIdentifier, arguments, userRoleIdentifier, contextExpression }

-- | runRoleAction <ArcIdentifier> for <ArcIdentifier> on <step> in <step>
runRoleActionP :: IP Assignment
runRoleActionP = do
  start <- getPosition
  actionIdentifier <- reserved "runRoleAction" *> arcIdentifier
  arguments <- actionArguments
  userRoleIdentifier <- reserved "for" *> arcIdentifier
  objectExpression <- reserved "on" *> step
  contextExpression <- reserved "in" *> step
  end <- getPosition
  pure $ RunRoleAction { start, end, actionIdentifier, arguments, userRoleIdentifier, objectExpression, contextExpression }

actionArguments :: IP (Array Step)
actionArguments = option [] $
  token.symbol "(" *> (fromFoldable <$> sepBy step token.comma) <* token.symbol ")"

-- | A let with assignments: letA <binding>+ in <assignment>+.
letWithAssignment :: IP LetStep
letWithAssignment = withPos do
  start <- getPosition
  -- bindings <- reserved "letA" *> nestedBlock letABinding
  bindings <- reserved "letA" *> withPos (manyTill letABinding outdented')
  stages <- reserved "in" *> stagedAssignments
  end <- getPosition
  pure $ LetStep { start, end, bindings: fromFoldable bindings, stages }

-- | A plain statement block can have settlement stages without introducing bindings.
-- | Keep single-stage blocks unchanged; reuse LetStep for multi-stage execution.
stagedStatements :: IP Statements
stagedStatements = withPos do
  start <- getPosition
  stages <- stagedAssignments
  end <- getPosition
  pure $ case stages of
    [ stage ] -> Statements stage
    _ -> Let $ LetStep { start, end, bindings: [], stages }

stagedAssignments :: IP (Array StatementStage)
stagedAssignments = do
  firstStage <- assignmentStage
  rest <- many (reserved "once" *> reserved "settled" *> indented' *> assignmentStage)
  pure $ fromFoldable (Cons firstStage rest)

assignmentStage :: IP StatementStage
assignmentStage = fromFoldable <$> withPos (manyTill assignment (lookAhead (reserved "once" *> reserved "settled") <|> outdented'))

letABinding :: IP LetABinding
letABinding = do
  varName <- parseLetVariableName
  _ <- token.reservedOp "<-" <?> "Expected '<-' after letA variable name. "
  (Tuple first second) <- twoReservedWords
  case first, second of
    "create", "role" -> Stat <$> pure varName <*> roleCreation
    "create", "context" -> Stat <$> pure varName <*> createContext
    _, _ -> do
      -- We must parse the entire expression. So after parsing the position is either equal to the starting position,
      -- or indented to the left (outdented).
      me <- optionMaybe (step <* sameOrOutdented')
      case me of
        Nothing -> fail "Expected `create role` or `create context` or a functional expression here. "
        Just e -> pure $ Expr (VarBinding varName e)
