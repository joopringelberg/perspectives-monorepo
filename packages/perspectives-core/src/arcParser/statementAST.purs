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

-- | An Abstract Syntax Tree data model for Perspectives statements.

module Perspectives.Parsing.Arc.Statement.AST where

import Prelude

import Data.Eq.Generic (genericEq)
import Data.Foldable (intercalate)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), isNothing)
import Data.Show.Generic (genericShow)
import Perspectives.Parsing.Arc.Expression.AST (Step, VarBinding)
import Perspectives.Parsing.Arc.Position (ArcPosition)
import Perspectives.Utilities (class PrettyPrint, prettyPrint')

type StatementStage = Array Assignment

type StatementPlan = Array StatementStage

data Statements = Let LetStep | Statements StatementStage

newtype LetStep = LetStep { start :: ArcPosition, end :: ArcPosition, bindings :: Array LetABinding, stages :: StatementPlan }

data LetABinding = Expr VarBinding | Stat String Assignment

data AssignmentOperator
  = Set ArcPosition
  | AddTo ArcPosition
  | DeleteFrom ArcPosition

type WithTextRange f = { start :: ArcPosition, end :: ArcPosition | f }

data Assignment
  = RemoveRole (WithTextRange (roleExpression :: Step))
  | RemoveContext (WithTextRange (roleExpression :: Step))
  | RemoveContextLocally (WithTextRange (roleExpression :: Step))
  | CreateRole (WithTextRange (roleIdentifier :: String, localName :: Maybe Step, contextExpression :: Maybe Step))
  | CreateContext (WithTextRange (contextTypeIdentifier :: String, localName :: Maybe Step, roleTypeIdentifier :: Maybe String, contextExpression :: Maybe Step))
  | CreateContext_ (WithTextRange (contextTypeIdentifier :: String, localName :: Maybe Step, roleExpression :: Step))
  | CreateFile (WithTextRange (fileNameExpression :: Step, mimeType :: String, propertyIdentifier :: String, roleExpression :: Maybe Step, contentExpression :: Step))
  | Move (WithTextRange (roleExpression :: Step, contextExpression :: Maybe Step))
  | Bind (WithTextRange (bindingExpression :: Step, roleIdentifier :: String, contextExpression :: Maybe Step))
  | Bind_ (WithTextRange (bindingExpression :: Step, binderExpression :: Step))
  | RemoveAsFillerOfType (WithTextRange (roleIdentifier :: String, fillerExpression :: Step))
  | RemoveAsFiller (WithTextRange (fillerExpression :: Step))
  | RemoveFiller (WithTextRange (filledExpression :: Step))
  | RemoveFillerWith (WithTextRange (fillerExpression :: Step, filledExpression :: Step))
  | DeleteRole (WithTextRange (roleIdentifier :: String, contextExpression :: Maybe Step))
  | DeleteContext (WithTextRange (contextRoleIdentifier :: String, contextExpression :: Maybe Step))
  | DeleteProperty (WithTextRange (propertyIdentifier :: String, roleExpression :: Maybe Step))
  | PropertyAssignment (WithTextRange (propertyIdentifier :: String, operator :: AssignmentOperator, valueExpression :: Step, roleExpression :: Maybe Step))
  | ExternalEffect (WithTextRange (effectName :: String, arguments :: (Array Step)))
  | ExternalDestructiveEffect (WithTextRange (effectName :: String, arguments :: (Array Step)))
  -- | runContextAction <ArcIdentifier> for <userRoleIdentifier> in <contextExpression>
  | RunContextAction (WithTextRange (actionIdentifier :: String, arguments :: Array Step, userRoleIdentifier :: String, contextExpression :: Step))
  -- | runRoleAction <ArcIdentifier> for <userRoleIdentifier> on <objectExpression> in <contextExpression>
  | RunRoleAction (WithTextRange (actionIdentifier :: String, arguments :: Array Step, userRoleIdentifier :: String, objectExpression :: Step, contextExpression :: Step))

startOfAssignment :: Assignment -> ArcPosition
startOfAssignment (RemoveRole { start }) = start
startOfAssignment (RemoveContext { start }) = start
startOfAssignment (RemoveContextLocally { start }) = start
startOfAssignment (CreateRole { start }) = start
startOfAssignment (CreateContext { start }) = start
startOfAssignment (CreateContext_ { start }) = start
startOfAssignment (CreateFile { start }) = start
startOfAssignment (Move { start }) = start
startOfAssignment (Bind { start }) = start
startOfAssignment (Bind_ { start }) = start
startOfAssignment (RemoveAsFillerOfType { start }) = start
startOfAssignment (RemoveAsFiller { start }) = start
startOfAssignment (RemoveFiller { start }) = start
startOfAssignment (RemoveFillerWith { start }) = start
startOfAssignment (DeleteRole { start }) = start
startOfAssignment (DeleteContext { start }) = start
startOfAssignment (DeleteProperty { start }) = start
startOfAssignment (PropertyAssignment { start }) = start
startOfAssignment (ExternalEffect { start }) = start
startOfAssignment (ExternalDestructiveEffect { start }) = start
startOfAssignment (RunContextAction { start }) = start
startOfAssignment (RunRoleAction { start }) = start

endOfAssignment :: Assignment -> ArcPosition
endOfAssignment (RemoveRole { end }) = end
endOfAssignment (RemoveContext { end }) = end
endOfAssignment (RemoveContextLocally { end }) = end
endOfAssignment (CreateRole { end }) = end
endOfAssignment (CreateContext { end }) = end
endOfAssignment (CreateContext_ { end }) = end
endOfAssignment (CreateFile { end }) = end
endOfAssignment (Move { end }) = end
endOfAssignment (Bind { end }) = end
endOfAssignment (Bind_ { end }) = end
endOfAssignment (RemoveAsFillerOfType { end }) = end
endOfAssignment (RemoveAsFiller { end }) = end
endOfAssignment (RemoveFiller { end }) = end
endOfAssignment (RemoveFillerWith { end }) = end
endOfAssignment (DeleteRole { end }) = end
endOfAssignment (DeleteContext { end }) = end
endOfAssignment (DeleteProperty { end }) = end
endOfAssignment (PropertyAssignment { end }) = end
endOfAssignment (ExternalEffect { end }) = end
endOfAssignment (ExternalDestructiveEffect { end }) = end
endOfAssignment (RunContextAction { end }) = end
endOfAssignment (RunRoleAction { end }) = end

derive instance genericStatements :: Generic Statements _
instance showStatements :: Show Statements where
  show = genericShow

instance eqStatements :: Eq Statements where
  eq = genericEq

derive instance genericLetStep :: Generic LetStep _
instance showLetStep :: Show LetStep where
  show = genericShow

instance eqLetStep :: Eq LetStep where
  eq u1 u2 = genericEq u1 u2

derive instance ordLetStap :: Ord LetStep
instance prettyPrintLetStep :: PrettyPrint LetStep where
  prettyPrint' t (LetStep { bindings, stages }) = "LetStep\n" <> intercalate (t <> "\n") (prettyPrint' (t <> "  ") <$> bindings) <> "\n" <> t <> "in\n" <> intercalate ("\n" <> t <> "once settled\n") (prettyPrintStage <$> stages)
    where
    prettyPrintStage assignments = intercalate (t <> "\n") (prettyPrint' (t <> "  ") <$> assignments)

derive instance genericLetABinding :: Generic LetABinding _
instance showLetABinding :: Show LetABinding where
  show = genericShow

instance eqLetABinding :: Eq LetABinding where
  eq = genericEq

derive instance ordLetABinding :: Ord LetABinding
instance prettyPrintLetABinding :: PrettyPrint LetABinding where
  prettyPrint' t (Expr e) = "Expr " <> prettyPrint' t e
  prettyPrint' t (Stat varname s) = "Stat " <> varname <> " " <> prettyPrint' t s

derive instance genericAssignment :: Generic Assignment _
instance showAssignment :: Show Assignment where
  show = genericShow

instance eqAssignment :: Eq Assignment where
  eq = genericEq

derive instance ordAssignment :: Ord Assignment
instance prettyPrintAssignment :: PrettyPrint Assignment where
  prettyPrint' t (RemoveRole { roleExpression }) = "Remove role " <> prettyPrint' t roleExpression
  prettyPrint' t (RemoveContext { roleExpression }) = "Remove context" <> prettyPrint' t roleExpression
  prettyPrint' t (RemoveContextLocally { roleExpression }) = "Remove context locally" <> prettyPrint' t roleExpression
  prettyPrint' t (CreateRole { roleIdentifier, contextExpression }) = "CreateRole " <> roleIdentifier <> " " <> prettyPrint' t contextExpression
  prettyPrint' t (CreateContext { contextTypeIdentifier, roleTypeIdentifier, contextExpression }) =
    let
      context = if isNothing contextExpression then "current context" else prettyPrint' t contextExpression
      boundTo = case roleTypeIdentifier of
        Nothing -> ""
        Just r -> " bound to " <> r
    in
      "CreateContext " <> contextTypeIdentifier <> boundTo <> " in " <> context
  prettyPrint' t (CreateContext_ { contextTypeIdentifier, roleExpression }) = "CreateContext_ " <> contextTypeIdentifier <> " bound to " <> prettyPrint' t roleExpression
  prettyPrint' t (CreateFile { fileNameExpression, mimeType, roleExpression, contentExpression }) = "CreateFile " <> prettyPrint' t fileNameExpression <> " as " <> mimeType <> if isNothing roleExpression then "" else prettyPrint' t roleExpression <> "\n" <> t <> "  " <> prettyPrint' (t <> "  ") contentExpression
  prettyPrint' t (Move { roleExpression, contextExpression }) = "Move " <> prettyPrint' t roleExpression <> "\n" <> t <> prettyPrint' (t <> "  ") contextExpression
  prettyPrint' t (Bind { bindingExpression, contextExpression }) = "Bind " <> prettyPrint' t bindingExpression <> "\n" <> t <> prettyPrint' (t <> "  ") contextExpression
  prettyPrint' t (Bind_ { bindingExpression, binderExpression }) = "Bind_ " <> prettyPrint' t bindingExpression <> "\n" <> t <> prettyPrint' (t <> "  ") binderExpression
  prettyPrint' t (RemoveAsFillerOfType { roleIdentifier, fillerExpression }) = "RemoveAsFillerOfType " <> roleIdentifier <> " " <> prettyPrint' t fillerExpression
  prettyPrint' t (RemoveAsFiller { fillerExpression }) = "RemoveAsFiller " <> prettyPrint' t fillerExpression
  prettyPrint' t (RemoveFiller { filledExpression }) = "RemoveFiller " <> prettyPrint' t filledExpression
  prettyPrint' t (RemoveFillerWith { fillerExpression, filledExpression }) = "RemoveFillerWith " <> prettyPrint' t fillerExpression <> "\n" <> t <> prettyPrint' (t <> "  ") filledExpression
  prettyPrint' t (DeleteRole { roleIdentifier, contextExpression }) = "DeleteRole " <> roleIdentifier <> " " <> prettyPrint' t contextExpression
  prettyPrint' t (DeleteContext { contextRoleIdentifier, contextExpression }) = "DeleteContext " <> contextRoleIdentifier <> " " <> prettyPrint' t contextExpression
  prettyPrint' t (DeleteProperty { propertyIdentifier, roleExpression }) = "DeleteProperty " <> propertyIdentifier <> " " <> prettyPrint' t roleExpression
  prettyPrint' t (PropertyAssignment { propertyIdentifier, operator, valueExpression, roleExpression }) = "PropertyAssignment " <> propertyIdentifier <> " " <> prettyPrint' t operator <> " " <> "\n" <> t <> prettyPrint' (t <> "  ") valueExpression <> "\n" <> t <> prettyPrint' (t <> "  ") roleExpression
  prettyPrint' t (ExternalEffect { arguments }) = "ExternalEffect\n" <> intercalate ("\n" <> t) (prettyPrint' (t <> "  ") <$> arguments)
  prettyPrint' t (ExternalDestructiveEffect { arguments }) = "ExternalDestructiveEffect\n" <> intercalate ("\n" <> t) (prettyPrint' (t <> "  ") <$> arguments)
  prettyPrint' t (RunContextAction { actionIdentifier, userRoleIdentifier, contextExpression }) = "RunContextAction " <> actionIdentifier <> " for " <> userRoleIdentifier <> " in " <> prettyPrint' t contextExpression
  prettyPrint' t (RunRoleAction { actionIdentifier, userRoleIdentifier, objectExpression, contextExpression }) = "RunRoleAction " <> actionIdentifier <> " for " <> userRoleIdentifier <> " on " <> prettyPrint' t objectExpression <> " in " <> prettyPrint' t contextExpression

derive instance genericAssignmentOperator :: Generic AssignmentOperator _
instance showAssignmentOperator :: Show AssignmentOperator where
  show = genericShow

instance eqAssignmentOperator :: Eq AssignmentOperator where
  eq = genericEq

derive instance ordAssignmentOperator :: Ord AssignmentOperator
instance prettyPrintAssignmentOperator :: PrettyPrint AssignmentOperator where
  prettyPrint' _ (Set _) = "Set"
  prettyPrint' _ (AddTo _) = "AddTo"
  prettyPrint' _ (DeleteFrom _) = "DeleteFrom"
