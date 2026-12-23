-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2022 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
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

module Perspectives.Representation.ScreenDefinition where

import Prelude

import Data.Array (length, mapWithIndex)
import Data.Either (Either(..))
import Data.Eq.Generic (genericEq)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (class Newtype)
import Data.Show.Generic (genericShow)
import Data.Tuple (Tuple(..))
import Foreign (F, Foreign, ForeignError(..), fail)
import Foreign.Object (Object, fromFoldable, lookup, toUnfoldable)
import Partial.Unsafe (unsafePartial)
import Perspectives.Data.EncodableMap (EncodableMap)
import Perspectives.Query.QueryTypes (QueryFunctionDescription)
import Perspectives.Representation.InstanceIdentifiers (RoleInstance)
import Perspectives.Representation.Perspective (PerspectiveId)
import Perspectives.Representation.TypeIdentifiers (ContextType, EnumeratedPropertyType, EnumeratedRoleType(..), PropertyType, RoleType(..), roletype2string)
import Perspectives.Representation.Verbs (PropertyVerb, RoleVerb)
import Perspectives.TypePersistence.PerspectiveSerialisation.Data (SerialisedPerspective')
import Simple.JSON (class ReadForeign, class WriteForeign, read, read', write, writeImpl)

-- | These types are part of a DomeinFile.
-- | Runtime, we generate a simpler structure from them, that has an automatic WriteForeign instance.
-- | A screen is not modelled to be state dependent. We handle state on serialising a screen by
-- |    - excluding properties;
-- |    - excluding verbs on properties;
-- |    - excluding verbs on role instances;
-- |    - excluding actions;
-- |    - excluding an entire Widget if the role type underlying it is unavailable in the given states.
-- | The PropertyVerbs and RoleVerb Array are used to filter the full perspective the user has on a the role.

type MainScreenElements =
  ( tabs :: Maybe (Array TabDef)
  -- Will be an array of RowElementD elements.
  , rows :: Maybe (Array ScreenElementDef)
  -- Will be an array of ColumnElementD elements.
  , columns :: Maybe (Array ScreenElementDef)
  )

-- When a WhoWhatWhereScreen is defined, we will not have tabs, rows or columns beside that.
-- However, during transition to the new GUI, we will have to support both.
type ScreenDefinitionElements f = { title :: Maybe String, userRole :: String, whoWhatWhereScreen :: Maybe WhoWhatWhereScreenDef | f }

newtype ScreenDefinition = ScreenDefinition (ScreenDefinitionElements MainScreenElements)

newtype TabDef = TabDef { title :: String, isDefault :: Boolean, elements :: (Array ScreenElementDef) }

data ScreenElementDef
  = RowElementD RowDef
  | ColumnElementD ColumnDef
  | TableElementD TableDef
  | FormElementD FormDef
  | MarkDownElementD MarkDownDef
  | ChatElementD ChatDef
  | WhenElementD WhenDef
  | TypeAheadFillerElementD TypeAheadFillerDef
  | TypeAheadFormElementD TypeAheadFormDef

newtype RowDef = RowDef (Array ScreenElementDef)
newtype ColumnDef = ColumnDef (Array ScreenElementDef)
newtype WhenDef = WhenDef { condition :: QueryFunctionDescription, elements :: Array ScreenElementDef }
newtype TableDef = TableDef { markdown :: Array MarkDownDef, widgetCommonFields :: WidgetCommonFieldsDef }
newtype FormDef = FormDef { markdown :: Array MarkDownDef, widgetCommonFields :: WidgetCommonFieldsDef }

-- | A type alias for a single filter value candidate entry returned from the FilterValue view.
type FilterValueEntry = { filterValue :: String, roleId :: String }

-- | A widget that shows a typeahead input allowing the user to search for a role instance
-- | to fill the target role. Candidate entries are populated from the FilterValue CouchDB
-- | view at context serialisation time, avoiding loading full role instances into memory.
newtype TypeAheadFillerDef = TypeAheadFillerDef
  { widgetCommonFields :: WidgetCommonFieldsDef
  , candidates :: Array FilterValueEntry
  }

-- | A widget that shows a typeahead input for searching and selecting a role instance,
-- | and then presents the selected instance in a form. Candidates are fetched from the
-- | FilterValue CouchDB view. After selection the React component fetches the perspective
-- | on demand via GetPerspective so that no full role-instance list is sent at build time.
-- | `displayName` is the human-readable role-type label used for the aria-label.
newtype TypeAheadFormDef = TypeAheadFormDef
  { widgetCommonFields :: WidgetCommonFieldsDef
  , displayName :: Maybe String
  , candidates :: Array FilterValueEntry
  }

data MarkDownDef
  = MarkDownConstantDef { text :: String, condition :: Maybe QueryFunctionDescription, domain :: String }
  | MarkDownPerspectiveDef { widgetFields :: WidgetCommonFieldsDef, conditionProperty :: Maybe PropertyType }
  | MarkDownExpressionDef { textQuery :: QueryFunctionDescription, condition :: Maybe QueryFunctionDescription, text :: Maybe String }

newtype ChatDef = ChatDef (ChatDefFields (chatRole :: RoleType, title :: Maybe String))
type ChatDefFields f =
  { chatInstance :: Maybe RoleInstance
  , messageProperty :: EnumeratedPropertyType
  , mediaProperty :: EnumeratedPropertyType
  | f
  }

-- | Per-property display constraints for textareas and table columns.
type FieldConstraintDef =
  { propertyType :: PropertyType
  , minLines :: Maybe Int
  , maxLines :: Maybe Int
  , columnWeight :: Maybe Int
  }

-----------------------------------------------------------
-- WIDGETS
-----------------------------------------------------------
-- | All Widgets share these fields.
type WidgetCommonFieldsDef = WidgetCommonFieldsDefWithoutPerspective (perspective :: Maybe SerialisedPerspective')

type WidgetCommonFieldsDefWithoutPerspective f =
  { title :: Maybe String
  -- `perspectiveId` replaces the RoleIdentification from the WidgetCommonFields.
  -- By construction, a screen can only be specified for Perspectives that have a Just value for RoleType.
  , perspectiveId :: PerspectiveId
  -- The role type that is the object of this widget's perspective (ENR or CR).
  -- For typeaheadfiller it is the role being filled; for typeaheadform it is the role
  -- whose instances are searched and displayed.  Used to derive FilterValue candidates
  -- without re-analysing the perspective's object QFD at runtime.
  -- Nothing for older serialised DomeinFiles that pre-date this field.
  , objectRoleType :: Maybe RoleType
  , fillFrom :: Maybe QueryFunctionDescription
  , fillPropertyFrom :: Maybe PropertyValueFillers
  -- The role type whose instances provide typeahead candidates when `typeaheadfillfrom` is
  -- used in the master/detail context.  Nothing = ordinary fillfrom or no fill at all.
  -- Nothing for older serialised DomeinFiles that pre-date this field.
  , typeAheadFillFrom :: Maybe RoleType
  -- Pre-fetched FilterValue candidates for typeaheadfillfrom.
  -- Nothing for older serialised DomeinFiles; empty array means no candidates found.
  , typeAheadFillFromCandidates :: Maybe (Array FilterValueEntry)
  -- The runtime  has a perspective serialisation.
  -- These three fields are not serialised runtime; they are used to
  -- create the restricted serialised perspective.
  , propertyRestrictions :: Maybe PropertyRestrictions
  , withoutProperties :: Maybe (Array PropertyType)
  -- When set, the client should display properties in this order.
  -- Populated from `with props` in a screen definition.
  , requiredProperties :: Maybe (Array PropertyType)
  , roleVerbs :: Maybe (Array RoleVerb)
  , userRole :: RoleType
  -- Per-property display constraints (minLines, maxLines for textareas)
  , fieldConstraints :: Maybe (Array FieldConstraintDef)
  -- Optional for compatibility with previously compiled screen definitions.
  , noRoleCard :: Maybe Boolean
  , noIdentifier :: Maybe Boolean
  , noColumnTitles :: Maybe Boolean
  | f
  }

-- | The keys are the string representations of PropertyTypes.
-- | The values are the PropertyVerbs that are EXCLUDED for that property.
type PropertyRestrictions = EncodableMap PropertyType (Array PropertyVerb)
type PropertyValueFillers = EncodableMap PropertyType QueryFunctionDescription

-- For en- and decoding. This discharges us from implementing a lot of instances for
-- SerialisedPerspective'.
newtype TableDef' = TableDef' (WidgetCommonFieldsDefWithoutPerspective ())
newtype FormDef' = FormDef' (WidgetCommonFieldsDefWithoutPerspective ())

-----------------------------------------------------------
-- WHOWHATWHERESCREEN
-----------------------------------------------------------
newtype WhoWhatWhereScreenDef = WhoWhatWhereScreenDef { who :: Who, what :: What, whereto :: WhereTo }

-----------------------------------------------------------
-- TABLEFORM
-----------------------------------------------------------
newtype TableFormDef = TableFormDef { markdown :: Array MarkDownDef, table :: TableDef, form :: FormDef }

-----------------------------------------------------------
-- WHEN TABLE FORM
-----------------------------------------------------------
-- | A conditional block of master-detail (table-form) elements. The condition is evaluated
-- | against the context at runtime. Children are shown only when the condition is true.
newtype WhenTableFormDef = WhenTableFormDef { condition :: QueryFunctionDescription, tableForms :: Array TableFormOrWhenDef }

-- | A table-form element that is either a plain TableFormDef or a conditional WhenTableFormDef.
data TableFormOrWhenDef = PlainTableFormDef TableFormDef | WhenTableFormItemDef WhenTableFormDef

-----------------------------------------------------------
-- WHO
-----------------------------------------------------------
newtype Who = Who { markdown :: Array MarkDownDef, chats :: Array ChatDef, userRoles :: Array TableFormOrWhenDef }
-----------------------------------------------------------
-- WHAT
-----------------------------------------------------------
data What = TableForms { markdown :: Array MarkDownDef, tableForms :: Array TableFormOrWhenDef } | FreeFormScreen { | MainScreenElements }

-----------------------------------------------------------
-- WHERETO
-----------------------------------------------------------
newtype WhereTo = WhereTo { markdown :: Array MarkDownDef, contextRoles :: Array TableFormOrWhenDef }

-----------------------------------------------------------
-- GENERIC INSTANCES
-----------------------------------------------------------
derive instance genericScreenDefinition :: Generic ScreenDefinition _
derive instance genericScreenElementDef :: Generic ScreenElementDef _
derive instance genericTabDef :: Generic TabDef _
derive instance genericRowDef :: Generic RowDef _
derive instance genericColumnDef :: Generic ColumnDef _
derive instance genericWhenDef :: Generic WhenDef _
derive instance genericTableDef :: Generic TableDef _
derive instance genericTableDef' :: Generic TableDef' _
derive instance genericFormDef :: Generic FormDef _
derive instance genericFormDef' :: Generic FormDef' _
derive instance Generic MarkDownDef _
derive instance Generic ChatDef _
derive instance Generic WhoWhatWhereScreenDef _
derive instance Generic TableFormDef _
derive instance Generic WhenTableFormDef _
derive instance Generic TableFormOrWhenDef _
derive instance Generic What _
derive instance Generic Who _
derive instance Generic WhereTo _
derive instance Generic TypeAheadFillerDef _
derive instance Generic TypeAheadFormDef _

-----------------------------------------------------------
-- SHOW INSTANCES
-----------------------------------------------------------
instance showScreenDefinition :: Show ScreenDefinition where
  show = genericShow

instance showScreenElementDef :: Show ScreenElementDef where
  show = genericShow

instance showTabDef :: Show TabDef where
  show x = genericShow x

instance showRowDef :: Show RowDef where
  show x = genericShow x

instance showColumnDef :: Show ColumnDef where
  show x = genericShow x

instance Show WhenDef where
  show wd = genericShow wd

instance showTableDef :: Show TableDef where
  show = genericShow

instance showFormDef :: Show FormDef where
  show = genericShow

instance Show MarkDownDef where
  show = genericShow

instance Show ChatDef where
  show = genericShow

instance Show WhoWhatWhereScreenDef where
  show = genericShow

instance Show TableFormDef where
  show = genericShow

instance Show WhenTableFormDef where
  show wtf = genericShow wtf

instance Show TableFormOrWhenDef where
  show = genericShow

instance Show What where
  show = genericShow

instance Show Who where
  show = genericShow

instance Show WhereTo where
  show = genericShow

instance Show TypeAheadFillerDef where
  show = genericShow

instance Show TypeAheadFormDef where
  show = genericShow

-----------------------------------------------------------
-- EQ INSTANCES
-----------------------------------------------------------
instance eqScreenDefinition :: Eq ScreenDefinition where
  eq = genericEq

instance eqScreenElementDef :: Eq ScreenElementDef where
  eq d1 d2 = genericEq d1 d2

instance eqTabDef :: Eq TabDef where
  eq a b = genericEq a b

instance eqRowDef :: Eq RowDef where
  eq a b = genericEq a b

instance eqColumnDef :: Eq ColumnDef where
  eq a b = genericEq a b

instance Eq WhenDef where
  eq = genericEq

instance eqTableDef :: Eq TableDef where
  eq = genericEq

instance eqFormDef :: Eq FormDef where
  eq = genericEq

instance Eq MarkDownDef where
  eq = genericEq

instance Eq ChatDef where
  eq = genericEq

instance Eq WhoWhatWhereScreenDef where
  eq = genericEq

instance Eq TableFormDef where
  eq = genericEq

instance Eq WhenTableFormDef where
  eq wtf1 wtf2 = genericEq wtf1 wtf2

instance Eq TableFormOrWhenDef where
  eq = genericEq

instance Eq What where
  eq = genericEq

instance Eq Who where
  eq = genericEq

instance Eq WhereTo where
  eq = genericEq

instance Eq TypeAheadFillerDef where
  eq = genericEq

instance Eq TypeAheadFormDef where
  eq = genericEq

-----------------------------------------------------------
-- WRITEFOREIGN INSTANCES
-----------------------------------------------------------
-- These instances are used to serialise the screen for the client.
instance writeForeignScreenDefinition :: WriteForeign ScreenDefinition where
  writeImpl (ScreenDefinition r) = write r

instance writeForeignScreenElementDef :: WriteForeign ScreenElementDef where
  writeImpl (RowElementD r) = write { elementType: "RowElementD", element: r }
  writeImpl (ColumnElementD c) = write { elementType: "ColumnElementD", element: c }
  writeImpl (TableElementD t) = write { elementType: "TableElementD", element: t }
  writeImpl (FormElementD f) = write { elementType: "FormElementD", element: f }
  writeImpl (MarkDownElementD f) = write { elementType: "MarkDownElementD", element: f }
  writeImpl (ChatElementD c) = write { elementType: "ChatElementD", element: c }
  writeImpl (WhenElementD w) = write { elementType: "WhenElementD", element: w }
  writeImpl (TypeAheadFillerElementD t) = write { elementType: "TypeAheadFillerElementD", element: t }
  writeImpl (TypeAheadFormElementD t) = write { elementType: "TypeAheadFormElementD", element: t }

instance writeForeignTabDef :: WriteForeign TabDef where
  writeImpl (TabDef widgetCommonFields) = write widgetCommonFields

instance WriteForeign RowDef where
  writeImpl (RowDef elements) = write { tag: "RowDef", elements }

instance WriteForeign ColumnDef where
  writeImpl (ColumnDef elements) = write { tag: "ColumnDef", elements }

instance WriteForeign WhenDef where
  writeImpl (WhenDef { condition, elements }) = write { tag: "WhenDef", condition, elements }

instance WriteForeign TableDef where
  writeImpl (TableDef { markdown, widgetCommonFields }) = write { tag: "TableDef", markdown, widgetCommonFields }

instance WriteForeign FormDef where
  writeImpl (FormDef { markdown, widgetCommonFields }) = write { tag: "FormDef", markdown, widgetCommonFields }

instance WriteForeign MarkDownDef where
  writeImpl (MarkDownConstantDef f) = write { tag: "MarkDownConstantDef", element: f }
  writeImpl (MarkDownPerspectiveDef f) = write { tag: "MarkDownPerspectiveDef", element: f }
  writeImpl (MarkDownExpressionDef f) = write { tag: "MarkDownExpressionDef", element: f }

instance WriteForeign ChatDef where
  writeImpl (ChatDef fields) = write { tag: "ChatDef", fields: fields { chatRole = roletype2string fields.chatRole } }

instance WriteForeign ScreenKey where
  writeImpl (ScreenKey ct rt) = writeImpl { ct, rt }

instance WriteForeign TableFormDef where
  writeImpl (TableFormDef { markdown, table, form }) = write { tag: "TableFormDef", markdown, table, form }

-- | PlainTableFormDef writes identically to TableFormDef (tag: "TableFormDef") so the client
-- | receives plain TableFormDef objects, maintaining backward compatibility.
instance WriteForeign TableFormOrWhenDef where
  writeImpl (PlainTableFormDef tfd) = writeImpl tfd
  writeImpl (WhenTableFormItemDef wtfd) = writeImpl wtfd

instance WriteForeign WhenTableFormDef where
  writeImpl (WhenTableFormDef { condition, tableForms }) = write { tag: "WhenTableFormDef", condition, tableForms }

instance WriteForeign WhoWhatWhereScreenDef where
  writeImpl (WhoWhatWhereScreenDef { who, what, whereto }) = write { tag: "WhoWhatWhereScreenDef", who, what, whereto }

instance WriteForeign Who where
  writeImpl (Who { markdown, chats, userRoles }) = write { tag: "Who", markdown, chats, userRoles }

instance WriteForeign What where
  writeImpl (TableForms t) = write { tag: "TableForms", elements: t }
  writeImpl (FreeFormScreen f) = write { tag: "FreeFormScreen", elements: f }

instance WriteForeign WhereTo where
  writeImpl (WhereTo { markdown, contextRoles }) = write { tag: "WhereTo", markdown, contextRoles }

instance WriteForeign TypeAheadFillerDef where
  writeImpl (TypeAheadFillerDef { widgetCommonFields, candidates }) = write { tag: "TypeAheadFillerDef", widgetCommonFields, candidates }

instance WriteForeign TypeAheadFormDef where
  writeImpl (TypeAheadFormDef { widgetCommonFields, displayName, candidates }) = write { tag: "TypeAheadFormDef", widgetCommonFields, displayName: fromMaybe "" displayName, candidates }

-----------------------------------------------------------
-- READFOREIGN INSTANCES
-----------------------------------------------------------
derive newtype instance ReadForeign ScreenDefinition

instance ReadForeign ScreenElementDef where
  readImpl f = do
    { elementType, element } :: { elementType :: String, element :: Foreign } <- read' f
    unsafePartial $ case elementType of
      "RowElementD" -> RowElementD <$> ((read' element) :: F RowDef)
      "ColumnElementD" -> ColumnElementD <$> ((read' element) :: F ColumnDef)
      "TableElementD" -> TableElementD <$> ((read' element) :: F TableDef)
      "FormElementD" -> FormElementD <$> ((read' element) :: F FormDef)
      "MarkDownElementD" -> do
        ({ tag, element: subElement } :: { tag :: String, element :: Foreign }) <- read' element
        unsafePartial $ case tag of
          "MarkDownConstantDef" -> MarkDownElementD <<< MarkDownConstantDef <$> ((read' subElement) :: F { text :: String, condition :: Maybe QueryFunctionDescription, domain :: String })
          "MarkDownPerspectiveDef" -> MarkDownElementD <<< MarkDownPerspectiveDef <$> ((read' subElement) :: F { widgetFields :: WidgetCommonFieldsDef, conditionProperty :: Maybe PropertyType })
          "MarkDownExpressionDef" -> MarkDownElementD <<< MarkDownExpressionDef <$> ((read' subElement) :: F { textQuery :: QueryFunctionDescription, condition :: Maybe QueryFunctionDescription, text :: Maybe String })
      "ChatElementD" -> ChatElementD <$> ((read' element) :: F ChatDef)
      "WhenElementD" -> WhenElementD <$> ((read' element) :: F WhenDef)
      "TypeAheadFillerElementD" -> TypeAheadFillerElementD <$> ((read' element) :: F TypeAheadFillerDef)
      "TypeAheadFormElementD" -> TypeAheadFormElementD <$> ((read' element) :: F TypeAheadFormDef)

instance ReadForeign ScreenKey where
  readImpl f = do
    { ct, rt } :: { ct :: ContextType, rt :: RoleType } <- read' f
    pure $ ScreenKey ct rt

instance ReadForeign RowDef where
  readImpl f = do
    ({ tag, elements } :: { tag :: String, elements :: Array ScreenElementDef }) <- read' f
    case tag of
      "RowDef" -> pure $ RowDef elements
      _ -> fail (TypeMismatch "RowDef" tag)

instance ReadForeign ColumnDef where
  readImpl f = do
    ({ tag, elements } :: { tag :: String, elements :: Array ScreenElementDef }) <- read' f
    case tag of
      "ColumnDef" -> pure $ ColumnDef elements
      _ -> fail (TypeMismatch "ColumnDef" tag)

instance ReadForeign WhenDef where
  readImpl f = do
    ({ tag, condition, elements } :: { tag :: String, condition :: QueryFunctionDescription, elements :: Array ScreenElementDef }) <- read' f
    case tag of
      "WhenDef" -> pure $ WhenDef { condition, elements }
      _ -> fail (TypeMismatch "WhenDef" tag)

instance ReadForeign TableDef where
  readImpl f = do
    ({ tag, markdown, widgetCommonFields } :: { tag :: String, markdown :: Array MarkDownDef, widgetCommonFields :: WidgetCommonFieldsDef }) <- read' f
    case tag of
      "TableDef" -> pure $ TableDef { markdown, widgetCommonFields }
      _ -> fail (TypeMismatch "TableDef" tag)

instance ReadForeign FormDef where
  readImpl f = do
    ({ tag, markdown, widgetCommonFields } :: { tag :: String, markdown :: Array MarkDownDef, widgetCommonFields :: WidgetCommonFieldsDef }) <- read' f
    case tag of
      "FormDef" -> pure $ FormDef { markdown, widgetCommonFields }
      _ -> fail (TypeMismatch "FormDef" tag)

instance ReadForeign ChatDef where
  readImpl f = do
    ({ tag, fields } :: { tag :: String, fields :: ChatDefFields (chatRole :: String, title :: Maybe String) }) <- read' f
    case tag of
      "ChatDef" -> pure $ ChatDef fields { chatRole = ENR $ EnumeratedRoleType fields.chatRole } -- TODO: we weten niet of het een enumerated role is!
      _ -> fail (TypeMismatch "ChatDef" tag)

derive newtype instance ReadForeign TabDef

instance ReadForeign MarkDownDef where
  readImpl f = do
    ({ tag, element } :: { tag :: String, element :: Foreign }) <- read' f
    unsafePartial $ case tag of
      "MarkDownConstantDef" -> MarkDownConstantDef <$> ((read' element) :: F { text :: String, condition :: Maybe QueryFunctionDescription, domain :: String })
      "MarkDownPerspectiveDef" -> MarkDownPerspectiveDef <$> ((read' element) :: F { widgetFields :: WidgetCommonFieldsDef, conditionProperty :: Maybe PropertyType })
      "MarkDownExpressionDef" -> MarkDownExpressionDef <$> ((read' element) :: F { textQuery :: QueryFunctionDescription, condition :: Maybe QueryFunctionDescription, text :: Maybe String })

instance ReadForeign TableFormDef where
  readImpl f = do
    ({ tag, markdown, table, form } :: { tag :: String, markdown :: Array MarkDownDef, table :: TableDef, form :: FormDef }) <- read' f
    case tag of
      "TableFormDef" -> pure $ TableFormDef { markdown, table, form }
      _ -> fail (TypeMismatch "TableFormDef" tag)

-- | Reads either a plain TableFormDef (tag: "TableFormDef") or a conditional WhenTableFormDef
-- | (tag: "WhenTableFormDef"), maintaining backward compatibility with stored models.
instance ReadForeign TableFormOrWhenDef where
  readImpl f = do
    ({ tag } :: { tag :: String }) <- read' f
    case tag of
      "TableFormDef" -> PlainTableFormDef <$> read' f
      "WhenTableFormDef" -> WhenTableFormItemDef <$> read' f
      _ -> fail (TypeMismatch "TableFormOrWhenDef" tag)

instance ReadForeign WhenTableFormDef where
  readImpl f = do
    ({ tag, condition, tableForms } :: { tag :: String, condition :: QueryFunctionDescription, tableForms :: Array TableFormOrWhenDef }) <- read' f
    case tag of
      "WhenTableFormDef" -> pure $ WhenTableFormDef { condition, tableForms }
      _ -> fail (TypeMismatch "WhenTableFormDef" tag)

instance ReadForeign WhoWhatWhereScreenDef where
  readImpl f = do
    ({ tag, who, what, whereto } :: { tag :: String, who :: Who, what :: What, whereto :: WhereTo }) <- read' f
    case tag of
      "WhoWhatWhereScreenDef" -> pure $ WhoWhatWhereScreenDef { who, what, whereto }
      _ -> fail (TypeMismatch "WhoWhatWhereScreenDef" tag)

instance ReadForeign What where
  readImpl f = do
    ({ tag, elements } :: { tag :: String, elements :: Foreign }) <- read' f
    case tag of
      "TableForms" -> case read elements of
        Right tableForms -> pure $ TableForms tableForms
        Left err -> fail (ForeignError (show err))
      "FreeFormScreen" -> case read elements of
        Right screenElements -> pure $ FreeFormScreen screenElements
        Left err -> fail (ForeignError (show err))
      _ -> fail (TypeMismatch "What" tag)

instance ReadForeign Who where
  readImpl f = do
    ({ tag, markdown, chats, userRoles } :: { tag :: String, markdown :: Array MarkDownDef, chats :: Array ChatDef, userRoles :: Array TableFormOrWhenDef }) <- read' f
    case tag of
      "Who" -> pure $ Who { markdown, chats, userRoles }
      _ -> fail (TypeMismatch "Who" tag)

instance ReadForeign WhereTo where
  readImpl f = do
    ({ tag, markdown, contextRoles } :: { tag :: String, markdown :: Array MarkDownDef, contextRoles :: Array TableFormOrWhenDef }) <- read' f
    case tag of
      "WhereTo" -> pure $ WhereTo { markdown, contextRoles }
      _ -> fail (TypeMismatch "WhereTo" tag)

instance ReadForeign TypeAheadFillerDef where
  readImpl f = do
    ({ tag, widgetCommonFields, candidates } :: { tag :: String, widgetCommonFields :: WidgetCommonFieldsDef, candidates :: Array FilterValueEntry }) <- read' f
    case tag of
      "TypeAheadFillerDef" -> pure $ TypeAheadFillerDef { widgetCommonFields, candidates }
      _ -> fail (TypeMismatch "TypeAheadFillerDef" tag)

instance ReadForeign TypeAheadFormDef where
  readImpl f = do
    ({ tag, widgetCommonFields, candidates } :: { tag :: String, widgetCommonFields :: WidgetCommonFieldsDef, candidates :: Array FilterValueEntry }) <- read' f
    case tag of
      "TypeAheadFormDef" -> pure $ TypeAheadFormDef { widgetCommonFields, displayName: Nothing, candidates }
      _ -> fail (TypeMismatch "TypeAheadFormDef" tag)

-------------------------------------------------------------------------------
---- SCREENKEY
---- A ScreenKey is constructed in PhaseThree based on the lexical context and subject.
-------------------------------------------------------------------------------
data ScreenKey = ScreenKey ContextType RoleType

derive instance genericScreenKey :: Generic ScreenKey _
instance showScreenKey :: Show ScreenKey where
  show = genericShow

instance eqScreenKey :: Eq ScreenKey where
  eq = genericEq

derive instance ordScreenKey :: Ord ScreenKey

type ScreenMap = EncodableMap ScreenKey ScreenDefinition

-- | Serialise widget display fields for the client side.
writeWidgetCommonFields :: WidgetCommonFieldsDef -> Foreign
writeWidgetCommonFields { title, perspective, fieldConstraints, noRoleCard, noIdentifier, noColumnTitles } = write
  { title: write title
  , perspective: write perspective
  , fieldConstraints: write fieldConstraints
  , noRoleCard: write noRoleCard
  , noIdentifier: write noIdentifier
  , noColumnTitles: write noColumnTitles
  }

-------------------------------------------------------------------------------
---- ACTIONS
-- NOTE: this type is not used, but it may be useful in the future.
-------------------------------------------------------------------------------
-- | the keys are the action names as they occur in the model.
-- | the values are the translations in the currentLanguage.
newtype Actions = Actions (Object String)

-- | If an action key in the first operand occurs in the second operand, we disambiguate it by adding its position number to it.
derive instance Generic Actions _
derive instance Newtype Actions _
instance Monoid Actions where
  mempty = Actions $ fromFoldable []

instance Semigroup Actions where
  append (Actions a) (Actions b) =
    let
      b' = toUnfoldable b
      n = length b'
      a' = mapWithIndex
        ( \i (Tuple key value) -> case lookup key b of
            Nothing -> Tuple key value
            Just value' -> Tuple (key <> show (i + n)) value'
        )
        (toUnfoldable a)
    in
      Actions $ fromFoldable $ a' <> b'

instance ReadForeign Actions where
  readImpl f = do
    actions <- read' f
    pure $ Actions actions

instance WriteForeign Actions where
  writeImpl (Actions actions) = write actions

instance Show Actions where
  show (Actions actions) = show actions

instance Eq Actions where
  eq (Actions a) (Actions b) = eq a b
