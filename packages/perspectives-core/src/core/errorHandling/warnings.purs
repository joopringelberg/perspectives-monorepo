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

module Perspectives.Warning where

import Prelude

import Data.Array (filter, last, reverse, take)
import Data.Foldable (intercalate)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), split)
import Perspectives.Parsing.Arc.Position (ArcPosition)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, RoleInstance, Value)
import Perspectives.Representation.TypeIdentifiers (ContextType, EnumeratedPropertyType, EnumeratedRoleType, RoleType, StateIdentifier, roletype2string)
import Perspectives.TypesForDeltas (RolePropertyDeltaType, UniverseContextDeltaType, UniverseRoleDeltaType)

data PerspectivesWarning
  = ModelLacksModelId String
  | ModelLacksUrl String
  | PropertySynchronizationIncomplete EnumeratedPropertyType RoleType (Array RoleType)
  | RoleSynchronizationIncomplete EnumeratedRoleType RoleType (Array RoleType)
  | RoleBindingSynchronizationIncomplete EnumeratedRoleType RoleType (Array RoleType)
  -- | Author, perspective display name, affected properties, missing evidence, affected receivers.
  | PropertyProvenanceUnverifiable RoleType String (Array EnumeratedPropertyType) EnumeratedRoleType (Array RoleType)
  -- | Includes an explanation of where the binding is needed in the authority queries.
  | PropertyProvenanceBindingUnverifiable RoleType String (Array EnumeratedPropertyType) String EnumeratedRoleType (Array PropertyProvenanceReader)
  | PropertyProvenanceInstallationContext RoleType String (Array EnumeratedPropertyType) ContextType (Array RoleType)
  | PropertyProvenanceIndexedContext RoleType String (Array EnumeratedPropertyType) ContextType (Array RoleType)
  | CalculatedRoleAuthorityUnverifiable RoleType String String EnumeratedRoleType (Array RoleType)
  | PeerPerspectiveOnIndexedRootContext RoleType ContextType
  | OriginFilterSynchronizationIncomplete RoleType String (Maybe ArcPosition)
  | NotificationError StateIdentifier
  | AutomaticActionError StateIdentifier
  | ExternalFunctionError String
  | NoTranslations String
  | NonCriticalError
  -- Delta execution informational messages
  | ExecutingContextDelta String String String
  | ExecutingRoleBindingDelta String String String
  | ExecutingRolePropertyDelta RolePropertyDeltaType RoleInstance EnumeratedPropertyType
  | ExecutingUniverseContextDelta UniverseContextDeltaType ContextInstance ContextType
  | ExecutingUniverseRoleDelta UniverseRoleDeltaType ContextInstance RoleInstance EnumeratedRoleType RoleType
  | ConstructingExternalRole String
  -- Transaction version-management messages
  | TransactionBlockedByVersionGaps
  | SkippingOutdatedDelta String String Int Int
  | VersionConflictIncomingWins String String Int String
  | LateWinnerRederivingProperty String String Int Int
  | VersionConflictIncomingLoses String String Int String
  | ModifyWinsOverDeleteSuppressed String
  | ModifyWinsOverDeleteRestoring String
  -- User interaction
  | MissingResource String String String
  | ConstructContext ContextType (Maybe RoleType) ContextInstance
  -- Resource creation
  | FilledRoleInstance RoleInstance EnumeratedRoleType RoleInstance EnumeratedRoleType
  -- State transitions
  | ContextStateNotValid ContextInstance StateIdentifier
  | AlreadyInContextState ContextInstance StateIdentifier
  | RoleStateNotValid RoleInstance StateIdentifier
  | AlreadyInRoleState RoleInstance StateIdentifier
  | NoContextToBindIn EnumeratedRoleType ContextInstance
  | NoBindings EnumeratedRoleType ContextInstance
  | NoBinding ContextInstance
  | NoBinder ContextInstance
  | NoRoleTypesToCreate EnumeratedRoleType ContextInstance RoleType
  | CannotConstructMinimalSelfPerspective ContextType RoleType
  | ConstructedMinimalSelfPerspective ContextType RoleType
  | NoRoleInstanceToSetProperty EnumeratedPropertyType (Array Value)
  | RoleInstanceAlreadyHasPropertyValue RoleInstance EnumeratedPropertyType (Array Value)
  | NoUserForContextStateEvaluation ContextInstance StateIdentifier
  | ContextStateHasBeenEvaluatedBefore ContextInstance StateIdentifier
  | RoleStateHasBeenEvaluatedBefore RoleInstance StateIdentifier
  | RunContextStateAutomaticAction ContextInstance StateIdentifier
  | RunRoleStateAutomaticAction RoleInstance StateIdentifier
  | RoleIsFunctional EnumeratedRoleType ContextInstance RoleInstance
  | RefusingToOverwritePublishedModelRelease String
  -- Model translation workflow (the String names the translation file or the versioned model).
  | TranslationTableNotUpdated String

type PropertyProvenanceReader =
  { role :: RoleType
  , perspectiveObjects :: Array String
  }

provenanceReceivers :: PerspectivesWarning -> Maybe (Array RoleType)
provenanceReceivers = case _ of
  PropertyProvenanceUnverifiable _ _ _ _ receivers -> Just receivers
  PropertyProvenanceBindingUnverifiable _ _ _ _ _ readers -> Just $ _.role <$> readers
  PropertyProvenanceInstallationContext _ _ _ _ receivers -> Just receivers
  PropertyProvenanceIndexedContext _ _ _ _ receivers -> Just receivers
  CalculatedRoleAuthorityUnverifiable _ _ _ _ receivers -> Just receivers
  _ -> Nothing

filterProvenanceReceivers :: (RoleType -> Boolean) -> PerspectivesWarning -> PerspectivesWarning
filterProvenanceReceivers keep = case _ of
  PropertyProvenanceUnverifiable author perspective properties role receivers ->
    PropertyProvenanceUnverifiable author perspective properties role (filter keep receivers)
  PropertyProvenanceBindingUnverifiable author perspective properties dependency role readers ->
    PropertyProvenanceBindingUnverifiable author perspective properties dependency role (filter (keep <<< _.role) readers)
  PropertyProvenanceInstallationContext author perspective properties context receivers ->
    PropertyProvenanceInstallationContext author perspective properties context (filter keep receivers)
  PropertyProvenanceIndexedContext author perspective properties context receivers ->
    PropertyProvenanceIndexedContext author perspective properties context (filter keep receivers)
  CalculatedRoleAuthorityUnverifiable author perspective dependency role receivers ->
    CalculatedRoleAuthorityUnverifiable author perspective dependency role (filter keep receivers)
  warning -> warning

showPropertyProvenanceReader :: PropertyProvenanceReader -> String
showPropertyProvenanceReader { role, perspectiveObjects } =
  shortProvenanceName (roletype2string role) <> case perspectiveObjects of
    [] -> " (perspective object unavailable)"
    [ object ] -> " (perspective on '" <> shortProvenanceName object <> "')"
    objects -> " (perspectives on '" <> intercalate "', '" (map shortProvenanceName objects) <> "')"

shortProvenanceName :: String -> String
shortProvenanceName name =
  let
    segments = reverse $ split (Pattern "$") $ fromMaybe name $ last $ split (Pattern "#") name
    selected = case take 3 segments of
      [ property, "External", context ] -> [ property, "External", context ]
      _ -> take 2 segments
  in
    intercalate "$" $ reverse selected

instance showPerspectivesWarning :: Show PerspectivesWarning where
  show (ModelLacksModelId dfid) = "(ModelLacksModelId) The model '" <> dfid <> "' lacks a value for the property ModelIdentification on its Model instance."
  show (ModelLacksUrl dfid) = "(ModelLacksUrl) The model '" <> dfid <> "' lacks a value for the property Url on its Model instance."
  show (RefusingToOverwritePublishedModelRelease documentName) = "(RefusingToOverwritePublishedModelRelease) Refusing to overwrite published model release '" <> documentName <> "'. Publish a new version instead."
  show (TranslationTableNotUpdated source) = "(TranslationTableNotUpdated) The translation table was not updated from '" <> source <> "'. See the error for the cause; correct it and try again."
  show (PropertySynchronizationIncomplete prop source destinations) = "(PropertySynchronizationIncomplete) Modifications to property:\n\t'" <> (unwrap prop) <> "'\n by:\n\t'" <> roletype2string source <> "'\n cannot be sent to:\n\t* " <> intercalate "\n\t* " (map roletype2string destinations) <> "."
  show (RoleSynchronizationIncomplete role source destinations) = "(RoleSynchronizationIncomplete) New (and removed) instances of role type:\n\t'" <> (unwrap role) <> "'\n by:\n\t'" <> roletype2string source <> "'\n cannot be sent to:\n\t* " <> intercalate "\n\t* " (map roletype2string destinations) <> "."
  show (RoleBindingSynchronizationIncomplete role source destinations) = "(RoleBindingSynchronizationIncomplete) Filling (and emptying) instances of role type:\n\t'" <> (unwrap role) <> "'\n by:\n\t'" <> roletype2string source <> "'\n cannot be communicated with:\n\t* " <> intercalate "\n\t* " (map roletype2string destinations) <> "."
  show (PropertyProvenanceUnverifiable author perspective properties role receivers) = "(PropertyProvenanceUnverifiable) Modifications to properties '" <> intercalate "', '" (map unwrap properties) <> "' by:\n\t'" <> roletype2string author <> "'\n through its perspective '" <> perspective <> "' require instances of role type:\n\t'" <> unwrap role <> "'\n outside the guaranteed authority bundle. These receivers have no perspective supplying those instances and may be unable to verify the modifications:\n\t* " <> intercalate "\n\t* " (map roletype2string receivers) <> "."
  show (PropertyProvenanceBindingUnverifiable author perspective properties dependency role receivers) = "(PropertyProvenanceBindingUnverifiable) The following readers receive changes to properties '" <> intercalate "', '" (map (shortProvenanceName <<< unwrap) properties) <> "' made by '" <> shortProvenanceName (roletype2string author) <> "' through its perspective on '" <> shortProvenanceName perspective <> "', but may be unable to verify that this writer is authorized to change them:\n\t* " <> intercalate "\n\t* " (map showPropertyProvenanceReader receivers) <> ".\nThey lack a synchronizing path supplying the binding of '" <> shortProvenanceName (unwrap role) <> "' needed to reconstruct that authority. This binding is used in " <> dependency <> "."
  show (PropertyProvenanceInstallationContext author perspective properties context receivers) = "(PropertyProvenanceInstallationContext) Modifications to properties '" <> intercalate "', '" (map unwrap properties) <> "' by '" <> roletype2string author <> "' through perspective '" <> perspective <> "' export indexed root context '" <> unwrap context <> "' as evaluation-context evidence to receivers without a perspective on its External role:\n\t* " <> intercalate "\n\t* " (map roletype2string receivers) <> ". This may disclose installation bookkeeping. Prefer authority in the shared target context."
  show (PropertyProvenanceIndexedContext author perspective properties context receivers) = "(PropertyProvenanceIndexedContext) Modifications to properties '" <> intercalate "', '" (map unwrap properties) <> "' by '" <> roletype2string author <> "' through perspective '" <> perspective <> "' require an indexed lookup of context '" <> unwrap context <> "'. These receivers evaluate that lookup using their own installation's index, which need not select the sender's instance:\n\t* " <> intercalate "\n\t* " (map roletype2string receivers) <> ". Transporting context construction does not preserve the sender's indexed-name resolution. Prefer an explicit shared reference or authority in the target context."
  show (CalculatedRoleAuthorityUnverifiable author perspective dependency role receivers) = "(CalculatedRoleAuthorityUnverifiable) Creating or filling roles by calculated user '" <> roletype2string author <> "' through perspective '" <> perspective <> "' depends on the " <> dependency <> " of '" <> unwrap role <> "'. These receivers lack a synchronizing path supplying it:\n\t* " <> intercalate "\n\t* " (map roletype2string receivers) <> ". Role operations currently use type-level authorization; this warning concerns reconstructing their instance-level authority, not a property-provenance rejection."
  show (PeerPerspectiveOnIndexedRootContext user context) = "(PeerPerspectiveOnIndexedRootContext) User role '" <> roletype2string user <> "' has a perspective with properties on a role of indexed root context '" <> unwrap context <> "'. This can lead to synchronization with peers and is not recommended. Use a calculated user role that reduces to 'me' for local-only access."
  show (OriginFilterSynchronizationIncomplete user perspective position) = "(OriginFilterSynchronizationIncomplete) User role '" <> roletype2string user <> "' has a perspective on '" <> perspective <> "'" <> maybe "" (\p -> " at " <> show p) position <> " whose object or calculated subject uses an origin-dependent filter. Selected objects and subsequent updates may not synchronize reliably with other users."
  show (NotificationError stateId) = "(NotificationError) Error on notifying in state " <> unwrap stateId
  show (AutomaticActionError stateId) = "(AutomaticActionError) Error on executing automatic action in state " <> unwrap stateId
  show (ExternalFunctionError fname) = "(ExternalFunctionError) External library function '" <> fname <> "' resulted in an error."
  show (NoTranslations domain) = "(NoTranslations) No translations found for domain '" <> domain <> "'."
  show (NonCriticalError) = "(NonCriticalError) An error occurred, but it was caught and handled, so the system can continue running. Check the error message for details."
  show (ExecutingContextDelta deltaType contextInstance roleInstance) = "(ExecutingContextDelta) " <> deltaType <> " to/from " <> contextInstance <> " and " <> roleInstance
  show (ExecutingRoleBindingDelta deltaType filled filler) = "(ExecutingRoleBindingDelta) " <> deltaType <> " of " <> filled <> " (to) " <> filler
  show (ExecutingRolePropertyDelta deltaType roleId property) = "(ExecutingRolePropertyDelta) " <> show deltaType <> " for " <> show roleId <> " and property " <> show property
  show (ExecutingUniverseContextDelta deltaType contextId contextType) = "(ExecutingUniverseContextDelta) " <> show deltaType <> " with id " <> show contextId <> " and with type " <> show contextType
  show (ExecutingUniverseRoleDelta deltaType contextId roleInstance roleType subject) = "(ExecutingUniverseRoleDelta) " <> show deltaType <> " for/from " <> show contextId <> " with id " <> show roleInstance <> " with type " <> show roleType <> " for user role " <> show subject
  show (ConstructingExternalRole contextId) = "(ConstructingExternalRole) ConstructExternalRole in " <> contextId
  show TransactionBlockedByVersionGaps = "(TransactionBlockedByVersionGaps) Transaction blocked: version gaps detected. Storing as pending."
  show (SkippingOutdatedDelta resourceKey deltaType resourceVersion localVersion) = "(SkippingOutdatedDelta) Skipping outdated delta for " <> resourceKey <> " (" <> deltaType <> ") (incoming version " <> show resourceVersion <> " < local " <> show localVersion <> ")"
  show (VersionConflictIncomingWins resourceKey deltaType resourceVersion author) = "(VersionConflictIncomingWins) Version conflict for " <> resourceKey <> " (" <> deltaType <> ") at version " <> show resourceVersion <> ": incoming author " <> author <> " wins."
  show (LateWinnerRederivingProperty resourceKey deltaType resourceVersion localVersion) = "(LateWinnerRederivingProperty) Late delta for " <> resourceKey <> " (" <> deltaType <> ") wins at version " <> show resourceVersion <> " (local " <> show localVersion <> "); re-deriving the property from its history."
  show (VersionConflictIncomingLoses resourceKey deltaType resourceVersion author) = "(VersionConflictIncomingLoses) Version conflict for " <> resourceKey <> " (" <> deltaType <> ") at version " <> show resourceVersion <> ": incoming author " <> author <> " loses."
  show (ModifyWinsOverDeleteSuppressed resourceKey) = "(ModifyWinsOverDeleteSuppressed) Modify-wins-over-delete: suppressing deletion of " <> resourceKey <> " because concurrent sub-resource modifications exist."
  show (ModifyWinsOverDeleteRestoring roleInstanceId) = "(ModifyWinsOverDeleteRestoring) Modify-wins-over-delete: restoring role " <> roleInstanceId <> " to apply incoming modification."
  show (MissingResource resourceKind instanceDisplay typeName) =
    "De " <> resourceKind <> " " <> instanceDisplay
      <> ", een "
      <> typeName
      <> " is niet langer beschikbaar, maar er wordt nog wel naar verwezen."
      <> " Dat kan vanuit een andere rol of context zijn, maar ook vanuit het klembord of de vastgeprikte contexten."
      <> " Wil je deze "
      <> resourceKind
      <> " definitief verwijderen of juist herstellen?"
  show (ConstructContext contextType mAuthorizedRole contextInstance) =
    "(ConstructContext) Constructing context of type " <> show contextType
      <> " with id "
      <> show contextInstance
      <> case mAuthorizedRole of
        Just authorizedRole -> " in authorized role " <> show authorizedRole
        Nothing -> ""
  show (FilledRoleInstance filled filledType filler fillerType) =
    "(FilledRoleInstance) Filled role instance " <> show filled <> " of type " <> " " <> show filledType <> " by filler " <> show filler <> " of type " <> " " <> show fillerType
  show (ContextStateNotValid contextInstance stateId) =
    "(ContextStateNotValid) Context " <> show contextInstance <> " is not in state " <> show stateId
  show (AlreadyInContextState contextInstance stateId) =
    "(AlreadyInContextState) Context " <> show contextInstance <> " is already in state " <> show stateId
  show (RoleStateNotValid roleInstance stateId) =
    "(RoleStateNotValid) Role " <> show roleInstance <> " is not in state " <> show stateId
  show (AlreadyInRoleState roleInstance stateId) =
    "(AlreadyInRoleState) Role " <> show roleInstance <> " is already in state " <> show stateId
  show (NoContextToBindIn qualifiedRoleIdentifier contextId) =
    "(NoContextToBindIn) No context to create and fill a role " <> show qualifiedRoleIdentifier <> " in context " <> show contextId
  show (NoBindings qualifiedRoleIdentifier contextId) =
    "(NoBindings) No role instances found to create and fill role of type " <> show qualifiedRoleIdentifier <> " in context " <> show contextId
  show (NoBinding contextId) =
    "(NoBinding) No filler found in context " <> show contextId
  show (NoBinder contextId) =
    "(NoBinder) No role instance found to fill in context " <> show contextId
  show (NoRoleTypesToCreate qualifiedRoleIdentifier ctxt roleType) =
    "(NoRoleTypesToCreate) User " <> show roleType <> " has no perspective on role " <> show qualifiedRoleIdentifier <> " or its specialisations in context " <> show ctxt
  show (CannotConstructMinimalSelfPerspective contextType roleType) =
    "(CannotConstructMinimalSelfPerspective) Cannot construct a minimal self-perspective for context type " <> show contextType <> " and role type " <> show roleType
  show (ConstructedMinimalSelfPerspective contextType roleType) =
    "(ConstructedMinimalSelfPerspective) Constructed a minimal self-perspective for context type " <> show contextType <> " and role type " <> show roleType
  show (NoRoleInstanceToSetProperty property value) = "(NoRoleInstanceToSetProperty) No role instance found for property " <> unwrap property <> " to set value " <> show value
  show (RoleInstanceAlreadyHasPropertyValue roleInstance property value) = "(RoleInstanceAlreadyHasPropertyValue) Role instance " <> show roleInstance <> " already has value " <> show value <> " for property " <> unwrap property
  show (NoUserForContextStateEvaluation contextInstance stateIds) = "(NoUserForContextStateEvaluation) No user role instance found for context " <> show contextInstance <> " to evaluate states " <> show stateIds
  show (ContextStateHasBeenEvaluatedBefore contextInstance stateId) = "(ContextStateHasBeenEvaluatedBefore) State " <> show stateId <> " has already been evaluated for context " <> show contextInstance
  show (RoleStateHasBeenEvaluatedBefore roleInstance stateId) = "(RoleStateHasBeenEvaluatedBefore) State " <> show stateId <> " has already been evaluated for role " <> show roleInstance
  show (RunContextStateAutomaticAction contextInstance stateId) = "(RunContextStateAutomaticAction) Running automatic action for state " <> show stateId <> " in context " <> show contextInstance
  show (RunRoleStateAutomaticAction roleInstance stateId) = "(RunRoleStateAutomaticAction) Running automatic action for state " <> show stateId <> " in role " <> show roleInstance
  show (RoleIsFunctional roleType contextInstance roleInstance) = "(RoleIsFunctional) Role type " <> show roleType <> " is functional in context " <> show contextInstance <> " and already has an instance: " <> show roleInstance