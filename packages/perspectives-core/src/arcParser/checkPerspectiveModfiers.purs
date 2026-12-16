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

module Perspectives.Parsing.Arc.PhaseThree.CheckPerspectivesModifiers where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.State (gets) as State
import Control.Monad.Trans.Class (lift)
import Control.Monad.Writer (execWriterT, tell)
import Data.Array (concat, elemIndex, filter, find, head, length, null, nub)
import Data.Foldable (for_, or)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Traversable (for, traverse)
import Foreign.Object (lookup, values)
import Partial.Unsafe (unsafePartial)
import Perspectives.CoreTypes (MonadPerspectives)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Error.Pretty (humanizePerspectivesWarning)
import Perspectives.ErrorLogging (warnModeller)
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseThree, withDomeinFile)
import Perspectives.Parsing.Arc.Position (ArcPosition)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), range, roleInContext2Context, roleInContext2Role)
import Perspectives.Representation.ADT (allLeavesInADT)
import Perspectives.Representation.CalculatedProperty (CalculatedProperty(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.Class.Identifiable (identifier)
import Perspectives.Representation.Class.PersistentType (getCalculatedProperty, getCalculatedRole, getContext, getEnumeratedProperty)
import Perspectives.Representation.Class.Role (Role(..), bindingOfRole, identifierOfRole, kindOfRole, perspectivesOfRole, pos, posOfRole, roleIsFunctional, typeOfRole)
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Perspective (Perspective(..), perspectiveSupportsPropertyWithOneofVerbs)
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(BinaryCombinator, BindVariable, DataTypeGetter, FilterF, SortF, PropertyGetter, RolGetter, VariableLookup, WithFrame))
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType, CalculatedRoleType, EnumeratedPropertyType, EnumeratedRoleType, PropertyType(..), RoleKind(..), RoleType(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Types.ObjectGetters (equalsOrGeneralisesRoleType_, propertiesInPerspective, propertyAliases)
import Perspectives.Warning (PerspectivesWarning(..))

checkPerspectiveModifiers :: PhaseThree Unit
checkPerspectiveModifiers = do
  df@{ id } <- lift $ State.gets _.dfr
  -- Take the DomeinFile from PhaseTwoState and temporarily store it in the cache.
  withDomeinFile
    id
    (DomeinFile df)
    do
      { enumeratedProperties } <- lift $ State.gets _.dfr
      for_ enumeratedProperties checkAuthorOnly
      for_ enumeratedProperties checkSelfOnly
      checkIndexedRootPerspectives
      checkPrivatePerspectiveFilters
      warnings <- originFilterWarnings
      lift $ lift $ for_ warnings \warning -> humanizePerspectivesWarning warning >>= warnModeller

-- A filter's membership is itself observable even when its criterion is not sent.
-- Expand calculated getters and let bindings, but only treat property reads as
-- private dependencies while traversing a filter predicate.
checkPrivatePerspectiveFilters :: PhaseThree Unit
checkPrivatePerspectiveFilters = do
  { enumeratedRoles, calculatedRoles } <- lift $ State.gets _.dfr
  for_ enumeratedRoles \(EnumeratedRole { id, perspectives }) ->
    for_ perspectives (checkPerspective (ENR id))
  for_ calculatedRoles \(CalculatedRole { id, calculation, perspectives }) -> do
    local <- case calculation of
      Q query -> lift $ lift $ calculatesMe query
      _ -> pure false
    unless local $ for_ perspectives \perspective@(Perspective { perspectiveStartPosition }) -> do
      case calculation of
        Q query -> checkQuery (CR id) perspectiveStartPosition false [] [] [] [] query
        _ -> throwError [ UncompiledPerspectiveFilterDependency (CR id) perspectiveStartPosition (unwrap id) ]
      checkPerspective (CR id) perspective
  where
  checkPerspective :: RoleType -> Perspective -> PhaseThree Unit
  checkPerspective role (Perspective { object, perspectiveStartPosition, authorOnly }) =
    unless authorOnly $
      checkQuery role perspectiveStartPosition false [] [] [] [] object

  checkQuery
    :: RoleType
    -> Maybe ArcPosition
    -> Boolean
    -> Array CalculatedRoleType
    -> Array CalculatedPropertyType
    -> Array (Tuple String QueryFunctionDescription)
    -> Array String
    -> QueryFunctionDescription
    -> PhaseThree Unit
  checkQuery role position inside roles properties bindings variables query = case query of
    SQD propertyDomain (PropertyGetter (ENP property)) _ _ _ ->
      when inside $ do
        checkProperty role position property
        case propertyDomain of
          RDOM roleTypes -> for_ (roleInContext2Role <$> allLeavesInADT roleTypes) $
            checkAliases role position property []
          _ -> throwError [ UncompiledPerspectiveFilterDependency role position ("property domain of " <> unwrap property) ]
    SQD _ (PropertyGetter (CP property)) _ _ _
      | not (isJust $ elemIndex property properties) -> do
          CalculatedProperty { calculation } <- lift $ lift $ getCalculatedProperty property
          case calculation of
            Q expression -> checkQuery role position inside roles (properties <> [ property ]) bindings variables expression
            _ -> throwError [ UncompiledPerspectiveFilterDependency role position (unwrap property) ]
    SQD _ (RolGetter (CR calculatedRole)) _ _ _
      | not (isJust $ elemIndex calculatedRole roles) -> do
          CalculatedRole { calculation } <- lift $ lift $ getCalculatedRole calculatedRole
          case calculation of
            Q expression -> checkQuery role position inside (roles <> [ calculatedRole ]) properties bindings variables expression
            _ -> throwError [ UncompiledPerspectiveFilterDependency role position (unwrap calculatedRole) ]
    SQD _ (VariableLookup name) _ _ _
      | not (isJust $ elemIndex name variables) ->
          for_ (filter (\(Tuple name' _) -> name == name') bindings) \(Tuple _ expression) ->
            checkQuery role position inside roles properties bindings (variables <> [ name ]) expression
    UQD _ WithFrame expression _ _ _ -> do
      let localBindings = frameBindings expression
      let inherited = filter (\(Tuple name _) -> not $ anyBinding name localBindings) bindings
      let outerVariables = filter (\name -> not $ anyBinding name localBindings) variables
      checkQuery role position inside roles properties (localBindings <> inherited) outerVariables expression
    UQD _ (BindVariable _) _ _ _ _ -> pure unit
    UQD _ FilterF predicate _ _ _ ->
      checkQuery role position true roles properties bindings variables predicate
    BQD _ (SortF _) source key _ _ _ -> do
      checkQuery role position inside roles properties bindings variables source
      checkQuery role position true roles properties bindings variables key
    UQD _ _ expression _ _ _ ->
      checkQuery role position inside roles properties bindings variables expression
    BQD _ _ left right _ _ _ -> do
      checkQuery role position inside roles properties bindings variables left
      checkQuery role position inside roles properties bindings variables right
    MQD _ _ expressions _ _ _ ->
      for_ expressions (checkQuery role position inside roles properties bindings variables)
    _ -> pure unit

  checkProperty :: RoleType -> Maybe ArcPosition -> EnumeratedPropertyType -> PhaseThree Unit
  checkProperty role position property = do
    EnumeratedProperty { selfonly, authoronly } <- lift $ lift $ getEnumeratedProperty property
    when (selfonly || authoronly) $
      throwError [ PrivatePropertyInPerspectiveFilter role position property ]

  checkAliases :: RoleType -> Maybe ArcPosition -> EnumeratedPropertyType -> Array EnumeratedRoleType -> EnumeratedRoleType -> PhaseThree Unit
  checkAliases role position property visited roleType =
    unless (isJust $ elemIndex roleType visited) do
      aliases <- lift $ lift $ propertyAliases roleType
      for_ (lookup (unwrap property) aliases) (checkProperty role position)
      { enumeratedRoles } <- lift $ State.gets _.dfr
      for_ enumeratedRoles \(EnumeratedRole { id, propertyAliases: candidateAliases, binding: candidateBinding, roleAspects }) ->
        unless (id == roleType || isJust (elemIndex id visited)) do
          let replacement = lookup (unwrap property) candidateAliases
          when (isJust replacement || isJust candidateBinding || not (null roleAspects)) do
            compatible <- lift $ lift $ equalsOrGeneralisesRoleType_ (ENR roleType) (ENR id)
            when compatible do
              for_ replacement (checkProperty role position)
              when (isJust candidateBinding || not (null roleAspects)) $
                checkAliases role position property (visited <> [ roleType ]) id
      binding <- lift $ lift $ bindingOfRole (ENR roleType)
      for_ binding \roleTypes ->
        for_ (roleInContext2Role <$> allLeavesInADT roleTypes) $
          checkAliases role position property (visited <> [ roleType ])

frameBindings :: QueryFunctionDescription -> Array (Tuple String QueryFunctionDescription)
frameBindings (UQD _ WithFrame _ _ _ _) = []
frameBindings (UQD _ (BindVariable name) expression _ _ _) =
  [ Tuple name expression ] <> frameBindings expression
frameBindings (UQD _ _ expression _ _ _) = frameBindings expression
frameBindings (BQD _ _ left right _ _ _) = frameBindings left <> frameBindings right
frameBindings (MQD _ _ expressions _ _ _) = expressions >>= frameBindings
frameBindings _ = []

anyBinding :: String -> Array (Tuple String QueryFunctionDescription) -> Boolean
anyBinding name = isJust <<< elemIndex name <<< map (\(Tuple bound _) -> bound)

newtype OriginFilterBinding = OriginFilterBinding
  { name :: String
  , expression :: QueryFunctionDescription
  , scope :: Array OriginFilterBinding
  }

extendOriginFilterBindings :: Array OriginFilterBinding -> QueryFunctionDescription -> Array OriginFilterBinding
extendOriginFilterBindings scope (UQD _ (BindVariable name) expression _ _ _) =
  [ OriginFilterBinding { name, expression, scope } ] <> scope
extendOriginFilterBindings scope (BQD _ (BinaryCombinator SequenceF) left right _ _ _) =
  extendOriginFilterBindings (extendOriginFilterBindings scope left) right
extendOriginFilterBindings scope _ = scope

-- Only filters used by a perspective's object or calculated subject affect
-- synchronization; state conditions and unused expression bindings do not.
originFilterWarnings :: PhaseThree (Array PerspectivesWarning)
originFilterWarnings = do
  users <- userRolesInModel
  concat <$> for users \user -> do
    let
      subject = case user of
        E role -> typeOfRole role
        C role -> typeOfRole role
    local <- case user of
      C (CalculatedRole { calculation: Q query }) -> lift $ lift $ calculatesMe query
      _ -> pure false
    if local then pure []
    else do
      subjectAffected <- case user of
        C (CalculatedRole { calculation: Q query }) -> affected subject Nothing false [] [] [] query
        _ -> pure false
      concat <$> for (perspectivesOfRole user) \(Perspective { object, displayName, perspectiveStartPosition, authorOnly }) -> do
        objectAffected <-
          if authorOnly then pure false
          else affected subject perspectiveStartPosition false [] [] [] object
        pure $
          if subjectAffected || objectAffected then
            [ OriginFilterSynchronizationIncomplete subject displayName perspectiveStartPosition ]
          else []
  where
  affected
    :: RoleType
    -> Maybe ArcPosition
    -> Boolean
    -> Array CalculatedRoleType
    -> Array CalculatedPropertyType
    -> Array OriginFilterBinding
    -> QueryFunctionDescription
    -> PhaseThree Boolean
  affected role position inside roles properties bindings query = case query of
    SQD _ (VariableLookup "origin") _ _ _ -> pure inside
    SQD _ (VariableLookup name) _ _ _ ->
      case find (\(OriginFilterBinding binding) -> binding.name == name) bindings of
        Just (OriginFilterBinding { expression, scope }) ->
          affected role position inside roles properties scope expression
        Nothing -> pure false
    SQD _ (RolGetter (CR calculatedRole)) _ _ _
      | not (isJust $ elemIndex calculatedRole roles) -> do
          CalculatedRole { calculation } <- lift $ lift $ getCalculatedRole calculatedRole
          case calculation of
            Q expression -> affected role position inside (roles <> [ calculatedRole ]) properties bindings expression
            _ -> throwError [ UncompiledPerspectiveFilterDependency role position (unwrap calculatedRole) ]
    SQD _ (PropertyGetter (CP property)) _ _ _
      | not (isJust $ elemIndex property properties) -> do
          CalculatedProperty { calculation } <- lift $ lift $ getCalculatedProperty property
          case calculation of
            Q expression -> affected role position inside roles (properties <> [ property ]) bindings expression
            _ -> throwError [ UncompiledPerspectiveFilterDependency role position (unwrap property) ]
    UQD _ (BindVariable _) _ _ _ _ -> pure false
    UQD _ FilterF predicate _ _ _ ->
      affected role position true roles properties bindings predicate
    UQD _ _ expression _ _ _ ->
      affected role position inside roles properties bindings expression
    BQD _ (BinaryCombinator SequenceF) left right _ _ _ -> do
      leftAffected <- affected role position inside roles properties bindings left
      rightAffected <- affected role position inside roles properties (extendOriginFilterBindings bindings left) right
      pure $ leftAffected || rightAffected
    BQD _ _ left right _ _ _ ->
      or <$> traverse (affected role position inside roles properties bindings) [ left, right ]
    MQD _ _ expressions _ _ _ ->
      or <$> traverse (affected role position inside roles properties bindings) expressions
    _ -> pure false

checkIndexedRootPerspectives :: PhaseThree Unit
checkIndexedRootPerspectives = do
  userRoles <- userRolesInModel
  for_ userRoles \userRole -> do
    let
      userType = case userRole of
        E role -> typeOfRole role
        C role -> typeOfRole role
    localUser <- lift $ lift $ isLocalUser userRole
    unless localUser $
      for_ (perspectivesOfRole userRole) \perspective@(Perspective { object }) -> do
        properties <- lift $ lift $ propertiesInPerspective perspective
        unless (null properties) case range object of
          RDOM roles ->
            for_ (nub $ roleInContext2Context <$> allLeavesInADT roles) \contextType -> do
              Context { indexedContext, context } <- lift $ lift $ getContext contextType
              when (isJust indexedContext && isNothing context)
                $ lift
                $ lift
                $
                  humanizePerspectivesWarning (PeerPerspectiveOnIndexedRootContext userType contextType)
                    >>= warnModeller
          _ -> pure unit
  where
  isLocalUser (C (CalculatedRole { calculation: Q query })) = calculatesMe query
  isLocalUser _ = pure false

-- Only exempt calculations whose result is provably the local user, not queries that merely contain `me`.
calculatesMe :: QueryFunctionDescription -> MonadPerspectives Boolean
calculatesMe = check []
  where
  check :: Array CalculatedRoleType -> QueryFunctionDescription -> MonadPerspectives Boolean
  check _ (SQD _ (DataTypeGetter MeF) _ _ _) = pure true
  check visited (SQD _ (RolGetter (CR roleType)) _ _ _)
    | not (isJust $ elemIndex roleType visited) = do
        CalculatedRole { calculation } <- getCalculatedRole roleType
        case calculation of
          Q query -> check (visited <> [ roleType ]) query
          _ -> pure false
  check visited (UQD _ WithFrame query _ _ _) = check visited query
  check visited (BQD _ (BinaryCombinator SequenceF) _ result _ _ _) = check visited result
  check visited (BQD _ (BinaryCombinator ComposeF) source (UQD _ FilterF _ _ _ _) _ _ _) = check visited source
  check visited (BQD _ (BinaryCombinator ComposeF) _ result _ _ _) = check visited result
  check visited (BQD _ (BinaryCombinator UnionF) left right _ _ _) = do
    localLeft <- check visited left
    if localLeft then check visited right else pure false
  check _ _ = pure false

findRolesWithProperty :: PropertyType -> PhaseThree (Array EnumeratedRole)
findRolesWithProperty pt = do
  { enumeratedRoles } <- lift $ State.gets _.dfr
  pure $ filter
    (\(EnumeratedRole { properties }) -> isJust $ elemIndex pt properties)
    (values enumeratedRoles)

isPerspectiveOnRoleAndProperty :: RoleType -> PropertyType -> Perspective -> MonadPerspectives Boolean
isPerspectiveOnRoleAndProperty role prop p@(Perspective { roleTypes }) = do
  props <- (propertiesInPerspective p)
  pure ((isJust $ elemIndex prop props) && (isJust $ elemIndex role roleTypes))

findPerspectivesOnProperty :: PropertyType -> PhaseThree (Array { userRole :: Role, objectRole :: EnumeratedRole, perspective :: Perspective })
findPerspectivesOnProperty prop = do
  objectRoles <- findRolesWithProperty prop
  userRoles <- userRolesInModel
  lift $ lift $ execWriterT
    ( for_ objectRoles
        ( \objectRole ->
            for_ userRoles
              \userRole -> for_ (perspectivesOfRole userRole)
                \perspective -> (lift $ isPerspectiveOnRoleAndProperty (ENR $ identifier objectRole) prop perspective) >>=
                  if _ then tell [ { userRole, objectRole, perspective } ]
                  else pure unit
        )
    )

checkAuthorOnly :: EnumeratedProperty -> PhaseThree Unit
checkAuthorOnly (EnumeratedProperty { id: prop, authoronly }) =
  if authoronly then do
    perspectivesAndRoles <- findPerspectivesOnProperty (ENP prop)
    case head perspectivesAndRoles of
      (Just { userRole, objectRole, perspective }) ->
        if ((length perspectivesAndRoles) == 1) then do
          isFunctional <- lift $ lift $ roleIsFunctional userRole
          if isFunctional then throwError [ PerspectiveCannotBeAuthorOnly (identifierOfRole userRole) (posOfRole userRole) (identifier objectRole) (pos objectRole) prop ]
          else pure unit
        else pure unit
      -- Give a warning here?
      Nothing -> pure unit
  else pure unit

userRolesInModel :: PhaseThree (Array Role)
userRolesInModel = do
  { enumeratedRoles, calculatedRoles } <- lift $ State.gets _.dfr
  pure $ (E <$> filter (eq UserRole <<< kindOfRole) (values enumeratedRoles)) <>
    (C <$> (filter (eq UserRole <<< kindOfRole) (values calculatedRoles)))

checkSelfOnly :: EnumeratedProperty -> PhaseThree Unit
checkSelfOnly (EnumeratedProperty { id: prop, selfonly }) =
  if selfonly then do
    perspectivesAndRoles <- findPerspectivesOnProperty (ENP prop)
    perspectivesThatWrite <- pure $ filter
      (\{ perspective } -> perspectiveSupportsPropertyWithOneofVerbs perspective (ENP prop) (PSet [ SetPropertyValue, AddPropertyValue, RemovePropertyValue ]))
      perspectivesAndRoles
    if ((length perspectivesAndRoles) == 1) then unsafePartial case head perspectivesAndRoles of
      (Just { userRole, objectRole, perspective }) -> throwError [ SelfOnlyNeedsTwoRoles (identifierOfRole userRole) (posOfRole userRole) (posOfRole userRole) prop ]
    else void $ for_ perspectivesAndRoles
      ( \{ userRole, objectRole, perspective } ->
          if (unwrap perspective).isSelfPerspective then do
            isFunctional <- lift $ lift $ roleIsFunctional userRole
            isWritingPerspective <- pure $ perspectiveSupportsPropertyWithOneofVerbs perspective (ENP prop) (PSet [ SetPropertyValue, AddPropertyValue, RemovePropertyValue ])
            anotherPerspectiveWrites <-
              if isWritingPerspective then pure $ length perspectivesThatWrite > 1
              else pure $ length perspectivesThatWrite > 0
            if isFunctional || not anotherPerspectiveWrites then throwError $ [ SelfOnlyShouldBeAuthorOnly (identifierOfRole userRole) (posOfRole userRole) (posOfRole userRole) prop ]
            else pure unit
          else pure unit
      )
  else pure unit
