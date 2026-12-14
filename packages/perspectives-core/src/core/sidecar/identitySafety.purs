-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joop.ringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Perspectives.Sidecar.IdentitySafety (identitySafetyErrors) where

import Prelude

import Data.Array (filter, null)
import Data.Maybe (Maybe(..))
import Data.String.Common (joinWith)
import Foreign.Object as Object
import Perspectives.Sidecar.StableIdMapping
  ( ActionKeySnapshot
  , ContextIndividualKeySnapshot
  , ContextKeySnapshot
  , PropertyKeySnapshot
  , RoleIndividualKeySnapshot
  , RoleKeySnapshot
  , StableIdMapping
  , StateKeySnapshot
  , ViewKeySnapshot
  )

-- This is deliberately fail-closed until declarations can carry validated identity decisions.
identitySafetyErrors
  :: forall r
   . { contexts :: Object.Object ContextKeySnapshot
     , roles :: Object.Object RoleKeySnapshot
     , properties :: Object.Object PropertyKeySnapshot
     , views :: Object.Object ViewKeySnapshot
     , states :: Object.Object StateKeySnapshot
     , actions :: Object.Object ActionKeySnapshot
     , contextIndividualKeys :: Object.Object ContextIndividualKeySnapshot
     , roleIndividualKeys :: Object.Object RoleIndividualKeySnapshot
     | r
     }
  -> StableIdMapping
  -> Array String
identitySafetyErrors current previous =
  check "context" previous.contextKeys current.contexts previous.contexts previous.contextCuids
    <> check "role" previous.roleKeys current.roles previous.roles previous.roleCuids
    <> check "property" previous.propertyKeys current.properties previous.properties previous.propertyCuids
    <> check "view" previous.viewKeys current.views previous.views previous.viewCuids
    <> check "state" previous.stateKeys current.states previous.states previous.stateCuids
    <> check "action" previous.actionKeys current.actions previous.actions previous.actionCuids
    <> checkIndividuals "indexed context" (map _.name previous.contextIndividualKeys) (map _.name current.contextIndividualKeys)
    <> checkIndividuals "indexed role" (map _.name previous.roleIndividualKeys) (map _.name current.roleIndividualKeys)
    <> roleKindChanges
  where
  check :: forall a b. String -> Object.Object a -> Object.Object b -> Object.Object String -> Object.Object String -> Array String
  check kind old new aliases cuids =
    let
      added = filter (\name -> not (Object.member name old)) (Object.keys new)
      removed = filter (\name -> not (Object.member name new)) (Object.keys old)
      candidates = if null added then "none" else joinWith ", " added
      reused = filter (\name -> (Object.member name aliases || Object.member name cuids) && not (Object.member name old)) (Object.keys new)
      missingSnapshots = Object.isEmpty old && not (Object.isEmpty cuids) && not (Object.isEmpty new)
    in
      -- A disappearance by itself is an ordinary deletion. Only a simultaneous
      -- addition makes identity continuity uncertain and requires a decision.
      ( if null removed || null added then []
        else removed <#> \name ->
          "Unresolved " <> kind <> " identity: " <> name <> " disappeared. New " <> kind <> " candidates: " <> candidates <> "."
      )
        <>
          ( reused <#> \name ->
              "Unresolved " <> kind <> " identity: " <> name <> " reuses a historical name."
          )
        <>
          if missingSnapshots then
            [ "Unresolved " <> kind <> " identities: the sidecar has CUIDs but no canonical snapshots." ]
          else []

  checkIndividuals :: String -> Object.Object String -> Object.Object String -> Array String
  checkIndividuals kind old new =
    let
      changed = filter
        ( \parent -> case Object.lookup parent old, Object.lookup parent new of
            Just oldName, Just newName -> oldName /= newName
            _, _ -> false
        )
        (Object.keys old)
    in
      changed <#> \parent ->
        "Unresolved " <> kind <> " identity in " <> parent <> ": the indexed name was removed or changed."

  roleKindChanges = Object.keys current.roles >>= \name ->
    case Object.lookup name previous.roleKeys, Object.lookup name current.roles of
      Just old, Just new | incompatible old.roleKind new.roleKind || incompatible old.declarationKind new.declarationKind ->
        [ "Unresolved role identity: " <> name <> " changed role or declaration kind." ]
      _, _ -> []

  incompatible (Just a) (Just b) = a /= b
  incompatible _ _ = false
