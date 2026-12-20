-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joop.ringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Perspectives.Sidecar.IdentityChanges
  ( IdentityChange
  , IdentityReport
  , bundledRevision
  , identityReport
  ) where

import Prelude

import Data.Array (any, filter, length)
import Data.Maybe (Maybe(..), fromMaybe)
import Foreign.Object as Object
import Perspectives.Sidecar.StableIdMapping
  ( ActionUri(..)
  , ContextUri(..)
  , PropertyUri(..)
  , RoleUri(..)
  , StableIdMapping
  , StateUri(..)
  , ViewUri(..)
  , idUriForAction
  , idUriForContext
  , idUriForProperty
  , idUriForRole
  , idUriForState
  , idUriForView
  )

type IdentityChange =
  { kind :: String
  , previous :: String
  , current :: String
  , identity :: String
  , result :: String
  }

type IdentityReport =
  { id :: String
  , revision :: String
  , source :: String
  , baselineAvailable :: Boolean
  , changes :: Array IdentityChange
  }

type Identity = { name :: String, identity :: String }

-- A bundle cannot contain its own CouchDB revision, which depends on its bytes.
bundledRevision :: String
bundledRevision = "(containing bundle)"

-- | Compare canonical snapshots, not the historical alias and CUID entries.
identityReport :: String -> String -> String -> Maybe StableIdMapping -> StableIdMapping -> IdentityReport
identityReport id revision source baseline current =
  { id
  , revision
  , source
  , baselineAvailable: case baseline of
      Nothing -> false
      Just previous -> not (Object.isEmpty previous.contextKeys)
  , changes: case baseline of
      Nothing -> []
      Just previous | not (Object.isEmpty previous.contextKeys) ->
        compareKind "Context" current.contexts (contexts previous) (contexts current)
          <> compareKind "Role" current.roles (roles previous) (roles current)
          <> compareKind "Property" current.properties (properties previous) (properties current)
          <> compareKind "View" current.views (views previous) (views current)
          <> compareKind "State" current.states (states previous) (states current)
          <> compareKind "Action" current.actions (actions previous) (actions current)
          <> compareKind "Indexed context" Object.empty (contextIndividuals previous) (contextIndividuals current)
          <> compareKind "Indexed role" Object.empty (roleIndividuals previous) (roleIndividuals current)
      Just _ -> []
  }
  where
  entries :: forall a. Object.Object a -> (String -> Maybe String) -> Array Identity
  entries keys resolve = Object.keys keys <#> \name ->
    { name, identity: fromMaybe "" (resolve name) }

  contexts m = entries m.contextKeys (idUriForContext m <<< ContextUri)
  roles m = entries m.roleKeys (idUriForRole m <<< RoleUri)
  properties m = entries m.propertyKeys (idUriForProperty m <<< PropertyUri)
  views m = entries m.viewKeys (idUriForView m <<< ViewUri)
  states m = entries m.stateKeys (idUriForState m <<< StateUri)
  actions m = entries m.actionKeys (idUriForAction m <<< ActionUri)
  contextIndividuals m =
    Object.values m.contextIndividualKeys <#> \snapshot ->
      { name: snapshot.name, identity: fromMaybe "" (Object.lookup snapshot.name m.contextIndividuals) }
  roleIndividuals m =
    Object.values m.roleIndividualKeys <#> \snapshot ->
      { name: snapshot.name, identity: fromMaybe "" (Object.lookup snapshot.name m.roleIndividuals) }

compareKind :: String -> Object.Object String -> Array Identity -> Array Identity -> Array IdentityChange
compareKind kind aliases previous current =
  (previous >>= oldRow) <> (current >>= newRow)
  where
  matches identity = filter (\item -> identity /= "" && item.identity == identity)
  candidate old new =
    old.name == new.name
      || Object.lookup old.name aliases == Just new.name
      || (old.identity /= "" && old.identity == new.identity)
  conflicting new = length (filter (flip candidate new) previous) > 1
  conflicts = filter conflicting current
  ambiguousOld old =
    old.identity == ""
      || length (matches old.identity previous) /= 1
      || length (matches old.identity current) > 1
      || any (candidate old) conflicts

  oldRow old =
    let
      newMatches = matches old.identity current
    in
      if ambiguousOld old then
        [ { kind, previous: old.name, current: "", identity: old.identity, result: "ambiguous" } ]
      else case newMatches of
        [ new ] ->
          [ { kind
            , previous: old.name
            , current: new.name
            , identity: old.identity
            , result: if old.name == new.name then "unchanged" else "renamed"
            }
          ]
        _ -> [ { kind, previous: old.name, current: "", identity: old.identity, result: "removed" } ]

  newRow new =
    let
      oldMatches = matches new.identity previous
      newMatches = matches new.identity current
    in
      if new.identity == "" || length newMatches /= 1 || length oldMatches > 1 || conflicting new || any ambiguousOld oldMatches then
        [ { kind, previous: "", current: new.name, identity: new.identity, result: "ambiguous" } ]
      else if length oldMatches == 0 then
        [ { kind, previous: "", current: new.name, identity: new.identity, result: "added" } ]
      else []
