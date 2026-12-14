-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joop.ringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

-- | Decide which declarations of a model keep the stable identities recorded in the baseline mapping.
-- | Modeller annotations (`<previously: Name>`, `<<new>>`) are validated first. Without an annotation,
-- | a rename is accepted only when the evidence is unambiguous; otherwise compilation must stop and
-- | ask the modeller. See docsources/stable-id-mapping.md.
module Perspectives.Sidecar.IdentityDecisions
  ( AnnotatedDeclaration
  , IdentityProblem
  , decideIdentities
  ) where

import Prelude

import Control.Alt ((<|>))

import Data.Array (any, elem, filter, foldl, head, length, nub, null, snoc, sort, sortWith)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), drop, indexOf, lastIndexOf, stripSuffix, take)
import Data.String.Common (joinWith)
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as OBJ
import Perspectives.Identifiers (isModelUri)
import Perspectives.Parsing.Arc.AST (IdentityAnnotation(..))
import Perspectives.Parsing.Arc.Position (ArcPosition)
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
import Perspectives.Sidecar.UniqueTypeNames (IdentityDecisions, buildActionAliases, buildStateAliasesTopologically, stateCandidateIndex)

-- | An identity annotation attached to the current declaration `fqn` of the given category
-- | ("context", "role", "property" or "view").
type AnnotatedDeclaration =
  { category :: String
  , fqn :: String
  , annotation :: IdentityAnnotation
  , start :: ArcPosition
  , end :: ArcPosition
  }

type IdentityProblem = { message :: String, start :: ArcPosition, end :: ArcPosition }

-- `confirmed` holds renames that the baseline already records; they only serve to resolve child names.
type CategoryDecisions =
  { aliases :: Object String
  , confirmed :: Object String
  , assigned :: Object String
  , fresh :: Array String
  , problems :: Array IdentityProblem
  }

type CategorySpec s =
  { label :: String
  , nested :: Boolean
  , old :: Object s
  , current :: Object s
  , cuids :: Object String
  , aliases :: Object String
  , parentAliases :: Object String
  -- The baseline's aliases of the parent category, to resolve names under a parent renamed earlier.
  , previousParentAliases :: Object String
  -- Declarations whose identity follows another decision (External roles, public proxies) are excluded.
  , followed :: Array String
  , incompatibility :: s -> s -> Maybe String
  , evidence :: s -> s -> Boolean
  , annotations :: Array AnnotatedDeclaration
  , modelNamespace :: String
  , positionOf :: String -> ArcPosition
  }

type Progress =
  { aliases :: Object String
  , confirmed :: Object String
  , assigned :: Object String
  , fresh :: Array String
  , problems :: Array IdentityProblem
  , claimed :: Array String
  , resolved :: Array String
  }

decideIdentities
  :: forall r
   . { contexts :: Object ContextKeySnapshot
     , roles :: Object RoleKeySnapshot
     , properties :: Object PropertyKeySnapshot
     , views :: Object ViewKeySnapshot
     , states :: Object StateKeySnapshot
     , actions :: Object ActionKeySnapshot
     , contextIndividualKeys :: Object ContextIndividualKeySnapshot
     , roleIndividualKeys :: Object RoleIndividualKeySnapshot
     | r
     }
  -> StableIdMapping
  -> String
  -> Array AnnotatedDeclaration
  -> (String -> ArcPosition)
  -> Either (Array IdentityProblem) IdentityDecisions
decideIdentities cur previous modelNamespace annotations positionOf =
  let
    modelPosition = positionOf modelNamespace
    domainProblems = annotations # filter (\a -> a.category == "context" && isModelUri a.fqn) <#> \a ->
      { message: "Identity annotations are not supported on the domain declaration; a model keeps the identity of its model URI."
      , start: a.start
      , end: a.end
      }
    annotationsFor category = filter (\a -> a.category == category && not (isModelUri a.fqn)) annotations

    missingSnapshots :: forall a b. String -> Object a -> Object String -> Object b -> Array IdentityProblem
    missingSnapshots label old cuids current =
      if OBJ.isEmpty old && not (OBJ.isEmpty cuids) && not (OBJ.isEmpty current) then
        [ { message: "The baseline mapping records " <> label <> " identities but no snapshots of their declarations, so renamed " <> label <> "s cannot be checked. Rebuild against a baseline produced by a recent compiler."
          , start: modelPosition
          , end: modelPosition
          }
        ]
      else []

    contexts = decideCategory
      { label: "context"
      , nested: true
      , old: previous.contextKeys
      , current: cur.contexts
      , cuids: previous.contextCuids
      , aliases: previous.contexts
      , parentAliases: OBJ.empty
      , previousParentAliases: previous.contexts
      , followed: []
      , incompatibility: \_ _ -> Nothing
      , evidence: \o n -> sameNonEmpty (filter (_ /= "External") (localName <$> o.roles)) (filter (_ /= "External") (localName <$> n.roles))
      , annotations: annotationsFor "context"
      , modelNamespace
      , positionOf
      }

    -- External roles follow their context; public proxies follow their public role.
    externals = filter (\fqn -> localName fqn == "External") (OBJ.keys cur.roles <> OBJ.keys previous.roleKeys)
    isProxy roles fqn = case stripSuffix (Pattern "Proxy") fqn of
      Just base -> OBJ.member base roles && declaredPublic roles fqn
      Nothing -> false
    proxies = filter (isProxy cur.roles) (OBJ.keys cur.roles) <> filter (isProxy previous.roleKeys) (OBJ.keys previous.roleKeys)

    rolesRaw = decideCategory
      { label: "role"
      , nested: false
      , old: previous.roleKeys
      , current: cur.roles
      , cuids: previous.roleCuids
      , aliases: previous.roles
      , parentAliases: OBJ.union contexts.aliases contexts.confirmed
      , previousParentAliases: previous.contexts
      , followed: externals <> proxies
      , incompatibility: roleIncompatibility
      , evidence: \o n -> sameNonEmpty (localName <$> o.properties) (localName <$> n.properties) && sameSet (localName <$> o.bindingTypes) (localName <$> n.bindingTypes)
      , annotations: annotationsFor "role"
      , modelNamespace
      , positionOf
      }
    roles = followRoles contexts rolesRaw

    properties = decideCategory
      { label: "property"
      , nested: false
      , old: previous.propertyKeys
      , current: cur.properties
      , cuids: previous.propertyCuids
      , aliases: previous.properties
      , parentAliases: OBJ.union roles.aliases roles.confirmed
      , previousParentAliases: previous.roles
      , followed: []
      , incompatibility: \_ _ -> Nothing
      , evidence: \_ _ -> false
      , annotations: annotationsFor "property"
      , modelNamespace
      , positionOf
      }

    views = decideCategory
      { label: "view"
      , nested: false
      , old: previous.viewKeys
      , current: cur.views
      , cuids: previous.viewCuids
      , aliases: previous.views
      , parentAliases: OBJ.union roles.aliases roles.confirmed
      , previousParentAliases: previous.roles
      , followed: []
      , incompatibility: \_ _ -> Nothing
      , evidence: \o n -> sameNonEmpty (localName <$> o.properties) (localName <$> n.properties)
      , annotations: annotationsFor "view"
      , modelNamespace
      , positionOf
      }

    namespaceAliases = OBJ.union contexts.aliases roles.aliases
    states = decideStates namespaceAliases
    actions = decideActions roles.aliases

    contextIndividuals = individualAliases contexts.aliases previous.contextIndividualKeys cur.contextIndividualKeys
    roleIndividuals = individualAliases roles.aliases previous.roleIndividualKeys cur.roleIndividualKeys

    problems = domainProblems
      <> missingSnapshots "context" previous.contextKeys previous.contextCuids cur.contexts
      <> missingSnapshots "role" previous.roleKeys previous.roleCuids cur.roles
      <> missingSnapshots "property" previous.propertyKeys previous.propertyCuids cur.properties
      <> missingSnapshots "view" previous.viewKeys previous.viewCuids cur.views
      <> missingSnapshots "state" previous.stateKeys previous.stateCuids cur.states
      <> missingSnapshots "action" previous.actionKeys previous.actionCuids cur.actions
      <> contexts.problems
      <> roles.problems
      <> properties.problems
      <> views.problems
      <> states.problems
      <> actions.problems
  in
    if null problems then Right
      { aliases:
          { contexts: contexts.aliases
          , roles: roles.aliases
          , properties: properties.aliases
          , views: views.aliases
          , states: states.aliases
          , actions: actions.aliases
          }
      , assigned:
          { contexts: contexts.assigned
          , roles: roles.assigned
          , properties: properties.assigned
          , views: views.assigned
          , states: OBJ.empty
          , actions: OBJ.empty
          }
      , fresh:
          { contexts: contexts.fresh
          , roles: roles.fresh
          , properties: properties.fresh
          , views: views.fresh
          , states: []
          , actions: []
          }
      , contextIndividuals
      , roleIndividuals
      }
    else Left problems
  where
  declaredPublic :: forall a. Object { declarationKind :: Maybe String | a } -> String -> Boolean
  declaredPublic roles fqn = case OBJ.lookup fqn roles of
    Just { declarationKind } -> declarationKind == Just "public"
    Nothing -> false

  roleIncompatibility :: RoleKeySnapshot -> RoleKeySnapshot -> Maybe String
  roleIncompatibility o n =
    if differs o.roleKind n.roleKind || differs o.declarationKind n.declarationKind then
      Just ("a " <> describe o <> " role cannot continue as a " <> describe n <> " role")
    else Nothing
    where
    differs (Just a) (Just b) = a /= b
    differs _ _ = false
    describe s = fromMaybe "" s.declarationKind <> (if isJust s.declarationKind then " " else "") <> fromMaybe "" s.roleKind

  -- Apply context decisions to External roles and role decisions to public proxies.
  followRoles :: CategoryDecisions -> CategoryDecisions -> CategoryDecisions
  followRoles contexts roles =
    let
      -- Pairs of (old, new) parents: renamed parents, and parents restored under their own name.
      follow suffix parentAliases parentAssigned parentFresh acc =
        let
          renamedParents = OBJ.toUnfoldable parentAliases :: Array (Tuple String String)
          restoredParents = (\k -> Tuple k k) <$> filter (\k -> not (elem k (OBJ.values parentAliases))) (OBJ.keys parentAssigned)
          renamed = foldl
            ( \a (Tuple oldParent newParent) ->
                let
                  old = oldParent <> suffix
                  new = newParent <> suffix
                in
                  case identityOf old of
                    Just c | OBJ.member new cur.roles ->
                      a { aliases = if old == new then a.aliases else OBJ.insert old new a.aliases, assigned = OBJ.insert new c a.assigned }
                    _ -> a
            )
            acc
            (renamedParents <> restoredParents)
        in
          renamed { fresh = renamed.fresh <> filter (flip OBJ.member cur.roles) ((_ <> suffix) <$> parentFresh) }
      identityOf name = case OBJ.lookup name previous.roleCuids of
        Just c -> Just c
        Nothing -> OBJ.lookup name previous.roles >>= flip OBJ.lookup previous.roleCuids
      withExternals = follow "$External" contexts.aliases contexts.assigned contexts.fresh roles
      publicAliases = OBJ.filterWithKey (\k v -> declaredPublic previous.roleKeys k && declaredPublic cur.roles v) withExternals.aliases
      publicAssigned = OBJ.filterWithKey (\k _ -> declaredPublic cur.roles k) withExternals.assigned
      publicFresh = filter (declaredPublic cur.roles) withExternals.fresh
    in
      follow "Proxy" publicAliases publicAssigned publicFresh withExternals

  decideCategory :: forall s. CategorySpec s -> CategoryDecisions
  decideCategory spec =
    let
      currentNames = OBJ.keys spec.current
      isOld name = OBJ.member name spec.old
      isCurrent name = OBJ.member name spec.current
      identityOf name = case OBJ.lookup name spec.cuids of
        Just c -> Just c
        Nothing -> OBJ.lookup name spec.aliases >>= flip OBJ.lookup spec.cuids
      start0 = { aliases: OBJ.empty, confirmed: OBJ.empty, assigned: OBJ.empty, fresh: [], problems: [], claimed: [], resolved: spec.followed } :: Progress

      problemAt :: String -> ArcPosition -> ArcPosition -> Progress -> Progress
      problemAt message start end p = p { problems = snoc p.problems { message, start, end } }

      problemFor :: String -> String -> Progress -> Progress
      problemFor fqn message = let pos = spec.positionOf fqn in problemAt message pos pos

      normalizeParent :: Progress -> String -> String
      normalizeParent p parent = fromMaybe parent (OBJ.lookup parent (parentMap p))

      parentMap p = if spec.nested then OBJ.unions [ p.aliases, p.confirmed, spec.parentAliases ] else spec.parentAliases

      renamedFrom :: Object String -> String -> Array String
      renamedFrom aliases parent = filter (\k -> OBJ.lookup k aliases == Just parent) (OBJ.keys aliases)

      -- The previous name of the parent: renamed in this compilation, or else unchanged or renamed earlier.
      resolvePrevious :: Progress -> AnnotatedDeclaration -> String -> String
      resolvePrevious p a name
        | isModelUri name = name
        | isJust (indexOf (Pattern "$") name) = spec.modelNamespace <> "$" <> name
        | otherwise =
            let
              parent = namespace a.fqn
              parents = case renamedFrom (parentMap p) parent of
                [] -> [ parent ] <> renamedFrom spec.previousParentAliases parent
                renamed -> renamed
              candidates = (_ <> "$" <> name) <$> parents
            in
              fromMaybe (parent <> "$" <> name) (head (filter (isJust <<< identityOf) candidates) <|> head candidates)

      qualified name = isModelUri name || isJust (indexOf (Pattern "$") name)

      -- `<<new>>` and qualified `<previously: …>` annotations do not depend on parent decisions.
      early a = case a.annotation of
        NewIdentity -> true
        PreviouslyNamed name -> qualified name

      validate :: Progress -> AnnotatedDeclaration -> Progress
      validate p a@{ fqn: n } = case a.annotation of
        NewIdentity -> case OBJ.lookup n spec.old, OBJ.lookup n spec.current of
          Just o, Just c | isJust (spec.incompatibility o c) -> p { fresh = snoc p.fresh n, resolved = snoc p.resolved n }
          Just _, _ -> p { resolved = snoc p.resolved n }
          Nothing, _ | isJust (identityOf n) -> p { fresh = snoc p.fresh n, resolved = snoc p.resolved n }
          _, _ -> p { resolved = snoc p.resolved n }
        PreviouslyNamed name ->
          let
            x = resolvePrevious p a name
            here = problemAt
            pn = p { resolved = snoc p.resolved n }
          in
            case identityOf x of
              Nothing -> here ("`<previously: " <> name <> ">`: the baseline mapping has no " <> spec.label <> " " <> display x <> ". Check the name, or remove the annotation if " <> display n <> " is new.") a.start a.end pn
              Just c
                | x /= n && isCurrent x -> here (display x <> " is still declared, so " <> display n <> " cannot continue its identity. Remove the annotation or rename " <> display x <> ".") a.start a.end pn
                | elem x p.claimed -> here ("Another declaration already continues the identity of " <> display x <> ".") a.start a.end pn
                | otherwise -> case identityOf n of
                    Just h | h == c && isOld n -> pn { claimed = snoc pn.claimed x, confirmed = if x == n then pn.confirmed else OBJ.insert x n pn.confirmed }
                    Just _ | isOld n -> here (display n <> " already has a different stable identity, so it cannot continue " <> display x <> ". If the baseline recorded the wrong decision, rebuild against the intended baseline.") a.start a.end pn
                    _ -> case filter (\m -> m /= n && identityOf m == Just c && not (elem m p.fresh)) currentNames of
                      [] | any (\v -> v == c) (OBJ.values p.assigned) -> here ("Another declaration already continues the identity of " <> display x <> ".") a.start a.end pn
                      [] -> case OBJ.lookup x spec.old, OBJ.lookup n spec.current of
                        Just o, Just cn | Just reason <- spec.incompatibility o cn -> here (display n <> " cannot continue " <> display x <> ": " <> reason <> ".") a.start a.end pn
                        _, _ -> pn
                          { aliases = if x == n then pn.aliases else OBJ.insert x n pn.aliases
                          , assigned = OBJ.insert n c pn.assigned
                          , fresh = filter (_ /= n) pn.fresh
                          , claimed = snoc pn.claimed x
                          }
                      owners -> here ("The identity of " <> display x <> " now belongs to " <> joinWith ", " (display <$> owners) <> ". Use `<<new>>` if " <> display n <> " is a new " <> spec.label <> ".") a.start a.end pn

      removedAt :: Progress -> Maybe Int -> Array String
      removedAt p mdepth =
        let
          atDepth r = case mdepth of
            Nothing -> true
            Just d -> depth r == d
        in
          sort $ filter (\r -> not (isCurrent r) && not (elem r p.claimed) && not (elem r spec.followed) && atDepth r) (OBJ.keys spec.old)

      added :: Progress -> Array String
      added p = filter (\a -> not (isOld a) && not (elem a p.resolved)) currentNames

      plausible :: Progress -> String -> String -> Boolean
      plausible p r a = case OBJ.lookup r spec.old, OBJ.lookup a spec.current of
        Just o, Just c -> isNothing (spec.incompatibility o c) && (normalizeParent p (namespace r) == namespace a || localName r == localName a)
        _, _ -> false

      confident :: Progress -> String -> String -> Boolean
      confident p r a = case OBJ.lookup r spec.old, OBJ.lookup a spec.current of
        Just o, Just c -> isNothing (identityOf a)
          && (normalizeParent p (namespace r) <> "$" <> localName r == a || (normalizeParent p (namespace r) == namespace a && spec.evidence o c))
        _, _ -> false

      infer :: Maybe Int -> Progress -> Progress
      infer mdepth p0 = foldl step p0 (removedAt p0 mdepth)
        where
        step p r =
          let
            candidates = filter (plausible p r) (added p)
            rivals a = filter (\r' -> plausible p r' a) (removedAt p Nothing)
          in
            case candidates, identityOf r of
              [ a ], Just c | rivals a == [ r ] && confident p r a ->
                p { aliases = OBJ.insert r a p.aliases, assigned = OBJ.insert a c p.assigned, resolved = snoc p.resolved a, claimed = snoc p.claimed r }
              [], _ -> p
              _, _ -> case head candidates of
                Just first -> problemFor first
                  ( "Uncertain identity of " <> spec.label <> " " <> display r <> ": it is no longer declared, and "
                      <> joinWith ", " (display <$> candidates)
                      <> (if length candidates == 1 then " may continue it" else " may each continue it")
                      <> ". Write `<previously: "
                      <> localName r
                      <> ">` after the name of the declaration that continues it, or `<<new>>` after the name of each new "
                      <> spec.label
                      <> "."
                  )
                  p
                Nothing -> p

      byDepth = if spec.nested then nub (sort ((depth <<< _.fqn <$> spec.annotations) <> (depth <$> OBJ.keys spec.old))) else []
      local p a = case a.annotation of
        PreviouslyNamed name -> not (qualified name) && not (elem a.fqn p.resolved)
        _ -> false

      afterEarly = foldl validate start0 (sortWith _.fqn (filter early spec.annotations))
      afterGroups =
        if spec.nested then foldl
          ( \p d ->
              infer (Just d) (foldl validate p (filter (\a -> depth a.fqn == d && local p a) spec.annotations))
          )
          afterEarly
          byDepth
        else infer Nothing (foldl validate afterEarly (filter (local afterEarly) spec.annotations))

      -- Remaining same-name declarations whose kind changed, and reused historical names.
      final = foldl
        ( \p n -> case OBJ.lookup n spec.old, OBJ.lookup n spec.current of
            Just o, Just c | Just reason <- spec.incompatibility o c, not (elem n p.resolved) ->
              problemFor n (display n <> " keeps its name, but " <> reason <> ". Write `<<new>>` after its name to give it a new identity.") p
            Nothing, Just _ | not (elem n p.resolved) && not (elem n (OBJ.values p.aliases)) -> case identityOf n of
              Just c -> problemFor n
                ( display n <> " reuses the name of an earlier " <> spec.label <> ". Write `<<new>>` after its name for a new identity"
                    <>
                      ( if any (\m -> m /= n && identityOf m == Just c) currentNames then "."
                        else ", or `<previously: " <> localName n <> ">` to restore the earlier identity."
                      )
                )
                p
              Nothing -> p
            _, _ -> p
        )
        afterGroups
        currentNames
    in
      { aliases: final.aliases, confirmed: final.confirmed, assigned: final.assigned, fresh: final.fresh, problems: final.problems }

  decideStates :: Object String -> { aliases :: Object String, problems :: Array IdentityProblem }
  decideStates namespaceAliases =
    let
      oldStates = OBJ.filterKeys (\k -> not (OBJ.member k cur.states)) previous.stateKeys
      aliases = buildStateAliasesTopologically oldStates namespaceAliases OBJ.empty (stateCandidateIndex cur.states previous.stateCuids)
      removed = filter (\k -> not (OBJ.member k aliases)) (OBJ.keys oldStates)
      addedStates = filter (\k -> not (OBJ.member k previous.stateCuids) && not (elem k (OBJ.values aliases))) (OBJ.keys cur.states)
      normalize ns = fromMaybe ns (OBJ.lookup ns namespaceAliases)
    in
      { aliases
      , problems: removed >>= \s -> case filter (\t -> namespace t == normalize (namespace s)) addedStates of
          [] -> []
          ts ->
            let
              pos = positionOf (namespace (fromMaybe s (head ts)))
            in
              [ { message: "Uncertain identity of state " <> display s <> ": it is no longer declared, and " <> joinWith ", " (display <$> ts)
                    <> " was added. States cannot carry identity annotations: rename a state and change its condition in separate saves, and save the removal of a state before adding an unrelated one."
                , start: pos
                , end: pos
                }
              ]
      }

  decideActions :: Object String -> { aliases :: Object String, problems :: Array IdentityProblem }
  decideActions roleAliases =
    let
      oldActions = OBJ.filterKeys (\k -> not (OBJ.member k cur.actions)) previous.actionKeys
      freshActions = OBJ.filterKeys (\k -> not (OBJ.member k previous.actionCuids)) cur.actions
      aliases = buildActionAliases oldActions OBJ.empty freshActions roleAliases
      removed = filter (\k -> not (OBJ.member k aliases)) (OBJ.keys oldActions)
      addedActions = filter (\k -> not (elem k (OBJ.values aliases))) (OBJ.keys freshActions)
      roleOf snapshots k = fromMaybe (namespace k) (_.declaringRoleFqn <$> OBJ.lookup k snapshots)
      normalize role = fromMaybe role (OBJ.lookup role roleAliases)
    in
      { aliases
      , problems: removed >>= \a -> case filter (\b -> roleOf cur.actions b == normalize (roleOf previous.actionKeys a)) addedActions of
          [] -> []
          bs ->
            let
              pos = positionOf (roleOf cur.actions (fromMaybe a (head bs)))
            in
              [ { message: "Uncertain identity of action " <> display a <> ": it is no longer declared, and " <> joinWith ", " (display <$> bs)
                    <> " was added. Actions cannot carry identity annotations: rename an action and change its body in separate saves, and save the removal of an action before adding an unrelated one."
                , start: pos
                , end: pos
                }
              ]
      }

  individualAliases
    :: forall a
     . Object String
    -> Object { name :: String | a }
    -> Object { name :: String | a }
    -> Object String
  individualAliases parentAliases olds news = foldl
    ( \acc parent -> case OBJ.lookup parent olds, OBJ.lookup (fromMaybe parent (OBJ.lookup parent parentAliases)) news of
        Just o, Just n | o.name /= n.name -> OBJ.insert o.name n.name acc
        _, _ -> acc
    )
    OBJ.empty
    (OBJ.keys olds)

namespace :: String -> String
namespace fqn = case lastIndexOf (Pattern "$") fqn of
  Just i -> take i fqn
  Nothing -> ""

localName :: String -> String
localName fqn = case lastIndexOf (Pattern "$") fqn of
  Just i -> drop (i + 1) fqn
  Nothing -> fqn

depth :: String -> Int
depth fqn = length (filter (_ == '$') (toCharArray fqn))

-- | A name relative to its model, as written in the source.
display :: String -> String
display fqn = case indexOf (Pattern "$") fqn of
  Just i -> drop (i + 1) fqn
  Nothing -> fqn

sameSet :: Array String -> Array String -> Boolean
sameSet a b = sort (nub a) == sort (nub b)

sameNonEmpty :: Array String -> Array String -> Boolean
sameNonEmpty a b = not (null a) && sameSet a b
