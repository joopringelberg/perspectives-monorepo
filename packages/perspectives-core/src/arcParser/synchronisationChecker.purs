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

module Perspectives.Parsing.Arc.CheckSynchronization where

import Control.Monad.State (State, evalState, execState, get, gets, lift, modify)
import Data.Array (cons, delete, difference, elemIndex, filter, foldM, head, null, union)
import Data.Map (filterKeys, member)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Newtype (unwrap)
import Data.Traversable (for, for_)
import Data.Tuple (Tuple(..))
import Foreign.Object (lookup)
import Partial.Unsafe (unsafePartial)
import Perspectives.Data.EncodableMap (EncodableMap(..))
import Perspectives.Error.Pretty (warnModellerPretty)
import Perspectives.InvertedQuery (InvertedQuery(..))
import Perspectives.InvertedQueryKey (RunTimeInvertedQueryKey(..), deserializeInvertedQueryKey)
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseThree, withDomeinFile)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.Context (contextADT, externalRole)
import Perspectives.Representation.Class.PersistentType (getEnumeratedProperty, getEnumeratedRole)
import Perspectives.Representation.Class.Role (Role(..), allLocallyRepresentedProperties, allRoles, kindOfRole, perspectivesOfRoleType)
import Perspectives.Representation.Context (Context(..))
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.TypeIdentifiers (ContextType, EnumeratedPropertyType, EnumeratedRoleType, PropertyType(..), RoleKind(..), RoleType(..), roletype2string)
import Perspectives.Representation.UserGraph (UserGraph(..), getUserEdges, isInGraph, usersInGraph)
import Perspectives.Warning (PerspectivesWarning(..))
import Control.Monad.Error.Class (try)
import Data.Array (concat, elem, fromFoldable, nub, nubEq) as A
import Data.Either (Either(..), either)
import Data.Foldable (any)
import Foreign.Object (values)
import Perspectives.Query.QueryTypes (Calculation(..), QueryFunctionDescription(..), roleInContext2Role, roleRange)
import Perspectives.Representation.ADT (allLeavesInADT)
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.Class.PersistentType (getCalculatedRole)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..))
import Perspectives.Types.ObjectGetters (propertyVerbs2PropertyArray, roleTypeAspectsClosure)
import Perspectives.CoreTypes (MP, (###=))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType)
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..)) as QF
import Prelude (Unit, bind, discard, identity, not, pure, unit, void, ($), (&&), (<$>), (<<<), (<>), (==), (>>=), (<*>), (=<<))

-----------------------------------------------------------
-- PROJECT THE USER ROLE GRAPH
-----------------------------------------------------------
-- | The startpoints of the projection are the user role types with a modifying perspective.
newtype UserGraphProjection = UserGraphProjection
  { startpoints :: Array RoleType
  , graph :: UserGraph
  , modifiedUserRole :: Maybe RoleType
  }

-- | For an EnumeratedRoleType, return a UserGraph that is restricted to users with a perspective on
-- | that role type that allows them to see the instances.
projectForRoleInstanceDeltas :: Partial => EnumeratedRoleType -> ContextType -> PhaseThree UserGraphProjection
projectForRoleInstanceDeltas etype contextType = do
  UserGraph (EncodableMap edgesObject) <- (lift $ gets (_.userGraph <<< _.dfr))
  contextQueries <- storedQueriesMatching "RTContextKey" case _ of
    RTContextKey { role_origin } -> role_origin == etype
    _ -> false
  roleQueries <- storedQueriesMatching "RTRoleKey" case _ of
    RTRoleKey { context_origin, role_destination } -> context_origin == contextType && role_destination == etype
    _ -> false
  invertedQueries <- pure $ contextQueries <> roleQueries
  -- Expand to EnumeratedRoleTypes, because the UserGraph is in terms of EnumeratedRoleTypes, too.
  users <- usersWithAPerspective invertedQueries
  startpoints <- usersWithAModifyingPerspective invertedQueries
  pure $ UserGraphProjection
    { startpoints
    , graph: UserGraph $ EncodableMap $ filterKeys (criterium users) edgesObject
    , modifiedUserRole: Nothing
    }
  where
  criterium :: Array RoleType -> RoleType -> Boolean
  criterium usersWithAPerspective' userType = isJust $ elemIndex userType usersWithAPerspective'

-- | For an EnumeratedRoleType, return a UserGraph that is restricted to users with a perspective on
-- | that role type that allows them to see the binding.
-- | Because we include Aspects, roles may be in another namespace than the model.
projectForRoleBindingDeltas :: Partial => EnumeratedRoleType -> ContextType -> PhaseThree UserGraphProjection
projectForRoleBindingDeltas etype ctype = do
  UserGraph (EncodableMap edgesObject) <- (lift $ gets (_.userGraph <<< _.dfr))
  fillerQueries <- storedQueriesMatching "RTFillerKey" case _ of
    RTFillerKey { filledRole_origin, filledContext_origin } -> filledRole_origin == etype && filledContext_origin == ctype
    _ -> false
  filledQueries <- storedQueriesMatching "RTFilledKey" case _ of
    RTFilledKey { fillerRole_origin, fillerContext_origin } -> fillerRole_origin == etype && fillerContext_origin == ctype
    _ -> false
  invertedQueries <- pure $ fillerQueries <> filledQueries
  users <- usersWithAPerspective invertedQueries
  startpoints <- usersWithAModifyingPerspective invertedQueries
  pure $ UserGraphProjection
    { startpoints
    , graph: UserGraph $ EncodableMap $ filterKeys (criterium users) edgesObject
    , modifiedUserRole: Nothing
    }
  where
  criterium :: Array RoleType -> RoleType -> Boolean
  criterium usersWithAPerspective' userType = isJust $ elemIndex userType usersWithAPerspective'

-- | For an EnumeratedProperty§Type, return a UserGraph that is restricted to users with a perspective on
-- | that property type.
projectForPropertyDeltas :: Partial => EnumeratedPropertyType -> EnumeratedRoleType -> PhaseThree UserGraphProjection
projectForPropertyDeltas ePropType erole = do
  UserGraph (EncodableMap edgesObject) <- (lift $ gets (_.userGraph <<< _.dfr))
  -- We cannot rely on looking up in the model in state, because Aspect properties
  -- are included. But the entire synchronization check (including this function) is run
  -- in the context of a withDomeinFile call, hence we can just retrieve the property
  -- using getProperty
  EnumeratedProperty { onPropertyDelta } <- lift $ lift $ getEnumeratedProperty ePropType
  users <- usersWithAPerspective (maybe [] identity (lookup (unwrap erole) onPropertyDelta))
  startpoints <- usersWithAModifyingPerspective (maybe [] identity (lookup (unwrap erole) onPropertyDelta))
  eroleRep <- lift $ lift $ getEnumeratedRole erole
  pure $ UserGraphProjection
    { startpoints
    , graph: UserGraph $ EncodableMap $ filterKeys (criterium users) edgesObject
    , modifiedUserRole:
        if UserRole == kindOfRole eroleRep then Just $ ENR erole
        else Nothing
    }
  where
  criterium :: Array RoleType -> RoleType -> Boolean
  criterium usersWithAPerspective' userType = isJust $ elemIndex userType usersWithAPerspective'

usersWithAPerspective :: Partial => Array InvertedQuery -> PhaseThree (Array RoleType)
usersWithAPerspective invertedQueries = foldM
  ( \collectedUsers (InvertedQuery { users }) -> pure $ users `union` collectedUsers
  )
  []
  invertedQueries

usersWithAModifyingPerspective :: Partial => Array InvertedQuery -> PhaseThree (Array RoleType)
usersWithAModifyingPerspective invertedQueries = foldM
  ( \collectedUsers (InvertedQuery { users, modifies }) ->
      if modifies then pure $ users `union` collectedUsers
      else pure collectedUsers
  )
  []
  invertedQueries

storedQueriesMatching :: String -> (RunTimeInvertedQueryKey -> Boolean) -> PhaseThree (Array InvertedQuery)
storedQueriesMatching expectedType matches = do
  storedQueries <- lift $ gets _.invertedQueries
  pure $
    _.query <$> filter
      (\{ queryType, keys } -> queryType == expectedType && isJust (head (filter (matchesKey queryType) keys)))
      storedQueries
  where
  matchesKey :: String -> String -> Boolean
  matchesKey queryType key = maybe false matches (deserializeInvertedQueryKey queryType key)

getRoleFromState :: Partial => RoleType -> PhaseThree Role
getRoleFromState rt = do
  { enumeratedRoles, calculatedRoles } <- (lift $ gets _.dfr)
  case lookup (roletype2string rt) enumeratedRoles, lookup (roletype2string rt) calculatedRoles of
    Just er, Nothing -> pure $ E er
    Nothing, Just cr -> pure $ C cr

-----------------------------------------------------------
-- COMPUTE DISCONNECTED SUBGRAPHS
-----------------------------------------------------------
type UserType = RoleType

type SubGraphState =
  { currentSubGraph :: Array UserType
  , subGraphs :: Array (Array UserType)
  , visitedNodes :: Array UserType
  , unvisitedNodes :: Array UserType
  }

type UserGroup = Array RoleType

-- | Construct all groups of nodes in the graph that form a subgraph that is not connected to any of the
-- | other subgraphs. At least one subgraph is expected.
findAllSubGraphs :: UserGraph -> (Array UserGroup)
findAllSubGraphs graph = evalState findAllSubGraphs'
  { currentSubGraph: []
  , subGraphs: []
  , visitedNodes: []
  , unvisitedNodes: usersInGraph graph
  }

  where
  findAllSubGraphs' :: State SubGraphState (Array UserGroup)
  findAllSubGraphs' = do
    { unvisitedNodes, currentSubGraph, subGraphs } <- get
    case head unvisitedNodes of
      Nothing -> pure $ addSubGraph currentSubGraph subGraphs
      Just nextNode -> do
        void $ modify (\s -> s { currentSubGraph = [], subGraphs = addSubGraph currentSubGraph subGraphs })
        buildCurrentSubGraph nextNode
        findAllSubGraphs'
    where
    addSubGraph :: UserGroup -> Array UserGroup -> Array UserGroup
    addSubGraph ug groups =
      if null ug then groups
      else cons ug groups

  buildCurrentSubGraph :: UserType -> State SubGraphState Unit
  buildCurrentSubGraph userType = do
    void $ modify
      ( \s@{ currentSubGraph, visitedNodes, unvisitedNodes } -> s
          { currentSubGraph = cons userType currentSubGraph
          , visitedNodes = cons userType visitedNodes
          , unvisitedNodes = delete userType unvisitedNodes
          }
      )
    unvisitedNodes <- gets _.unvisitedNodes
    void $ for
      ( filter
          (\edge -> isJust $ elemIndex edge unvisitedNodes)
          (unwrap $ getUserEdges graph userType)
      )
      buildCurrentSubGraph

-----------------------------------------------------------
-- CHECKALLSTARTPOINTS
-----------------------------------------------------------
-- From each node with a modifiying perspective, walk the graph in a depth-first
-- manner and afterwards check whether all nodes have been visited.
-- Collect visited nodes in state to prevent looping.
-- Collect starting nodes that connect completely for optimalization.
-- Collect failed nodes with the nodes that cannot be reached.

type ConnectionState =
  { visitedNodes :: UserGroup
  , completelyConnectedNodes :: UserGroup
  , failures :: Array MissingConnections
  }

type MissingConnections = Tuple UserType UserGroup

checkAllStartpoints :: UserGraphProjection -> Array MissingConnections
checkAllStartpoints (UserGraphProjection { startpoints, graph, modifiedUserRole }) = _.failures $ execState (for_ startpoints checkStartPoint)
  { visitedNodes: []
  , completelyConnectedNodes: []
  , failures: []
  }
  where
  checkStartPoint :: UserType -> State ConnectionState Unit
  checkStartPoint startpoint = do
    void $ modify \s -> s
      { visitedNodes = case modifiedUserRole of
          Nothing -> []
          Just ur ->
            if ur == startpoint then []
            else [ ur ]
      }
    walkTheTree startpoint
    { visitedNodes } <- get
    -- Comparing lengths will not do as the modifiedUserRole may or may not occur in the graph, but will occurr in
    -- the visited nodes.
    unvisitedNodes <- pure (difference (usersInGraph graph) visitedNodes)
    if null unvisitedNodes then void $ modify \s@{ completelyConnectedNodes } -> s { completelyConnectedNodes = cons startpoint completelyConnectedNodes }
    else void $ modify \s@{ failures } -> s { failures = cons (Tuple startpoint (difference (usersInGraph graph) visitedNodes)) failures }
    where
    walkTheTree :: UserType -> State ConnectionState Unit
    walkTheTree currentNode =
      if isInGraph currentNode graph then do
        { visitedNodes, completelyConnectedNodes } <- get
        if isJust $ elemIndex currentNode visitedNodes then pure unit
        else if isJust $ elemIndex currentNode completelyConnectedNodes then void $ modify \s -> s { visitedNodes = usersInGraph graph }
        else do
          void $ modify \s -> s { visitedNodes = visitedNodes `union` [ currentNode ] }
          for_ (unwrap $ getUserEdges graph currentNode) walkTheTree
      else pure unit

-----------------------------------------------------------
-- CHECKSYNCHRONIZATION
-----------------------------------------------------------
checkSynchronization :: PhaseThree Unit
checkSynchronization = do
  df@{ id } <- lift $ gets _.dfr
  withDomeinFile id (DomeinFile df) checkSynchronization'

checkSynchronization' :: PhaseThree Unit
checkSynchronization' = do
  checkPropertyProvenancePaths
  -- For all EnumeratedProperties, project the UserGraph and construct its subGraphs.
  -- Warn the modeller if there are more than one.
  { contexts, enumeratedRoles } <- lift $ gets _.dfr
  for_ enumeratedRoles \r@(EnumeratedRole { id: roleId, properties }) -> do
    allLocalProps <- lift $ lift $ allLocallyRepresentedProperties (ST roleId)
    for_ allLocalProps \propType -> case propType of
      ENP propId -> do
        projectedGraph <- unsafePartial projectForPropertyDeltas propId roleId
        case checkAllStartpoints projectedGraph of
          none | null none -> pure unit
          failures -> lift $ lift $ for_ failures \(Tuple source destinations) -> warnModellerPretty (PropertySynchronizationIncomplete propId source destinations)
      otherwise -> pure unit
    pure unit
  for_ contexts \c@(Context { id }) -> do
    -- All roles, including Aspect roles, but without the External Role.
    allLocalRoles <- lift $ lift $ allRoles (contextADT c)
    for_ (cons (ENR $ externalRole c) allLocalRoles) \roleType -> case roleType of
      ENR roleId -> do
        -- CHECK INVERTED QUERIES FOR 'CONTEXT' AND '<ROLE>' OPERATORS
        projectedGraph <- unsafePartial projectForRoleInstanceDeltas roleId id
        case checkAllStartpoints projectedGraph of
          none | null none -> pure unit
          failures -> lift $ lift $ for_ failures \(Tuple source destinations) -> warnModellerPretty (RoleSynchronizationIncomplete roleId source destinations)
        -- CHECK INVERTED QUERIES FOR 'BINDING' AND 'BINDER' OPERATORS
        projectedGraph' <- unsafePartial projectForRoleBindingDeltas roleId id
        case checkAllStartpoints projectedGraph' of
          none | null none -> pure unit
          failures -> lift $ lift $ for_ failures \(Tuple source destinations) -> warnModellerPretty (RoleBindingSynchronizationIncomplete roleId source destinations)
      otherwise -> pure unit

-----------------------------------------------------------
-- CHECK PROPERTY PROVENANCE PATHS
-----------------------------------------------------------
-- | A receiver of a property delta verifies its signed provenance (Perspectives.Checking.PropertyProvenance)
-- | by evaluating, on its own data, the author's subject role and the object query of the author's perspective,
-- | starting from the evaluation context. The sender only ships the construction (and binding) history of the
-- | subject instance's filler chain, of the object instance's filler chain and of the evaluation context.
-- | Every other role instance visited by these queries must already be present at the receiver, which requires
-- | that the receiver has a perspective on its role type.
-- | For each perspective that allows modifying properties, warn the modeller about each receiver of those
-- | modifications that does not receive instances of a role type that lies on such a path.
checkPropertyProvenancePaths :: PhaseThree Unit
checkPropertyProvenancePaths = do
  warnings <- propertyProvenanceWarnings
  lift $ lift $ for_ warnings warnModellerPretty

propertyProvenanceWarnings :: PhaseThree (Array PerspectivesWarning)
propertyProvenanceWarnings = do
  { enumeratedRoles, calculatedRoles } <- lift $ gets _.dfr
  enumeratedWarnings <- A.concat <$> for (values enumeratedRoles) \(EnumeratedRole { id, kindOfRole: k }) ->
    if k == UserRole then checkAuthor (ENR id) [] else pure []
  calculatedWarnings <- A.concat <$> for (values calculatedRoles) \(CalculatedRole { id, kindOfRole: k, calculation }) ->
    if k == UserRole then do
      subjectPath <- case calculation of
        Q qfd -> lift $ lift $ intermediateRoles qfd
        _ -> pure []
      checkAuthor (CR id) subjectPath
    else pure []
  pure $ enumeratedWarnings <> calculatedWarnings
  where
  checkAuthor :: RoleType -> Array EnumeratedRoleType -> PhaseThree (Array PerspectivesWarning)
  checkAuthor author subjectPath = do
    subjects <- lift $ lift $ A.nub <$> (author ###= roleTypeAspectsClosure)
    perspectives <- A.nubEq <<< A.concat <$> for subjects (lift <<< lift <<< perspectivesOfRoleType)
    A.concat <$> for perspectives \p@(Perspective { object, displayName }) -> do
      writableProps <- lift $ lift $ writableProperties p
      if null writableProps then pure []
      else do
        receivers <- A.nub <<< A.concat <$> for writableProps propertyDeltaReceivers
        objectPath <- lift $ lift $ intermediateRoles object
        A.concat <$> for (A.nub (subjectPath <> objectPath)) \role -> do
          seeing <- unsafePartial usersWithAPerspective =<< roleInstanceQueries role
          let missing = filter (\r -> not (r == author) && not (A.elem r seeing)) receivers
          pure $ if null missing then [] else [ PropertyProvenanceUnverifiable author displayName role missing ]

  roleInstanceQueries :: EnumeratedRoleType -> PhaseThree (Array InvertedQuery)
  roleInstanceQueries role = do
    contextQueries <- storedQueriesMatching "RTContextKey" case _ of
      RTContextKey { role_origin } -> role_origin == role
      _ -> false
    roleQueries <- storedQueriesMatching "RTRoleKey" case _ of
      RTRoleKey { role_destination } -> role_destination == role
      _ -> false
    pure $ contextQueries <> roleQueries

-- | The properties that the perspective allows to modify (in some state).
writableProperties :: Perspective -> MP (Array EnumeratedPropertyType)
writableProperties (Perspective { object, propertyVerbs: EncodableMap pvs }) = do
  props <- A.concat <$> for (A.concat $ A.fromFoldable pvs) \pv ->
    if modifies pv then propertyVerbs2PropertyArray object pv else pure []
  pure $ A.nub $ A.concat $
    ( \p -> case p of
        ENP e -> [ e ]
        _ -> []
    ) <$> props
  where
  modifies (PropertyVerbs _ verbs) = case verbs of
    Universal -> true
    Empty -> false
    PSet vs -> any (\v -> A.elem v [ RemovePropertyValue, DeleteProperty, AddPropertyValue, SetPropertyValue ]) vs

-- | The user role types that receive modifications of the property.
propertyDeltaReceivers :: EnumeratedPropertyType -> PhaseThree (Array RoleType)
propertyDeltaReceivers prop = do
  storedQueries <- lift $ gets _.invertedQueries
  let
    currentQueries = _.query <$> filter
      (\{ query: InvertedQuery { statesPerProperty: EncodableMap properties } } -> member (ENP prop) properties)
      storedQueries
  previousQueries <- lift $ lift $ try (getEnumeratedProperty prop) >>= either (\_ -> pure [])
    \(EnumeratedProperty { onPropertyDelta }) -> pure $ A.concat (values onPropertyDelta)
  pure $ A.nub $ A.concat $ (\(InvertedQuery { users }) -> users) <$> (currentQueries <> previousQueries)

-- | The enumerated role types visited by the query (expanding calculated roles), except those in its result type.
-- | Instances of the result type are shipped with the provenance.
intermediateRoles :: QueryFunctionDescription -> MP (Array EnumeratedRoleType)
intermediateRoles qfd = do
  visited <- rolesInQuery [] qfd
  let results = roleInContext2Role <$> allLeavesInADT (unsafePartial roleRange qfd)
  pure $ filter (\r -> not (A.elem r results)) (A.nub visited)

rolesInQuery :: Array CalculatedRoleType -> QueryFunctionDescription -> MP (Array EnumeratedRoleType)
rolesInQuery visited qfd = case qfd of
  SQD _ (QF.RolGetter (ENR r)) _ _ _ -> pure [ r ]
  SQD _ (QF.RolGetter (CR c)) _ _ _ ->
    if A.elem c visited then pure []
    else try (getCalculatedRole c) >>= case _ of
      Right (CalculatedRole { calculation: Q q }) -> rolesInQuery (cons c visited) q
      _ -> pure []
  SQD _ _ _ _ _ -> pure []
  UQD _ _ q _ _ _ -> rolesInQuery visited q
  BQD _ _ q1 q2 _ _ _ -> (<>) <$> rolesInQuery visited q1 <*> rolesInQuery visited q2
  MQD _ _ qs _ _ _ -> A.concat <$> for qs (rolesInQuery visited)
