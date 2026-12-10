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
import Data.Array (cons, delete, difference, elemIndex, filter, filterA, foldM, head, null, union)
import Data.Map (filterKeys, member)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Newtype (unwrap)
import Data.Traversable (for, for_)
import Data.Tuple (Tuple(..))
import Foreign.Object (lookup)
import Partial.Unsafe (unsafePartial)
import Perspective.InvertedQuery.Indices (PropertyBearer(..), getPropertyTypeBearingRoleInstances, runtimeIndexForPropertyQueries)
import Perspectives.ArrayUnions (ArrayUnions(..))
import Perspectives.Data.EncodableMap (EncodableMap(..))
import Perspectives.Error.Pretty (humanizePerspectivesWarning, warnModellerPretty)
import Perspectives.ErrorLogging (warnModeller)
import Perspectives.InvertedQuery (InvertedQuery(..), QueryWithAKink(..))
import Perspectives.InvertedQueryKey (RunTimeInvertedQueryKey(..), deserializeInvertedQueryKey)
import Perspectives.ModelDependencies.Readable as MD
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseThree, withDomeinFile)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Class.Context (contextADT, externalRole)
import Perspectives.Representation.Class.PersistentType (getContext, getEnumeratedProperty, getEnumeratedRole)
import Perspectives.Representation.Class.Role (Role(..), allLocallyRepresentedProperties, allRoles, kindOfRole, perspectivesOfRoleType)
import Perspectives.Representation.Context (Context(..), ContextKind(..))
import Perspectives.Representation.EnumeratedProperty (EnumeratedProperty(..))
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.TypeIdentifiers (ContextType, EnumeratedPropertyType, EnumeratedRoleType, PropertyType(..), RoleKind(..), RoleType(..), roletype2string)
import Perspectives.Representation.UserGraph (UserGraph(..), getUserEdges, isInGraph, usersInGraph)
import Perspectives.Warning (PerspectivesWarning(..), PropertyProvenanceReader)
import Control.Monad.Error.Class (try)
import Data.Array (concat, elem, fromFoldable, nub, nubEq) as A
import Data.Either (either)
import Data.Foldable (all, any)
import Foreign.Object (values)
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), domain, range, roleInContext2Context, roleInContext2Role)
import Perspectives.Representation.ADT (allLeavesInADT)
import Perspectives.Representation.CalculatedRole (CalculatedRole(..))
import Perspectives.Representation.Class.PersistentType (getCalculatedRole)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Perspective (Perspective(..), PropertyVerbs(..), perspectiveSupportsOneOfRoleVerbs)
import Perspectives.Types.ObjectGetters (propertyVerbs2PropertyArray, roleTypeAspectsClosure)
import Perspectives.CoreTypes (MP, (###=))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType)
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Representation.Verbs as Verbs
import Perspectives.Representation.QueryFunction (QueryFunction(..)) as QF
import Perspectives.Representation.QueryFunction (FunctionName(..))
import Perspectives.Sidecar.ToReadable (toReadable)
import Prelude (class Eq, Unit, bind, discard, identity, map, not, pure, unit, void, ($), (&&), (||), (<$>), (<#>), (<<<), (<>), (==), (/=), (>>=), (<*>), (=<<))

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
-- | Check both instance and binding dependencies, retaining the position of each query step:
-- | transporting a result does not transport other instances of the same type visited by a predicate.
checkPropertyProvenancePaths :: PhaseThree Unit
checkPropertyProvenancePaths = do
  warnings <- propertyProvenanceWarnings
  lift $ lift $ for_ warnings \warning -> humanizePerspectivesWarning warning >>= warnModeller

propertyProvenanceWarnings :: PhaseThree (Array PerspectivesWarning)
propertyProvenanceWarnings = do
  { enumeratedRoles, calculatedRoles } <- lift $ gets _.dfr
  enumeratedWarnings <- A.concat <$> for (values enumeratedRoles) \(EnumeratedRole { id, context, kindOfRole: k }) ->
    if k == UserRole then checkAuthor (ENR id) context [] [] else pure []
  calculatedWarnings <- A.concat <$> for (values calculatedRoles) \(CalculatedRole { id, context, kindOfRole: k, calculation }) ->
    if k == UserRole then do
      case calculation of
        Q qfd -> do
          subjectPath <- lift $ lift $ provenanceRequirements [] InstanceEvidence FillerEvidence qfd
          bootstrapPath <- lift $ lift $ provenanceRequirements [] InstanceEvidence NoEvidence qfd
          checkAuthor (CR id) context subjectPath bootstrapPath
        _ -> pure []
    else pure []
  pure $ enumeratedWarnings <> calculatedWarnings
  where
  checkAuthor :: RoleType -> ContextType -> Array ProvenanceRequirement -> Array ProvenanceRequirement -> PhaseThree (Array PerspectivesWarning)
  checkAuthor author context subjectPath bootstrapPath = do
    subjects <- lift $ lift $ A.nub <$> (author ###= roleTypeAspectsClosure)
    perspectives <- A.nubEq <<< A.concat <$> for subjects (lift <<< lift <<< perspectivesOfRoleType)
    A.concat <$> for perspectives \p@(Perspective { object, displayName }) -> do
      writableProps <- lift $ lift $ writableProperties p
      objectPath <- lift $ lift $ provenanceRequirements [] InstanceEvidence InstanceEvidence object
      propertyWarnings <-
        if null writableProps then pure []
        else do
          propertyReceivers <- for writableProps \property -> do
            queries <- propertyDeltaReceiverQueries object property
            let
              receivers = filter (_ /= author) $ A.nub $ A.concat $ (\(InvertedQuery { users }) -> users) <$> queries
            pure { property, receivers, queries }
          let
            receivers = A.nub $ A.concat $ _.receivers <$> propertyReceivers
          writerRelativeReaders <-
            if any (\requirement -> requirement.binding && not requirement.indexed && not (A.elem requirement objectPath)) subjectPath then
              lift $ lift $ filterA
                (isWriterRelativeReader author context object (A.concat $ _.queries <$> propertyReceivers))
                receivers
            else pure []
          paths <- A.concat <$> for (A.nub (subjectPath <> objectPath)) \requirement -> do
            let
              readersToCheck =
                if requirement.binding && not requirement.indexed && A.elem requirement subjectPath && not (A.elem requirement objectPath) then
                  difference receivers writerRelativeReaders
                else receivers
            missing <- missingReceivers readersToCheck requirement
            let
              properties = affectedProperties propertyReceivers missing
              dependency =
                if A.elem requirement subjectPath then
                  if A.elem requirement objectPath then
                    "both the calculation identifying the writer and the perspective query identifying the objects it may modify"
                  else "the calculation identifying the writer"
                else "the perspective query identifying the objects the writer may modify"
            readers <-
              if requirement.binding && not requirement.indexed && not (null missing) then
                bindingWarningReaders (A.concat $ _.queries <$> propertyReceivers) missing
              else pure []
            pure $
              if null missing then []
              else if requirement.indexed then [ PropertyProvenanceIndexedContext author displayName properties requirement.context missing ]
              else if requirement.binding then [ PropertyProvenanceBindingUnverifiable author displayName properties dependency requirement.role readers ]
              else [ PropertyProvenanceUnverifiable author displayName properties requirement.role missing ]
          disclosure <- installationContextWarning author context displayName propertyReceivers
          pure $ paths <> disclosure
      roleWarnings <-
        if
          not
            ( case author of
                CR _ -> true
                _ -> false
            )
            || null (bootstrapPath <> objectPath)
            || not (perspectiveSupportsOneOfRoleVerbs p [ Verbs.Create, Verbs.Fill, Verbs.CreateAndFill ]) then pure []
        else do
          receivers <- filter (_ /= author) <<< A.nub <$>
            ( unsafePartial usersWithAPerspective =<<
                ( A.concat <$> for (rolesInDomain $ range object) \role ->
                    (<>) <$> roleInstanceQueries role.role <*> bindingQueries role
                )
            )
          A.concat <$> for (A.nub (bootstrapPath <> objectPath)) \requirement -> do
            missing <- missingReceivers receivers requirement
            pure $
              if null missing then []
              else
                [ CalculatedRoleAuthorityUnverifiable author displayName
                    (if requirement.indexed then "installation-relative indexed context lookup" else if requirement.binding then "binding" else "role instance")
                    requirement.role
                    missing
                ]
      pure $ propertyWarnings <> roleWarnings

type ProvenanceRequirement =
  { role :: EnumeratedRoleType
  , context :: ContextType
  , binding :: Boolean
  , indexed :: Boolean
  }

type PropertyProvenanceReceivers =
  { property :: EnumeratedPropertyType
  , receivers :: Array RoleType
  , queries :: Array InvertedQuery
  }

-- A reader reached through the inverse target relation uses the writer's own
-- calculation in the same context, rather than proving a foreign writer's membership.
isWriterRelativeReader :: RoleType -> ContextType -> QueryFunctionDescription -> Array InvertedQuery -> RoleType -> MP Boolean
isWriterRelativeReader author context object queries (CR reader) = do
  CalculatedRole { calculation, context: readerContext, perspectives } <- getCalculatedRole reader
  representation <- getContext readerContext
  let
    receiverQueries = filter (\(InvertedQuery { users }) -> A.elem (CR reader) users) queries
    ownExternal = externalRole representation
    readsOwnExternal (InvertedQuery { perspectiveStartPosition }) =
      maybe false
        ( \position -> any
            ( \(Perspective { object: readerObject, perspectiveStartPosition: sourcePosition }) ->
                maybe false (\source -> unwrap source == unwrap position) sourcePosition
                  && case readerObject of
                    SQD _ (QF.DataTypeGetter ExternalRoleF) _ _ _ -> true
                    SQD _ (QF.RolGetter (ENR role)) _ _ _ -> role == ownExternal
                    _ -> false
            )
            perspectives
        )
        perspectiveStartPosition
  pure $ not (null receiverQueries) && all readsOwnExternal receiverQueries && case object, calculation of
    SQD _ (QF.RolGetter (ENR target)) _ _ _, Q query ->
      case compositionSteps query of
        [ SQD _ (QF.DataTypeGetter ExternalRoleF) _ _ _
        , SQD _ (QF.FilledF boundRole boundContext) _ _ _
        , SQD _ (QF.DataTypeGetter ContextF) _ _ _
        , SQD _ (QF.RolGetter writer) _ _ _
        ] -> boundRole == target && boundContext == context && writer == author
        _ -> false
    _, _ -> false
  where
  compositionSteps (BQD _ (QF.BinaryCombinator ComposeF) left right _ _ _) =
    compositionSteps left <> compositionSteps right
  compositionSteps step = [ step ]
isWriterRelativeReader _ _ _ _ _ = pure false

bindingWarningReaders :: Array InvertedQuery -> Array RoleType -> PhaseThree (Array PropertyProvenanceReader)
bindingWarningReaders queries receivers = for receivers \role -> do
  subjects <- lift $ lift $ A.nub <$> (role ###= roleTypeAspectsClosure)
  perspectives <- A.nubEq <<< A.concat <$> for subjects (lift <<< lift <<< perspectivesOfRoleType)
  let
    -- ArcPosition equality ignores coordinates; compare the underlying records.
    positions = A.concat $ queries <#> \(InvertedQuery { users, perspectiveStartPosition }) ->
      if A.elem role users then maybe [] (\position -> [ unwrap position ]) perspectiveStartPosition else []
    perspectiveObjects = A.nub $ A.concat $ perspectives <#>
      \(Perspective { displayName, perspectiveStartPosition }) ->
        if maybe false (\position -> A.elem (unwrap position) positions) perspectiveStartPosition then [ displayName ] else []
  pure { role, perspectiveObjects }

affectedProperties :: Array PropertyProvenanceReceivers -> Array RoleType -> Array EnumeratedPropertyType
affectedProperties propertyReceivers missing =
  _.property <$> filter (\{ receivers } -> any (\receiver -> A.elem receiver missing) receivers) propertyReceivers

data ProvenanceEvidence = NoEvidence | InstanceEvidence | FillerEvidence

derive instance eqProvenanceEvidence :: Eq ProvenanceEvidence

rolesInDomain :: Domain -> Array ProvenanceRequirement
rolesInDomain (RDOM roles) = allLeavesInADT roles <#>
  \role -> { role: roleInContext2Role role, context: roleInContext2Context role, binding: false, indexed: false }
rolesInDomain _ = []

roleInstanceQueries :: EnumeratedRoleType -> PhaseThree (Array InvertedQuery)
roleInstanceQueries role = do
  contextQueries <- storedQueriesMatching "RTContextKey" case _ of
    RTContextKey { role_origin } -> role_origin == role
    _ -> false
  roleQueries <- storedQueriesMatching "RTRoleKey" case _ of
    RTRoleKey { role_destination } -> role_destination == role
    _ -> false
  pure $ contextQueries <> roleQueries

bindingQueries :: ProvenanceRequirement -> PhaseThree (Array InvertedQuery)
bindingQueries { role, context } = do
  forward <- storedQueriesMatching "RTFillerKey" case _ of
    RTFillerKey { filledRole_origin, filledContext_origin } -> filledRole_origin == role && filledContext_origin == context
    _ -> false
  reverse <- storedQueriesMatching "RTFilledKey" case _ of
    RTFilledKey { filledRole_destination, filledContext_destination } -> filledRole_destination == role && filledContext_destination == context
    _ -> false
  pure $ forward <> reverse

missingReceivers :: Array RoleType -> ProvenanceRequirement -> PhaseThree (Array RoleType)
missingReceivers receivers requirement = do
  if requirement.indexed then pure receivers
  else do
    queries <- if requirement.binding then bindingQueries requirement else roleInstanceQueries requirement.role
    seeing <- unsafePartial usersWithAPerspective queries
    pure $ filter (\receiver -> not $ A.elem receiver seeing) receivers

installationContextWarning :: RoleType -> ContextType -> String -> Array PropertyProvenanceReceivers -> PhaseThree (Array PerspectivesWarning)
installationContextWarning author context perspective propertyReceivers = do
  let
    receivers = A.nub $ A.concat $ _.receivers <$> propertyReceivers
  representation@(Context { indexedContext, context: parent }) <- lift $ lift $ getContext context
  topLevel <- case parent of
    Nothing -> pure true
    Just parentType -> do
      Context { kindOfContext } <- lift $ lift $ getContext parentType
      pure $ kindOfContext == Domain
  if null receivers || isPredefinedProvenanceContext representation || not (isJust indexedContext && topLevel) then pure []
  else do
    missing <- missingReceivers receivers { role: externalRole representation, context, binding: false, indexed: false }
    pure $ if null missing then [] else [ PropertyProvenanceInstallationContext author perspective (affectedProperties propertyReceivers missing) context missing ]

-- These containers and their External roles are bootstrapped locally with fixed identifiers.
isPredefinedProvenanceContext :: Context -> Boolean
isPredefinedProvenanceContext (Context { readableName }) =
  A.elem (unwrap readableName) [ MD.theWorld, MD.socialEnvironment ]

-- | Subject filler chains are bundled completely; object chains stop at storage.
-- | An object's own binding is therefore not guaranteed just because the object is bundled.
provenanceRequirements :: Array CalculatedRoleType -> ProvenanceEvidence -> ProvenanceEvidence -> QueryFunctionDescription -> MP (Array ProvenanceRequirement)
provenanceRequirements visited inputCovered resultCovered qfd = case qfd of
  SQD _ (QF.RolGetter (CR role)) _ _ _ ->
    if A.elem role visited then pure []
    else do
      CalculatedRole { calculation } <- getCalculatedRole role
      case calculation of
        Q query -> provenanceRequirements (cons role visited) inputCovered resultCovered query
        _ -> pure []
  SQD _ (QF.RolGetter (ENR _)) result _ _ -> pure $ if resultCovered /= NoEvidence then [] else rolesInDomain result
  SQD _ (QF.ContextIndividual _) (CDOM contexts) _ _ ->
    A.concat <$> for (allLeavesInADT contexts) \context -> do
      representation@(Context { indexedContext }) <- getContext context
      pure $
        if isJust indexedContext && not (isPredefinedProvenanceContext representation) then
          [ { role: externalRole representation, context, binding: false, indexed: true } ]
        else []
  SQD _ (QF.DataTypeGetterWithParameter GetRoleInstancesForContextFromDatabaseF _) result _ _ ->
    pure $ if resultCovered /= NoEvidence then [] else rolesInDomain result
  SQD _ (QF.FilledF _ _) result _ _ ->
    pure $ if resultCovered == FillerEvidence then [] else map (\r -> r { binding = true }) (rolesInDomain result)
  SQD dom (QF.DataTypeGetter function) _ _ _ | A.elem function [ FillerF, DirectFillerF ] ->
    pure $ if inputCovered == FillerEvidence then [] else map (\r -> r { binding = true }) (rolesInDomain dom)
  SQD dom (QF.DataTypeGetterWithParameter FillerF _) _ _ _ ->
    pure $ if inputCovered == FillerEvidence then [] else map (\r -> r { binding = true }) (rolesInDomain dom)
  SQD _ _ _ _ _ -> pure []
  UQD dom (QF.UnaryCombinator FilledByF) query _ _ _ -> do
    nested <- provenanceRequirements visited NoEvidence NoEvidence query
    pure $ nested <> if inputCovered == FillerEvidence then [] else map (\r -> r { binding = true }) (rolesInDomain dom)
  UQD _ (QF.UnaryCombinator FillsF) query _ _ _ -> do
    nested <- provenanceRequirements visited NoEvidence NoEvidence query
    pure $ nested <> map (\r -> r { binding = true }) (rolesInDomain $ range query)
  UQD _ QF.FilterF query _ _ _ -> provenanceRequirements visited inputCovered NoEvidence query
  UQD _ QF.WithFrame query _ _ _ -> provenanceRequirements visited inputCovered resultCovered query
  UQD _ _ query result _ _ -> provenanceRequirements visited inputCovered
    ( case result of
        RDOM _ -> resultCovered
        _ -> NoEvidence
    )
    query
  BQD _ (QF.BinaryCombinator ComposeF) source predicate@(UQD _ QF.FilterF _ _ _ _) _ _ _ ->
    (<>) <$> provenanceRequirements visited inputCovered resultCovered source
      <*> provenanceRequirements visited resultCovered NoEvidence predicate
  BQD _ (QF.BinaryCombinator ComposeF) source target _ _ _ -> do
    let covered = inputInResultBundle resultCovered target
    (<>) <$> provenanceRequirements visited inputCovered covered source
      <*> provenanceRequirements visited covered resultCovered target
  BQD _ (QF.BinaryCombinator function) left right _ _ _ | A.elem function [ UnionF, IntersectionF, OrElseF ] ->
    (<>) <$> provenanceRequirements visited inputCovered resultCovered left
      <*> provenanceRequirements visited inputCovered resultCovered right
  BQD _ (QF.BinaryCombinator function) left right _ _ _ | A.elem function [ FilledByF, FillsF ] -> do
    nested <- (<>) <$> provenanceRequirements visited inputCovered NoEvidence left
      <*> provenanceRequirements visited inputCovered NoEvidence right
    pure $ nested <> map (\r -> r { binding = true })
      (rolesInDomain $ range $ if function == FilledByF then left else right)
  BQD _ _ left right _ _ _ ->
    (<>) <$> provenanceRequirements visited inputCovered NoEvidence left
      <*> provenanceRequirements visited inputCovered NoEvidence right
  MQD _ _ queries _ _ _ -> A.concat <$> for queries (provenanceRequirements visited inputCovered NoEvidence)

inputInResultBundle :: ProvenanceEvidence -> QueryFunctionDescription -> ProvenanceEvidence
inputInResultBundle evidence = case _ of
  SQD _ (QF.FilledF _ _) _ _ _ -> if evidence == FillerEvidence then FillerEvidence else NoEvidence
  SQD _ (QF.DataTypeGetter IdentityF) _ _ _ -> evidence
  SQD _ (QF.DataTypeGetter ExternalRoleF) _ _ _ -> if evidence == NoEvidence then NoEvidence else InstanceEvidence
  UQD _ QF.FilterF _ _ _ _ -> evidence
  UQD _ QF.WithFrame query _ _ _ -> inputInResultBundle evidence query
  BQD _ (QF.BinaryCombinator ComposeF) left right _ _ _ -> inputInResultBundle (inputInResultBundle evidence right) left
  _ -> NoEvidence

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

-- | Select receivers by concrete property storage, not by a shared aspect property alone.
propertyDeltaReceiverQueries :: QueryFunctionDescription -> EnumeratedPropertyType -> PhaseThree (Array InvertedQuery)
propertyDeltaReceiverQueries object prop = do
  keys <- lift $ lift $ propertyStorageKeys prop (range object)
  propertyQueries <- storedQueriesMatching "RTPropertyKey" (\key -> A.elem key keys)
  storedQueries <- lift $ gets _.invertedQueries
  -- Directly represented properties use the complete structural inversion of the perspective object.
  objectQueries <- lift $ lift $ filterA
    ( \(InvertedQuery { description, statesPerProperty: EncodableMap properties }) ->
        let
          consultsProperty = member (ENP prop) properties || any
            ( case _ of
                RTPropertyKey { property } -> member (ENP property) properties
                _ -> false
            )
            keys
        in
          if not consultsProperty then pure false
          else case description of
            ZQ (Just backward) Nothing -> do
              receiverKeys <- propertyStorageKeys prop (domain backward)
              pure $ any (\key -> A.elem key keys) receiverKeys
            _ -> pure false
    )
    (_.query <$> storedQueries)
  previousQueries <- A.concat <$> for keys case _ of
    RTPropertyKey { property: storedProperty, role } ->
      lift $ lift $ try (getEnumeratedProperty storedProperty) >>= either (\_ -> pure [])
        \(EnumeratedProperty { onPropertyDelta }) -> pure $ maybe [] identity (lookup (unwrap role) onPropertyDelta)
    _ -> pure []
  pure $ propertyQueries <> objectQueries <> previousQueries

propertyStorageKeys :: EnumeratedPropertyType -> Domain -> MP (Array RunTimeInvertedQueryKey)
propertyStorageKeys prop (RDOM roles) = do
  readableProperty <- toReadable prop
  ArrayUnions bearers <- getPropertyTypeBearingRoleInstances readableProperty roles
  pure $ A.nubEq $ A.concat $ bearers <#> \(PropertyBearer property alias storageRole _) ->
    filter
      ( case _ of
          RTPropertyKey { role } -> role == storageRole
          _ -> false
      )
      (runtimeIndexForPropertyQueries storageRole storageRole property (maybe property identity alias))
propertyStorageKeys _ _ = pure []
