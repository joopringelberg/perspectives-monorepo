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

module Perspectives.Query.Kinked where

import Control.Alternative (guard)
import Control.Monad.Trans.Class (lift)
import Data.Array (catMaybes, elemIndex, filter, foldM, foldl, foldr, head, intercalate, last, null, snoc, uncons, unsnoc)
import Data.Function (flip)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromJust, isJust)
import Data.Show.Generic (genericShow)
import Data.Traversable (for, traverse)
import Partial.Unsafe (unsafePartial)
import Perspectives.InvertedQuery (QueryWithAKink(..), backwards)
import Perspectives.ModelDependencies (mySystem)
import Perspectives.Parsing.Arc.PhaseThree.TypeLookup (ensurePropertiesAreReadable)
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseThree, addBinding, lift2, lookupVariableBinding, throwError, withFrame)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Query.Inversion (invertFunction, queryFunctionIsFunctional, queryFunctionIsMandatory)
import Perspectives.Query.QueryTypes (Domain(..), QueryFunctionDescription(..), RoleInContext, composeOverMaybe, domain, domain2roleInContext, makeComposition, mandatory, productOfDomains, range, replaceDomain, roleInContext2Context, roleInContext2Role, sumOfDomains)
import Perspectives.Representation.ADT (ADT(..), allLeavesInADT)
import Perspectives.Representation.Class.PersistentType (getCalculatedProperty)
import Perspectives.Representation.Class.Property (calculation)
import Perspectives.Representation.Class.Role (allLocallyRepresentedProperties, bindingOfADT, getCalculation, getRole)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..))
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..), and)
import Perspectives.Representation.TypeIdentifiers (PropertyType(..), RoleType(..))
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.Utilities (class PrettyPrint, prettyPrint, prettyPrint')
import Prelude (class Eq, class Show, append, bind, discard, eq, map, not, pure, show, ($), (&&), (<$>), (<*>), (<<<), (<>), (==), (>=>), (>>=), (||))

--------------------------------------------------------------------------------------------------------------
---- QUERYWITHAKINK
--------------------------------------------------------------------------------------------------------------
-- This we use in the invert_ function. The first part is backwards-facing (inverted). It is an array of separate steps,
-- each one inverted, in inverse order of the original query.
-- The second part is forwards-facing (not inverted).
-- InversionTarget is transient Phase Three metadata and is discarded by `invert`.
data InversionTarget
  = FilterInput
  | QueryOrigin
  | IndependentResource

type InvertedStep =
  { query :: QueryFunctionDescription
  , propertyAnchor :: PropertyAnchor
  }

data QueryWithAKink_ = ZQ_ (Array InvertedStep) (Maybe QueryFunctionDescription) InversionTarget

data PropertyAnchor = PerspectiveResult | ResultFilter | Dependency

derive instance eqPropertyAnchor :: Eq PropertyAnchor
derive instance genericPropertyAnchor :: Generic PropertyAnchor _

instance showPropertyAnchor :: Show PropertyAnchor where
  show = genericShow

-- | Compiler-only provenance, discarded before persisting an inverted query.
type AnchoredQueryWithAKink =
  { query :: QueryWithAKink
  , steps :: Array InvertedStep
  }

anchor :: QueryFunctionDescription -> InvertedStep
anchor query = { query, propertyAnchor: PerspectiveResult }

dependency :: InvertedStep -> InvertedStep
dependency step = case step.propertyAnchor of
  ResultFilter -> step
  _ -> step { propertyAnchor = Dependency }

-- | Reasons why inversion of a query branch is blocked.
-- | Keep this extensible: more semantic blockers can be added over time.
data InversionBlockTag = BlockedByContextlessIdentity

derive instance genericQueryWithAKink_ :: Generic QueryWithAKink_ _
derive instance genericInversionTarget :: Generic InversionTarget _
derive instance eqInversionTarget :: Eq InversionTarget

instance showInversionTarget :: Show InversionTarget where
  show = genericShow

type InversionOutcome =
  { candidates :: Array QueryWithAKink_
  , blockingTags :: Array InversionBlockTag
  , hardBlocked :: Boolean
  }

instance showQueryWithAKink_ :: Show QueryWithAKink_ where
  show = genericShow

instance prettyPrintQueryWithAKink_ :: PrettyPrint QueryWithAKink_ where
  prettyPrint' tab (ZQ_ qfds mqfd target) = "QueryWithAKink_ " <> show target <> "\n[" <> (intercalate (",\n" <> tab) (prettyPrint' (tab <> "  ") <<< _.query <$> qfds) <> "]\n" <> prettyPrint' (tab <> "  ") mqfd)

--------------------------------------------------------------------------------------------------------------
---- COMPLETEINVERSIONS
--------------------------------------------------------------------------------------------------------------
-- | Inverted queries without a backwards part contribute nothing to the result of this function.
completeInversions :: QueryFunctionDescription -> PhaseThree (Array QueryFunctionDescription)
completeInversions = invert >=> pure <<< catMaybes <<< map f
  where
  f :: QueryWithAKink -> Maybe QueryFunctionDescription
  f qwk = if isCompleteInverse qwk then backwards qwk else Nothing

  -- | Is the original query completely inversed? (as opposed to: is this a partial inversion).
  -- | By definition this is true if the forwards part is Nothing.
  isCompleteInverse :: QueryWithAKink -> Boolean
  isCompleteInverse (ZQ _ Nothing) = true
  isCompleteInverse _ = false

--------------------------------------------------------------------------------------------------------------
---- INVERT
--------------------------------------------------------------------------------------------------------------
-- | From a query, return a collection of paths that run from some station in the original direction to the query end
-- | result and in reverse direction to the query start.
-- | The original query is 'kinked' at the station.
-- | The result is a collection of all possible inverse paths, kinked at all possible stations.
-- | As the domain of the original query can be either a ContextType, or an EnumeratedRoleType, the range of the
-- | inverted parts can be a ContextType or an EnumeratedRoleType, too.
-- |
-- | Filter dependencies are inverted separately from their result anchors. Storage uses
-- | this provenance to index visibility changes without expanding properties on a criterion.
-- | INVARIANT: All QueryWithAKink instances will have a backwards part.
invert :: QueryFunctionDescription -> PhaseThree (Array QueryWithAKink)
invert = invertWithAnchors >=> pure <<< map _.query

invertWithAnchors :: QueryFunctionDescription -> PhaseThree (Array AnchoredQueryWithAKink)
invertWithAnchors = invert_ >=> pure <<< _.candidates >=> pure <<< catMaybes <<< map h
  where
  h :: QueryWithAKink_ -> Maybe AnchoredQueryWithAKink
  h (ZQ_ steps q _) = case composeInvertedSteps steps of
    -- Remove candidates without a backwards part.
    Nothing -> Nothing
    -- Creates a right-associative composition that preserves the order in steps.
    -- Notice that the steps in the backwards part are in reverse order of the original query, already. So we do not need to reverse them again.
    Just backward -> Just
      { query: ZQ (Just backward) q
      , steps
      }

composeInvertedSteps :: Array InvertedStep -> Maybe QueryFunctionDescription
composeInvertedSteps steps = case unsnoc steps of
  Nothing -> Nothing
  Just { init, last } -> Just $ foldr (makeComposition <<< _.query) last.query init

-- | The QueryFunctionDescriptions in the Array of each QueryWithAKink_
-- | are inversed wrt the orinal query.
invert_ :: QueryFunctionDescription -> PhaseThree InversionOutcome
-- The inversion depends on the function f.
invert_ (MQD dom (ExternalCoreRoleGetter f) args ran _ _) = do
  -- If we have a Constant argument, we must replace it with a ContextTypeConstant.
  let ctype = unsafePartial fromJust $ head $ allLeavesInADT $ roleInContext2Context <$> unsafePartial domain2roleInContext ran
  args' <- for args \qfd -> case qfd of
    (SQD _dom (Constant _ _) _ _ _) -> pure $ SQD ran (ContextTypeConstant ctype) ContextKind True True
    _ -> pure qfd
  case f of
    "model://perspectives.domains#Couchdb$PendingInvitations" -> pure $ unblocked [ ZQ_ [ anchor $ SQD ran (ContextIndividual (ContextInstance mySystem)) dom True True ] Nothing IndependentResource ]
    _ -> pure $ unblocked [ ZQ_ [ anchor $ MQD ran (ExternalCoreContextGetter "model://perspectives.domains#Couchdb$ContextInstances") args' dom Unknown Unknown ] Nothing IndependentResource ]

invert_ (MQD _ _ args _ _ _) = do
  outcomes <- traverse invert_ args
  pure $ foldl combineIndependent (unblocked []) outcomes

invert_ q@(BQD dom (BinaryCombinator ComposeF) l r _ f m) = case l of
  (BQD _ (BinaryCombinator UnionF) conj1 conj2 _ _ _) -> do
    o1 <- invert_ (makeComposition conj1 (replaceDomain r (range conj1)))
    o2 <- invert_ (makeComposition conj2 (replaceDomain r (range conj2)))
    pure $ combineIndependent o1 o2

  (BQD _ (BinaryCombinator IntersectionF) conj1 conj2 _ _ _) -> do
    o1 <- invert_ (makeComposition conj1 (replaceDomain r (range conj1)))
    o2 <- invert_ (makeComposition conj2 (replaceDomain r (range conj2)))
    pure $ combineIndependent o1 o2

  (BQD _ (BinaryCombinator DifferenceF) left right _ _ _) -> do
    results <- invert_ (makeComposition left r)
    excluded <- invert_ right
    pure $ combineIndependent results (excluded { candidates = markDependencies <$> excluded.candidates })

  (BQD _ (SortF _) source key _ _ _) -> do
    results <- invert_ (makeComposition source r)
    keys <- invert_ (makeComposition source key)
    pure $ combineIndependent results (keys { candidates = markDependencies <$> keys.candidates })

  (UQD _ (SortF _) source _ _ _) -> invert_ (makeComposition source r)

  (BQD _ (BinaryCombinator ComposeF) qfd1 qfd2 ran _ _) -> invert_ (BQD dom (BinaryCombinator ComposeF) qfd1 (BQD (range qfd1) (BinaryCombinator ComposeF) qfd2 r ran f m) ran f m)

  (BQD _ (BinaryCombinator FilledByF) conj1 conj2 _ _ _) -> do
    o1 <- invert_ (makeComposition conj1 (replaceDomain r (range conj1)))
    o2 <- invert_ (makeComposition conj2 (replaceDomain r (range conj2)))
    pure $ combineIndependent o1 o2

  (BQD _ (BinaryCombinator SequenceF) qfd1 qfd2 ran _ _) -> do
    o1 <- invert_ qfd1
    o2 <- invert_ qfd2
    pure $ combineIndependent o1 o2

  qq@(SQD _ (VariableLookup varName) _ _ _) -> do
    if varName == "origin" then setTarget QueryOrigin <$> invert_ r
    else do
      varExpr <- lookupVariableBinding varName
      case varExpr of
        Nothing -> pure $ unblocked []
        Just qfd | qq == qfd -> pure $ unblocked []
        Just qfd -> invert_ (makeComposition qfd r)

  otherwise -> do
    left <- invert_ l
    right <- invert_ r
    if left.hardBlocked || right.hardBlocked then
      pure $ blockedFrom (left.blockingTags <> right.blockingTags)
    else do
      let
        lefts = left.candidates
        rights = right.candidates
        -- A filter passes its input through, independently of the paths that
        -- detect changes to its criterion. This bridge is never a trigger.
        compositionLefts = lefts <> filterBridge l lefts
      case compositionLefts, rights of
        [], _ -> pure $ unblocked rights
        _, [] -> pure $ unblocked lefts
        _, _ -> do
          -- A branch that already reaches the query origin must bypass all remaining source steps.
          comprehension <- pure (comprehend compositionLefts (filter isSourceCandidate rights))
          originCandidates <- pure (filter independentFilterCandidate rights)
          -- If the next step is a filter, just return the comprehension. This is because storeInvertedQueries will 
          -- re-create the lefts, but then with a condition. Criterion inversions that do not
          -- return the filtered item cannot be part of the comprehension. Keep them when they
          -- already return the origin of this composition (for example, through `origin`).
          candidates <-
            if hasFilter r then pure $ comprehension <> originCandidates
            else do
              sourceCandidates <- append comprehension <$> for lefts
                -- Add the original right part of the composition as the forward part of the qinked query.
                \(ZQ_ bw fw target) -> case fw of
                  Nothing -> pure $ ZQ_ (sourceSteps bw) (Just r) target
                  Just fw' -> pure $ ZQ_ (sourceSteps bw) (Just $ makeComposition fw' r) target
              pure $ sourceCandidates <> originCandidates
          pure
            { candidates
            , blockingTags: left.blockingTags <> right.blockingTags
            , hardBlocked: false
            }

  where
  filterBridge :: QueryFunctionDescription -> Array QueryWithAKink_ -> Array QueryWithAKink_
  filterBridge selection@(UQD filterDomain FilterF _ _ _ _) candidates =
    if foldl (\found (ZQ_ _ _ target) -> found || target == QueryOrigin) false candidates then
      [ ZQ_ [ dependency $ anchor $ SQD filterDomain (DataTypeGetter IdentityF) filterDomain True True ] Nothing FilterInput ]
    else
      [ ZQ_ [ { query: selection, propertyAnchor: ResultFilter } ] Nothing FilterInput ]
  filterBridge _ _ = []

  comprehend :: Array QueryWithAKink_ -> Array QueryWithAKink_ -> Array QueryWithAKink_
  comprehend lefts rights = do
    (ZQ_ left_inverted_steps mLeft_forward leftTarget) <- lefts
    (ZQ_ right_inverted_steps mRight_forward _) <- rights
    -- The range of mLeft_forward must equal the domain of mRight_forward.
    -- guard $ case range <$> mLeft_forward, domain <$> mRight_forward of
    --   Just ran, Just domn -> ran == domn
    --   -- If the forward of the left part is Nothing, left has been inverted entirely and 
    --   -- may be combined with any inversion of right.
    --   Nothing, _ -> true
    --   _, _ -> false
    guard $ case (range <<< _.query) <$> (last right_inverted_steps), (domain <<< _.query) <$> head left_inverted_steps of
      -- We had `equalsOrGeneralizesDomain` instead of `eq`. This runs into two implementation problems:
      --  a. we need `equalsOrGeneralisesRoleInContext`, which is a Monadic function. That seriously complicates the comprehension.
      --  b. we then need that operation on CDOM (ADT ContextType), which we do not yet have and requires a lot of work.
      -- Reconsidering, `eq` is probably right anyway. This is because for consequtive query steps, the range of f1 equals 
      -- the domain of f2 in f1 >> f2. And here we are just juggling around all these combinations.
      Just ranRight, Just domLeft -> ranRight `eq` domLeft
      -- NOTE that as the backwards part cannot be empty, the next case may not occur.
      _, _ -> false
    -- This is where we invert the order of the steps.
    -- That's obvious if both left and right were single steps.
    -- Remember we have right-associativity: s1 >> (s2 >> s3).
    -- So when right has multiple steps, we receive them from the recursive call in reverse order: [s3, s2].
    -- We must then add the left step to the end of those steps: [s3, s2] <> [s1].
    pure $ ZQ_ (right_inverted_steps <> sourceSteps left_inverted_steps)
      (mLeft_forward `composeOverMaybe` mRight_forward)
      leftTarget

  sourceSteps :: Array InvertedStep -> Array InvertedStep
  sourceSteps steps = if preservesInput r then steps else dependency <$> steps

  hasFilter :: QueryFunctionDescription -> Boolean
  hasFilter qfd = case qfd of
    (UQD _ FilterF _ _ _ _) -> true
    (BQD _ (BinaryCombinator ComposeF) (UQD _ FilterF _ _ _ _) _ _ _ _) -> true
    _ -> false

  independentFilterCandidate :: QueryWithAKink_ -> Boolean
  independentFilterCandidate (ZQ_ steps _ target) =
    target == QueryOrigin
      && not (foldl (\found step -> found || isFilter step.query) false steps)

  isFilter :: QueryFunctionDescription -> Boolean
  isFilter (UQD _ FilterF _ _ _ _) = true
  isFilter _ = false

  isSourceCandidate :: QueryWithAKink_ -> Boolean
  isSourceCandidate (ZQ_ _ _ QueryOrigin) = false
  isSourceCandidate _ = true

-- invert_ (BQD _ (BinaryCombinator FilterF) source criterium _ _ _) = invert_ $ 
--   makeComposition source $
--     makeComposition (UQD (range source) FilterF criterium (range source) True False)
--       criterium

invert_ (BQD _ (SortF _) source key _ _ _) = do
  results <- invert_ source
  keys <- invert_ (makeComposition source key)
  pure $ combineIndependent results (keys { candidates = markDependencies <$> keys.candidates })

invert_ (BQD _ (BinaryCombinator DifferenceF) left right _ _ _) = do
  results <- markOriginOperand left <$> invert_ left
  excluded <- markOriginOperand right <$> invert_ right
  pure $ combineIndependent results (excluded { candidates = markDependencies <$> excluded.candidates })

invert_ (BQD _ (BinaryCombinator f) qfd1 qfd2 _ _ _) = do
  o1 <- markOriginOperand qfd1 <$> invert_ qfd1
  o2 <- markOriginOperand qfd2 <$> invert_ qfd2
  pure $ combineIndependent o1 o2

-- We balance VariableLookup, where we invert the expression we look up,
-- simply by storing the compiled expression under the variable name.
invert_ (UQD _ (BindVariable varName) qfd _ _ _) = do
  addBinding varName qfd
  -- As we invert the expression that the variable is bound to
  -- each time we refer it, we do not need invert it here.
  pure $ unblocked []

-- Push a frame. We will encounter BindVariable instances in the first
-- part of the seqence that is the qfd.
invert_ (UQD _ WithFrame qfd _ _ _) = do
  withFrame (invert_ qfd)

-- The inverted criterium is a function with the type T to be filtered as range.
-- Ultimately, we do not want to prepend the filter to the inverted criterium. A case analysis shows why:
-- If the criterum turns true on an instance of T, it would pass it on.
-- If the criterium turns false on an instance of T, a peer needs to know (but the filter would prevent him from receiving a delta).
-- However, it must be prepended to the inversion of the steps to the left of the filter step in the original query.
-- For that reason, we prepend it here but remove it when we store inverted queries.
-- Notice that the filter never ends up in the forward part.
invert_ filter@(UQD filterDomain FilterF criterium _ _ _) = do
  outcome <- invert_ criterium
  let
    criterionDependsOnOrigin = foldl hasOriginTarget false outcome.candidates
    dependencies = markDependencies <$> outcome.candidates
  pure
    { candidates:
        if criterionDependsOnOrigin then dependencies
        else addFilter <$> dependencies
    , blockingTags: outcome.blockingTags
    , hardBlocked: outcome.hardBlocked
    }
  -- An inversion of criterium is a query whose range is the type of items to be judged. 
  -- We append the filter to such an inverted query (apply the filter to items of the range type!).
  where
  addFilter :: QueryWithAKink_ -> QueryWithAKink_
  addFilter candidate@(ZQ_ steps forward target) = case target, last steps of
    QueryOrigin, _ -> candidate
    _, Just step | range step.query == filterDomain -> ZQ_ (snoc steps { query: filter, propertyAnchor: ResultFilter }) forward target
    _, _ -> candidate

  hasOriginTarget :: Boolean -> QueryWithAKink_ -> Boolean
  hasOriginTarget found (ZQ_ _ _ target) = found || target == QueryOrigin

invert_ (UQD _ _ qfd _ _ _) = invert_ qfd

-- `me` is contextless for inversion purposes. A branch that depends on it is hard-blocked.
invert_ (SQD _ (DataTypeGetter MeF) _ _ _) = pure $ blocked BlockedByContextlessIdentity

invert_ (SQD dom (Constant _ _) ran _ _) = pure $ unblocked []

invert_ (SQD dom (RolGetter rt) ran _ _) = case rt of
  ENR _ -> pure $ unblocked [ ZQ_ [ anchor $ SQD ran (DataTypeGetter ContextF) dom True True ] Nothing FilterInput ]
  CR r -> (lift2 $ (getRole >=> getCalculation) rt) >>= invert_

invert_ (SQD dom (PropertyGetter (CP prop)) ran _ _) = (lift2 $ (getCalculatedProperty >=> calculation) prop) >>= invert_

invert_ (SQD dom (DataTypeGetter CountF) ran _ _) = pure $ unblocked []

-- Treat a variable by looking up its definition (a QueryFunctionDescription), inverting it and inserting it.
invert_ q@(SQD dom (VariableLookup varName) _ _ _) = do
  if varName == "origin" then
    pure $ unblocked [ ZQ_ [ anchor $ SQD (range q) (DataTypeGetter IdentityF) dom True True ] Nothing QueryOrigin ]
  else do
    varExpr <- lookupVariableBinding varName
    case varExpr of
      Nothing -> pure $ unblocked []
      Just qfd | qfd == q -> pure $ unblocked []
      Just qfd -> invert_ qfd

invert_ qfd@(SQD dom@(RDOM roleAdt) f@(PropertyGetter prop@(ENP _)) ran fun man) = do
  readableProp <- lift $ lift $ toReadable prop
  (hasProp :: Boolean) <- roleHasProperty roleAdt readableProp
  if hasProp then do
    minvertedF <- invertFunction dom f ran
    case minvertedF of
      Nothing -> pure $ unblocked []
      Just invertedF -> pure $ unblocked [ ZQ_ [ anchor $ SQD ran invertedF dom True True ] Nothing FilterInput ]
  else (expandPropertyQuery roleAdt readableProp) >>= invert_

  where
  -- Creates a series of nested binding expressions until the property has been reached.
  expandPropertyQuery :: ADT RoleInContext -> PropertyType -> PhaseThree QueryFunctionDescription
  expandPropertyQuery adt readableProp = do
    hasProp <- roleHasProperty adt readableProp
    if hasProp then pure (SQD (RDOM adt) (PropertyGetter prop) ran fun man)
    else do
      mbinding <- lift $ lift $ bindingOfADT adt
      case mbinding of
        Just binding -> do
          bindingHasProp <- roleHasProperty binding readableProp
          if bindingHasProp then pure $ makeComposition
            (SQD (RDOM adt) (DataTypeGetter FillerF) (RDOM binding) True False)
            (SQD (RDOM binding) (PropertyGetter prop) ran fun man)
          else makeComposition <$> pure (SQD (RDOM adt) (DataTypeGetterWithParameter FillerF "direct") (RDOM binding) True False) <*> (expandPropertyQuery binding readableProp)
        -- No fillers, but we haven't found the property yet. This is an error situation, but the compiler has 
        -- ensured it cannot happen.
        Nothing -> case adt of
          -- Compute the property on all terms and take the union (DataTypeGetter UnionF) of the results.
          PROD terms -> do
            pathsToProperty <- traverse (flip expandPropertyQuery readableProp) terms
            unsafePartial case uncons pathsToProperty of
              Just { head, tail } -> foldM makeUnion head tail
          -- Compute the property on all terms and take the intersection (DataTypeGetter IntersectionF) of the results.
          SUM terms -> do
            pathsToProperty <- traverse (flip expandPropertyQuery readableProp) terms
            unsafePartial case uncons pathsToProperty of
              Just { head, tail } -> foldM makeIntersection head tail
          _ -> do
            readableAdt <- lift2 $ toReadable adt
            throwError (Custom $ "expandPropertyQuery: no filler restriction found for ADT " <> show readableAdt <> " and property " <> show readableProp <> ".")

  makeUnion :: QueryFunctionDescription -> QueryFunctionDescription -> PhaseThree QueryFunctionDescription
  makeUnion f1 f2 = case sumOfDomains (range f1) (range f2) of
    Just combinedRange -> pure $ BQD (domain f1) (BinaryCombinator UnionF) f1 f2 combinedRange False (and (mandatory f1) (mandatory f2))
    Nothing -> throwError (IncompatibleDomainsForJunction (range f1) (range f2))

  makeIntersection :: QueryFunctionDescription -> QueryFunctionDescription -> PhaseThree QueryFunctionDescription
  makeIntersection f1 f2 = case productOfDomains (range f1) (range f2) of
    Just combinedRange -> pure $ BQD (domain f1) (BinaryCombinator IntersectionF) f1 f2 combinedRange False (and (mandatory f1) (mandatory f2))
    Nothing -> throwError (IncompatibleDomainsForJunction (range f1) (range f2))

  roleHasProperty :: ADT RoleInContext -> PropertyType -> PhaseThree Boolean
  roleHasProperty adt prop' = (lift $ lift $ allLocallyRepresentedProperties (roleInContext2Role <$> adt)) >>= ensurePropertiesAreReadable >>= pure <<< isJust <<< (elemIndex prop')

-- The individual takes us to an instance of the range (`ran`), whatever the domain (`dom`) is. RoleIndividual is a constant function.
-- Its inversion takes us to all instances of the domain.
invert_ (SQD dom (RoleIndividual rid) ran fun man) = do
  case dom of
    -- Find all context instances whose type is one of the ContextTypes in CDOM adt. 
    -- NOTE: WE ARBITRARILY TAKE THE FIRST SUCH TYPE.
    CDOM adt -> do
      ctxt <- pure $ unsafePartial $ fromJust (head $ allLeavesInADT adt)
      pure $ unblocked
        [ ZQ_
            [ anchor $ MQD ran (ExternalCoreContextGetter "model://perspectives.domains#Couchdb$ContextInstances")
                [ SQD dom (ContextTypeConstant ctxt) ContextKind True True ]
                dom
                Unknown
                Unknown
            ]
            Nothing
            IndependentResource
        ]
    RDOM adt -> do
      rl <- pure $ roleInContext2Role $ unsafePartial $ fromJust (head $ allLeavesInADT adt)
      pure $ unblocked
        [ ZQ_
            [ anchor $ MQD ran (ExternalCoreRoleGetter "model://perspectives.domains#Couchdb$RoleInstances")
                [ SQD dom (RoleTypeConstant $ ENR rl) RoleKind True True ]
                dom
                Unknown
                Unknown
            ]
            Nothing
            IndependentResource
        ]
    _ -> pure $ unblocked []

-- Get all instances of the type of the domain. 
invert_ (SQD dom (ContextIndividual rid) ran fun man) = do
  case dom of
    CDOM adt -> do
      ctxt <- pure $ unsafePartial $ fromJust $ head $ allLeavesInADT adt
      pure $ unblocked
        [ ZQ_
            [ anchor $ MQD ran (ExternalCoreContextGetter "model://perspectives.domains#Couchdb$ContextInstances")
                [ SQD dom (ContextTypeConstant ctxt) ContextKind True True ]
                dom
                Unknown
                Unknown
            ]
            Nothing
            IndependentResource
        ]
    RDOM adt -> do
      rl <- pure $ roleInContext2Role $ unsafePartial $ fromJust $ head $ allLeavesInADT adt
      pure $ unblocked
        [ ZQ_
            [ anchor $ MQD ran (ExternalCoreRoleGetter "model://perspectives.domains#Couchdb$RoleInstances")
                [ SQD dom (RoleTypeConstant $ ENR rl) RoleKind True True ]
                dom
                Unknown
                Unknown
            ]
            Nothing
            IndependentResource
        ]
    _ -> pure $ unblocked []

invert_ (SQD dom f ran _ _) = do
  (minvertedF :: Maybe QueryFunction) <- invertFunction dom f ran
  case minvertedF of
    Nothing -> pure $ unblocked []
    Just invertedF -> pure $ unblocked [ ZQ_ [ anchor $ SQD ran invertedF dom (queryFunctionIsFunctional invertedF) (queryFunctionIsMandatory f) ] Nothing FilterInput ]

-- Catchall.
invert_ q = throwError (Custom $ "Missing case in invert for: " <> prettyPrint q)

unblocked :: Array QueryWithAKink_ -> InversionOutcome
unblocked candidates =
  { candidates
  , blockingTags: []
  , hardBlocked: false
  }

blocked :: InversionBlockTag -> InversionOutcome
blocked tag =
  { candidates: []
  , blockingTags: [ tag ]
  , hardBlocked: true
  }

blockedFrom :: Array InversionBlockTag -> InversionOutcome
blockedFrom tags =
  { candidates: []
  , blockingTags: tags
  , hardBlocked: true
  }

combineIndependent :: InversionOutcome -> InversionOutcome -> InversionOutcome
combineIndependent l r =
  let
    candidates = l.candidates <> r.candidates
    hardBlocked = l.hardBlocked && r.hardBlocked && null candidates
  in
    { candidates
    , blockingTags: l.blockingTags <> r.blockingTags
    , hardBlocked
    }

setTarget :: InversionTarget -> InversionOutcome -> InversionOutcome
setTarget target outcome = outcome { candidates = setCandidateTarget <$> outcome.candidates }
  where
  setCandidateTarget (ZQ_ steps forward _) = ZQ_ steps forward target

markOriginOperand :: QueryFunctionDescription -> InversionOutcome -> InversionOutcome
markOriginOperand qfd = if startsWithOrigin qfd then setTarget QueryOrigin else \outcome -> outcome

startsWithOrigin :: QueryFunctionDescription -> Boolean
startsWithOrigin (SQD _ (VariableLookup "origin") _ _ _) = true
startsWithOrigin (BQD _ (BinaryCombinator ComposeF) left _ _ _ _) = startsWithOrigin left
startsWithOrigin (UQD _ _ nested _ _ _) = startsWithOrigin nested
startsWithOrigin _ = false

markDependencies :: QueryWithAKink_ -> QueryWithAKink_
markDependencies (ZQ_ steps forward target) = ZQ_ (dependency <$> steps) forward target

-- | Only identity-preserving steps can keep an earlier role as a property anchor.
preservesInput :: QueryFunctionDescription -> Boolean
preservesInput (UQD _ FilterF _ _ _ _) = true
preservesInput (SQD _ (DataTypeGetter IdentityF) _ _ _) = true
preservesInput (BQD _ (BinaryCombinator ComposeF) left right _ _ _) = preservesInput left && preservesInput right
preservesInput (UQD _ WithFrame query _ _ _) = preservesInput query
preservesInput _ = false
