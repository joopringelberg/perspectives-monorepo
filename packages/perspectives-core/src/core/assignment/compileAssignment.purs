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

module Perspectives.CompileAssignment where

-- | From the description of an assignment or effectful function, construct a function
-- | that actually assigns a value or sorts an effect.

import Prelude

import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Error.Class (catchError, throwError, try)
import Control.Monad.Except (runExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Array (catMaybes, concat, elem, filter, filterA, head, index, length, nub, null, partition, singleton, union, unsafeIndex)
import Data.Either (Either(..), hush)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromJust, maybe)
import Data.Newtype (over, unwrap)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect.Exception (error)
import Foreign (unsafeToForeign)
import Foreign.Object (empty)
import Partial.Unsafe (unsafePartial)
import Perspectives.ApiTypes (ContextSerialization(..), PropertySerialization(..), RolSerialization(..), defaultContextSerializationRecord)
import Perspectives.Assignment.Update (addProperty, deleteProperty, moveRoleInstanceToAnotherContext, removeProperty, roleContextualisations, saveFile, setProperty)
import Perspectives.Checking.Authorization (roleHasPerspectiveOnRoleWithVerb)
import Perspectives.Checking.PerspectivesTypeChecker (checkBinding, validatePublicFiller)
import Perspectives.CoreTypes (type (~~>), LogLevel(..), LogTopic(..), MP, MPT, MonadPerspectivesTransaction, Updater, (###>>), (##=), (##>), (##>>))
import Perspectives.DependencyTracking.Array.Trans (ArrayT(..))
import Perspectives.Error.Boundaries (handlePerspectRolError)
import Perspectives.Error.Pretty (humanizePerspectivesWarning, renderPerspectivesError)
import Perspectives.External.HiddenFunctionCache (lookupHiddenFunctionNArgs, lookupHiddenFunction, propagateEffectFailure)
import Perspectives.HiddenFunction (HiddenFunction)
import Perspectives.Identifiers (buitenRol, deconstructBuitenRol, isExternalRole)
import Perspectives.Identifiers (buitenRol) as Identifier
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.Instances.Builders (constructContext, createAndAddRoleInstance)
import Perspectives.Instances.ObjectGetters (allRoleBinders, getFilledRoles) as OG
import Perspectives.Instances.ObjectGetters (allFillers, binding, context, roleType_)
import Perspectives.Instances.Values (writePerspectivesFile)
import Perspectives.Logging (errorCompiler, logWhen, warnAuth)
import Perspectives.ModelDependencies (sysUser)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistent (getPerspectRol)
import Perspectives.PerspectivesState (addBinding, pushFrame, restoreFrame)
import Perspectives.Query.QueryTypes (QueryFunctionDescription(..))
import Perspectives.Query.UnsafeCompiler (compileFunction, context2context, context2propertyValue, context2role, context2string, getRoleInstances, typeTimeOnly)
import Perspectives.Representation.ADT (allLeavesInADT)
import Perspectives.Representation.Class.PersistentType (getEnumeratedRole)
import Perspectives.Representation.Class.Role (bindingOfRole, contextOfADT)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.QueryFunction (QueryFunction(..)) as QF
import Perspectives.Representation.ThreeValuedLogic (pessimistic)
import Perspectives.Representation.TypeIdentifiers (ContextType, EnumeratedRoleType(..), RoleType(..))
import Perspectives.Representation.Verbs (RoleVerb(..))
import Perspectives.ResourceIdentifiers (databaseLocation, resourceIdentifier2DocLocator)
import Perspectives.SaveUserData (FillBindingMode(..), removeBinding, scheduleContextRemoval, scheduleLocalContextRemoval, scheduleRoleRemoval, setBinding, setBindingWithMode, setFirstBinding, synchronise)
import Perspectives.ScheduledAssignment (ScheduledAssignment(..))
import Perspectives.Sync.Transaction (Transaction(..))
import Perspectives.Types.ObjectGetters (computesDatabaseQueryRole, hasContextAspect, isDatabaseQueryRole)
import Perspectives.Warning (PerspectivesWarning(..))
import Unsafe.Coerce (unsafeCoerce)

bindAllWithPermission :: RoleInstance -> Array RoleInstance -> MonadPerspectivesTransaction Unit
bindAllWithPermission filler targets = do
  author <- gets (_.authoringRole <<< unwrap)
  fillerChain <- lift $ allFillers filler
  allowed <- catMaybes <$> for (nub targets) \target -> do
    targetType <- lift $ roleType_ target
    permission <- lift $ roleHasPerspectiveOnRoleWithVerb author targetType [ Fill, CreateAndFill ] Nothing Nothing
    case permission of
      Left e@(UnauthorizedForRole _ _ _ _ _ _) -> do
        message <- lift $ renderPerspectivesError e
        lift $ warnAuth ("bind_ allfilledroles: skipping " <> unwrap target <> ": " <> message)
        pure Nothing
      Left e -> do
        message <- lift $ renderPerspectivesError e
        throwError $ error message
      Right false -> throwError $ error "bind_ allfilledroles: authorization returned an invalid result."
      Right true -> do
        lift $ validatePublicFiller targetType filler
        valid <- lift $ checkBinding targetType filler
        if not valid then throwError $ error ("bind_ allfilledroles: replacement filler " <> unwrap filler <> " does not satisfy " <> show targetType <> ".")
        else if target == filler || elem target fillerChain then
          throwError $ error ("bind_ allfilledroles: binding " <> unwrap target <> " would create a cycle.")
        else pure $ Just target
  for_ allowed \target -> void $ setBindingWithMode FillWithProvidedType target filler Nothing

-- Deletes, from all contexts, the role instance.
compileAssignment :: QueryFunctionDescription -> MP (Updater ContextInstance)
compileAssignment (UQD _ QF.RemoveRole rle _ _ mry) = do
  roleGetter <- context2role rle
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    for_ roles (scheduleRoleRemoval synchronise)

-- Removes, from this installation only, the contexts that fill the context role instances.
-- The context role instances themselves remain: here they become empty, at peers they stay filled.
-- Handles DBQ roles by not trying to remove anything, like RemoveContext.
compileAssignment (UQD _ QF.RemoveContextLocally rle _ _ _) = do
  roleGetter <- computesDatabaseQueryRole rle >>=
    if _ then pure \_ -> ArrayT $ pure []
    else context2role rle
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    for_ roles \ri -> do
      authorizedRole <- lift $ roleType_ ri
      contextsToBeRemoved <-
        if isExternalRole (unwrap ri) then pure [ ContextInstance $ deconstructBuitenRol $ unwrap ri ]
        else lift (ri ##= binding >=> context)
      for_ contextsToBeRemoved (scheduleLocalContextRemoval (Just (ENR authorizedRole)))

-- Removes, from all contexts, both the role with kind ContextRole that hold the contexts, and the context themselves.
-- Handles DBQ roles by not trying to remove a context role.
compileAssignment (UQD _ QF.RemoveContext rle _ _ mry) = do
  roleGetter <- computesDatabaseQueryRole rle >>=
    if _
    -- A database query role is calculated. No context role instances can be removed.
    then pure \_ -> ArrayT $ pure []
    else context2role rle
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    -- A calculated role may yield external roles; the roles they fill (if any) just lose their filler.
    let { yes: externalRoles, no: contextRoles } = partition (isExternalRole <<< unwrap) roles
    for_ externalRoles \ri -> do
      authorizedRole <- lift $ roleType_ ri
      scheduleContextRemoval (Just (ENR authorizedRole)) [] (ContextInstance $ deconstructBuitenRol $ unwrap ri)
    contextsToBeRemoved <- lift (concat <$> for contextRoles \ri -> ri ##= binding >=> context)
    case head contextRoles of
      Nothing -> pure unit
      Just ri -> do
        authorizedRole <- lift $ roleType_ ri
        users <- nub <<< concat <$> for contextRoles (scheduleRoleRemoval synchronise)
        for_ contextsToBeRemoved (scheduleContextRemoval (Just (ENR authorizedRole)) users)

-- Deletes, from all contexts, all instances of the role.
compileAssignment (UQD _ (QF.DeleteRole qualifiedRoleIdentifier) contextsToDeleteFrom _ _ _) = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextsToDeleteFrom
  roleGetter <- pure $ getRoleInstances (ENR qualifiedRoleIdentifier)
  pure \contextId -> do
    ctxts <- lift (contextId ##= contextGetter)
    for_ ctxts \ctxtToDeleteFrom -> do
      (roles :: Array RoleInstance) <- lift (ctxtToDeleteFrom ##= roleGetter)
      for_ roles (scheduleRoleRemoval synchronise)

-- Deletes, from all contexts, all instances of the role and the context that fills it.
-- Handles DBQ roles by not trying to remove a context role.
compileAssignment (UQD _ (QF.DeleteContext qualifiedRoleIdentifier) contextsToDeleteFrom _ _ _) = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- isDatabaseQueryRole qualifiedRoleIdentifier >>=
    if _
    -- A database query role is calculated. No context role instances can be removed.
    then pure \_ -> ArrayT $ pure []
    else context2context contextsToDeleteFrom
  pure \contextId -> do
    ctxts <- lift (contextId ##= contextGetter)
    for_ ctxts \ctxtToDeleteFrom -> do
      -- Remove all role instances and remove all contexts bound to them.
      roles <- lift (ctxtToDeleteFrom ##= getRoleInstances qualifiedRoleIdentifier)
      -- A calculated context role yields external roles; the roles they fill (if any) just lose their filler.
      let { yes: externalRoles, no: rolesToBeRemoved } = partition (isExternalRole <<< unwrap) roles
      for_ externalRoles \ri -> scheduleContextRemoval (Just qualifiedRoleIdentifier) [] (ContextInstance $ deconstructBuitenRol $ unwrap ri)
      contextsToBeRemoved <- lift (concat <$> for rolesToBeRemoved \ri -> ri ##= binding >=> context)
      users <- nub <<< concat <$> for rolesToBeRemoved (scheduleRoleRemoval synchronise)
      for_ contextsToBeRemoved (scheduleContextRemoval (Just qualifiedRoleIdentifier) users)

compileAssignment qfd@(UQD _ (QF.CreateContext _ _) _ _ _ _) = unsafePartial compileContextAssignment qfd Nothing

compileAssignment qfd@(BQD _ (QF.CreateContext _ _) _ nameGetterDescription _ _ _) = unsafePartial compileContextAssignment
  (unsafePartial makeUQD qfd)
  (Just nameGetterDescription)

compileAssignment qfd@(UQD _ (QF.CreateRootContext _) _ _ _ _) = unsafePartial compileContextAssignment qfd Nothing

compileAssignment qfd@(BQD _ (QF.CreateRootContext _) _ nameGetterDescription _ _ _) = unsafePartial compileContextAssignment
  (unsafePartial makeUQD qfd)
  (Just nameGetterDescription)

compileAssignment qfd@(UQD _ (QF.CreateContext_ _) _ _ _ _) = unsafePartial compileContextAssignment qfd Nothing

compileAssignment qfd@(BQD _ (QF.CreateContext_ _) _ nameGetterDescription _ _ _) = unsafePartial compileContextAssignment
  (unsafePartial makeUQD qfd)
  (Just nameGetterDescription)

compileAssignment qfd@(UQD _ (QF.CreateRole qualifiedRoleIdentifier) _ _ _ _) = unsafePartial compileRoleAssignment qfd Nothing

compileAssignment qfd@(BQD _ (QF.CreateRole qualifiedRoleIdentifier) _ nameGetterDescription _ _ _) = unsafePartial compileRoleAssignment
  (unsafePartial makeUQD qfd)
  (Just nameGetterDescription)

compileAssignment (BQD _ QF.Move roleToMove contextToMoveTo _ _ mry) = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextToMoveTo
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role roleToMove
  if (pessimistic mry) then pure \contextId -> do
    c <- lift (contextId ##>> contextGetter)
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    case head roles of
      Nothing -> pure unit
      Just role -> try (lift $ getPerspectRol role) >>=
        handlePerspectRolError "compileAssignment, Move"
          (\((PerspectRol { context, pspType }) :: PerspectRol) -> for roles (moveRoleInstanceToAnotherContext context c pspType Nothing))

  else pure \contextId -> do
    ctxt <- lift (contextId ##> contextGetter)
    case ctxt of
      Nothing -> pure unit
      Just c -> do
        (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
        case head roles of
          Nothing -> pure unit
          Just role -> try (lift $ getPerspectRol role) >>=
            handlePerspectRolError "compileAssignment, Move"
              (\((PerspectRol { context, pspType }) :: PerspectRol) -> for roles (moveRoleInstanceToAnotherContext context c pspType Nothing))

compileAssignment (BQD _ (QF.Bind qualifiedRoleIdentifier) bindings contextToBindIn _ _ _) = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextToBindIn
  (bindingsGetter :: (ContextInstance ~~> RoleInstance)) <- context2role bindings
  pure \contextId -> do
    ctxts <- lift (contextId ##= contextGetter)
    if null ctxts then lift $ logWhen Trace RESOURCE
      (show <$> (humanizePerspectivesWarning $ NoContextToBindIn qualifiedRoleIdentifier contextId))
    else pure unit
    (bindings' :: Array RoleInstance) <- lift (contextId ##= bindingsGetter)
    if null bindings' then lift $ logWhen Trace RESOURCE
      (show <$> (humanizePerspectivesWarning $ NoBindings qualifiedRoleIdentifier contextId))
    else pure unit
    for_ ctxts \ctxt -> do
      roleTypesToCreate' <- roleContextualisations ctxt qualifiedRoleIdentifier
      for_ roleTypesToCreate' \objectType ->
        for_ bindings' \bndg -> createAndAddRoleInstance
          objectType
          (unwrap ctxt)
          (RolSerialization { id: Nothing, properties: PropertySerialization empty, binding: Just (unwrap bndg) })

compileAssignment (BQD _ QF.Bind_ binding binder _ _ _) = do
  (bindingGetter :: (ContextInstance ~~> RoleInstance)) <- context2role binding
  (binderGetter :: (ContextInstance ~~> RoleInstance)) <- context2role binder
  pure \contextId -> do
    (binding' :: Maybe RoleInstance) <- lift (contextId ##> bindingGetter)
    case binding' of
      Nothing -> lift $ logWhen Trace RESOURCE
        (show <$> (humanizePerspectivesWarning $ NoBinding contextId))
      Just _ -> pure unit
    (binder' :: Maybe RoleInstance) <- lift (contextId ##> binderGetter)
    case binder' of
      Nothing -> lift $ logWhen Trace RESOURCE
        (show <$> (humanizePerspectivesWarning $ NoBinder contextId))
      Just _ -> pure unit
    -- setBinding caches, saves, sets isMe and me.
    void $ case binding', binder' of
      Just binding'', Just binder'' -> setBinding binder'' binding'' Nothing
      _, _ -> pure []

compileAssignment (BQD _ QF.BindAll_ binding binder _ _ _) = do
  bindingGetter <- context2role binding
  binderGetter <- context2role binder
  pure \contextId -> do
    replacement <- lift (contextId ##> bindingGetter)
    targets <- lift (contextId ##= binderGetter)
    case replacement of
      Nothing -> throwError $ error "bind_ allfilledroles: no replacement filler."
      Just filler -> bindAllWithPermission filler targets

compileAssignment (UQD _ (QF.RemoveAsFillerOfType roleType) fillerQfd _ _ _) = do
  (fillerGetter :: (ContextInstance ~~> RoleInstance)) <- context2role fillerQfd
  EnumeratedRole role <- getEnumeratedRole roleType
  pure \contextId -> do
    fillers <- lift (contextId ##= fillerGetter)
    for_ fillers \filler -> do
      filledRoles <- lift (filler ##= OG.getFilledRoles role.context roleType)
      for_ filledRoles removeBinding

compileAssignment (UQD _ QF.RemoveAsFiller fillerQfd _ _ _) = do
  (fillerGetter :: (ContextInstance ~~> RoleInstance)) <- context2role fillerQfd
  pure \contextId -> do
    fillers <- lift (contextId ##= fillerGetter)
    for_ fillers \filler -> do
      filledRoles <- lift (filler ##= OG.allRoleBinders)
      for_ filledRoles removeBinding

compileAssignment (UQD _ QF.RemoveFiller filledQfd _ _ _) = do
  (filledGetter :: (ContextInstance ~~> RoleInstance)) <- context2role filledQfd
  pure \contextId -> do
    filledRoles <- lift (contextId ##= filledGetter)
    for_ filledRoles removeBinding

compileAssignment (BQD _ QF.RemoveFiller fillerQfd filledQfd _ _ _) = do
  (fillerGetter :: (ContextInstance ~~> RoleInstance)) <- context2role fillerQfd
  (filledGetter :: (ContextInstance ~~> RoleInstance)) <- context2role filledQfd
  pure \contextId -> do
    fillers <- lift (contextId ##= fillerGetter)
    filledRoles <- lift (contextId ##= filledGetter)
    for_ filledRoles \filledRole -> do
      mCurrentFiller <- lift (filledRole ##> binding)
      case mCurrentFiller of
        Nothing -> pure unit
        Just currentFiller ->
          when (currentFiller `elem` fillers)
            $ void
            $ removeBinding filledRole

compileAssignment (UQD _ (QF.DeleteProperty qualifiedProperty) roleQfd _ _ _) = do
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role roleQfd
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    deleteProperty roles qualifiedProperty Nothing

compileAssignment (BQD _ (QF.RemovePropertyValue qualifiedProperty) valueQfd roleQfd _ _ _) = do
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role roleQfd
  (valueGetter :: (ContextInstance ~~> Value)) <- context2propertyValue valueQfd
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    (values :: Array Value) <- lift (contextId ##= valueGetter)
    removeProperty roles qualifiedProperty Nothing values

compileAssignment (BQD _ (QF.AddPropertyValue qualifiedProperty) valueQfd roleQfd _ _ _) = do
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role roleQfd
  (valueGetter :: (ContextInstance ~~> Value)) <- context2propertyValue valueQfd
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    (values :: Array Value) <- lift (contextId ##= valueGetter)
    addProperty roles qualifiedProperty (flip Tuple Nothing <$> values)

compileAssignment (BQD _ (QF.SetPropertyValue qualifiedProperty) valueQfd roleQfd _ _ _) = do
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role roleQfd
  (valueGetter :: (ContextInstance ~~> Value)) <- context2propertyValue valueQfd
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    (values :: Array Value) <- lift (contextId ##= valueGetter)
    setProperty roles qualifiedProperty Nothing values

compileAssignment (MQD _ (QF.CreateFileF mimeType qualifiedProperty) args _ _ _) = do
  -- args = [filenameQfd, contentQfd, roleQfd]
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role (unsafePartial fromJust $ index args 2)
  (contentGetter :: (ContextInstance ~~> Value)) <- context2propertyValue (unsafePartial fromJust $ index args 1)
  (fileNameGetter :: (ContextInstance ~~> Value)) <- context2propertyValue (unsafePartial fromJust $ index args 0)
  pure \contextId -> do
    (roles :: Array RoleInstance) <- lift (contextId ##= roleGetter)
    (contents :: Array Value) <- lift (contextId ##= contentGetter)
    (fileNames :: Array Value) <- lift (contextId ##= fileNameGetter)
    case head roles, head contents, head fileNames of
      -- Notice that the content is a string. It is eventually passed on to toFile as a Foreign value and 
      -- then passed on to the File constructor. This constructor accepts Strings just as well as ArrayBuffers.
      Just roleInstance, Just content, Just (Value fileName) -> do
        dbLoc <- lift $ databaseLocation $ unwrap roleInstance
        { documentName } <- lift $ resourceIdentifier2DocLocator (unwrap roleInstance)
        setProperty roles qualifiedProperty Nothing [ Value $ writePerspectivesFile { fileName, mimeType, propertyType: qualifiedProperty, database: dbLoc, roleFileName: documentName } ]
        void $ saveFile roleInstance qualifiedProperty (unsafeToForeign content) mimeType Nothing
      Just roleInstance, Nothing, Just (Value fileName) -> do
        dbLoc <- lift $ databaseLocation $ unwrap roleInstance
        { documentName } <- lift $ resourceIdentifier2DocLocator (unwrap roleInstance)
        setProperty roles qualifiedProperty Nothing [ Value $ writePerspectivesFile { fileName, mimeType, propertyType: qualifiedProperty, database: dbLoc, roleFileName: documentName } ]
        void $ saveFile roleInstance qualifiedProperty (unsafeToForeign "") mimeType Nothing
      Nothing, _, Just (Value fileName) -> throwError (error $ "No role instance found to attach the file '" <> fileName <> "' to.")
      _, _, _ -> throwError (error $ "some of the arguments to create file are missing.")

-- Even though SequenceF is compiled in the QueryCompiler, we need to handle it here, too.
-- In the QueryCompiler, the components will be variable bindings.
-- Here they will be assignments.
compileAssignment (BQD _ (BinaryCombinator SequenceF) f1 f2 _ _ _) = do
  if (typeTimeOnly f1)
  -- Skip all VarBindings that were meant for the description compiler only.
  -- These will be bindings that are added by the core in the StateCompilers.
  then
    if (typeTimeOnly f2) then pure \c -> pure unit
    else compileAssignment f2
  else do
    if (typeTimeOnly f2) then compileAssignment f1
    else do
      f1' <- compileAssignment f1
      f2' <- compileAssignment f2
      pure \c -> (f1' c *> f2' c)

compileAssignment (UQD _ WithFrame f1 _ _ _) = do
  f1' <- compileAssignment f1
  pure \c -> do
    old <- lift pushFrame
    _ <- f1' c
    lift $ restoreFrame old

compileAssignment (UQD _ (BindVariable varName) f1 _ _ _) = do
  f1' <- context2string f1
  pure \contextId -> do
    v <- lift (contextId ##= f1')
    lift $ addBinding varName (unsafeCoerce v)

compileAssignment (UQD _ (BindResultFromCreatingAssignment varName) f1 _ _ _) = do
  f1' <- compileCreatingAssignments f1
  pure \contextId -> do
    v <- f1' contextId
    lift $ addBinding varName v

compileAssignment (MQD _ (ExternalEffectWithArguments functionName) args _ _ _) = do
  f <- case lookupHiddenFunction functionName of
    Nothing -> throwError $ error $ "Unknown action invocation effect: " <> functionName
    Just effect -> pure effect
  getters <- traverse context2string args
  pure \contextId -> do
    values <- lift $ traverse (\getter -> contextId ##= getter) getters
    (unsafeCoerce f :: Array (Array String) -> MPT Unit) values

compileAssignment (MQD dom (ExternalEffectFullFunction functionName) args _ _ _) = do
  (f :: HiddenFunction) <- pure $ unsafePartial $ fromJust $ lookupHiddenFunction functionName
  (argFunctions :: Array (ContextInstance ~~> String)) <- traverse (unsafeCoerce compileFunction) args
  pure
    ( \(c :: ContextInstance) -> catchError
        do
          (values :: Array (Array String)) <- lift $ traverse (\g -> c ##= g) argFunctions
          (nrOfParameters :: Int) <- pure $ unsafePartial (fromJust $ lookupHiddenFunctionNArgs functionName)
          -- Notice that the number of parameters given ignores the default argument (context or role) that the function is applied to anyway.
          -- If we do have an extra argument value, supply it as the last argument instead of r.
          (lastArgument :: ContextInstance) <- case index values nrOfParameters of
            Nothing -> pure c
            Just v -> pure $ ContextInstance (unsafePartial (unsafeIndex v 0))
          case unsafePartial $ fromJust $ lookupHiddenFunctionNArgs functionName of
            0 -> (unsafeCoerce f :: ContextInstance -> MPT Unit) lastArgument
            1 -> (unsafeCoerce f :: (Array String -> ContextInstance -> MPT Unit))
              (unsafePartial (unsafeIndex values 0))
              lastArgument
            2 -> (unsafeCoerce f :: (Array String -> Array String -> ContextInstance -> MPT Unit))
              (unsafePartial (unsafeIndex values 0))
              (unsafePartial (unsafeIndex values 1))
              lastArgument
            3 -> (unsafeCoerce f :: (Array String -> Array String -> Array String -> ContextInstance -> MPT Unit))
              (unsafePartial (unsafeIndex values 0))
              (unsafePartial (unsafeIndex values 1))
              (unsafePartial (unsafeIndex values 2))
              lastArgument
            4 -> (unsafeCoerce f :: (Array String -> Array String -> Array String -> Array String -> ContextInstance -> MPT Unit))
              (unsafePartial (unsafeIndex values 0))
              (unsafePartial (unsafeIndex values 1))
              (unsafePartial (unsafeIndex values 2))
              (unsafePartial (unsafeIndex values 3))
              lastArgument
            5 -> (unsafeCoerce f :: (Array String -> Array String -> Array String -> Array String -> Array String -> ContextInstance -> MPT Unit))
              (unsafePartial (unsafeIndex values 0))
              (unsafePartial (unsafeIndex values 1))
              (unsafePartial (unsafeIndex values 2))
              (unsafePartial (unsafeIndex values 3))
              (unsafePartial (unsafeIndex values 4))
              lastArgument
            6 -> (unsafeCoerce f :: (Array String -> Array String -> Array String -> Array String -> Array String -> Array String -> ContextInstance -> MPT Unit))
              (unsafePartial (unsafeIndex values 0))
              (unsafePartial (unsafeIndex values 1))
              (unsafePartial (unsafeIndex values 2))
              (unsafePartial (unsafeIndex values 3))
              (unsafePartial (unsafeIndex values 4))
              (unsafePartial (unsafeIndex values 5))
              lastArgument
            _ -> throwError (error "Too many arguments for external core module: maximum is 6")
        \e -> do
          errorCompiler $ "Error for ExternalEffectFullFunction: " <> show e
          when (propagateEffectFailure functionName) $ throwError e
    )

compileAssignment (MQD dom (ExternalDestructiveFunction functionName) args _ _ _) = do
  (argFunctions :: Array (ContextInstance ~~> String)) <- traverse (unsafeCoerce compileFunction) args
  pure
    ( \c -> do
        (values :: Array (Array String)) <- lift $ traverse (\g -> c ##= g) argFunctions
        modify
          ( over Transaction \t@{ scheduledAssignments } -> t
              { scheduledAssignments = scheduledAssignments `union` [ ExecuteDestructiveEffect functionName (unwrap c) values ] }
          )
    )

-- Catchall, remove when all cases have been covered.
compileAssignment otherwise = throwError (error ("Found unknown case for compileAssignment: " <> show otherwise))

compileRoleAssignment :: Partial => QueryFunctionDescription -> Maybe QueryFunctionDescription -> MP (Updater ContextInstance)
compileRoleAssignment (UQD _ (QF.CreateRole qualifiedRoleIdentifier) contextGetterDescription _ _ _) mnameGetterDescription = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure \contextId -> do
    ctxts <- lift (contextId ##= contextGetter)
    localName <- case mNameGetter of
      Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
      Nothing -> pure Nothing
    for_ ctxts \ctxt -> do
      roleTypesToCreate <- roleContextualisations ctxt qualifiedRoleIdentifier
      -- If the role type is indexed, adds the created instance to the indexed roles in PerspectivesState.
      for_ roleTypesToCreate \qualifiedRoleIdentifier' -> createAndAddRoleInstance qualifiedRoleIdentifier' (unwrap ctxt)
        (RolSerialization { id: localName, properties: PropertySerialization empty, binding: Nothing })

-- Create a context. Fill a new context role instance with its external role, unless it is a DBQ role.
compileContextAssignment :: Partial => QueryFunctionDescription -> Maybe QueryFunctionDescription -> MP (Updater ContextInstance)
compileContextAssignment (UQD _ (QF.CreateContext qualifiedContextTypeIdentifier qualifiedRoleIdentifier) contextGetterDescription _ _ _) mnameGetterDescription = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure \(contextId :: ContextInstance) -> do
    ctxts <- lift (contextId ##= contextGetter)
    localName <- case mNameGetter of
      Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
      Nothing -> pure Nothing
    for_ ctxts \ctxt -> do
      case qualifiedRoleIdentifier of
        -- calculatedType is guaranteed by the statementcompiler to be a DBQ role.
        -- Create a context without binding contextrole.
        -- Calculated Roles cannot be specialised, and there is no way to model a specialised embedded context type.
        CR calculatedType -> void do
          contextCreationResult <- runExceptT $ constructContext Nothing
            ( ContextSerialization defaultContextSerializationRecord
                { ctype = unwrap qualifiedContextTypeIdentifier
                , id = localName
                }
            )
          case contextCreationResult of
            Left e -> do
              lift (renderPerspectivesError e >>= errorCompiler)
              pure $ Left e
            Right (ContextInstance newContext) -> pure $ Right newContext
        ENR enumeratedType -> do
          -- Get the contextualised versions of the role type that we should create.
          roleTypesToCreate <- roleContextualisations ctxt enumeratedType
          -- Now, each of these role types may have a more restricted filler.
          for_ roleTypesToCreate \roleTypeToCreate -> do
            contextTypesToCreate' <- lift $ contextTypesToCreateFor qualifiedContextTypeIdentifier roleTypeToCreate
            for contextTypesToCreate' \contextTypeToCreate -> void do
              contextCreationResult <- runExceptT $ constructContext (Just $ ENR roleTypeToCreate)
                ( ContextSerialization defaultContextSerializationRecord
                    { ctype = unwrap contextTypeToCreate
                    , id = localName
                    }
                )
              case contextCreationResult of
                Left e -> do
                  lift (renderPerspectivesError e >>= errorCompiler)
                  pure $ Left e
                Right (ContextInstance newContext) -> do
                  void $ createAndAddRoleInstance roleTypeToCreate (unwrap ctxt)
                    ( RolSerialization
                        { id: Nothing
                        , properties: PropertySerialization empty
                        , binding: Just $ Identifier.buitenRol newContext
                        }
                    )
                  pure $ Right newContext

compileContextAssignment (UQD _ (QF.CreateRootContext qualifiedContextTypeIdentifier) contextGetterDescription _ _ _) mnameGetterDescription = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure $ withAuthoringRole
    (ENR $ EnumeratedRoleType sysUser)
    \(contextId :: ContextInstance) -> do
      ctxts <- lift (contextId ##= contextGetter)
      localName <- case mNameGetter of
        Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
        Nothing -> pure Nothing
      -- As root contexts should be constructed by sys:PerspectivesSystem$User, we set the authoringRole of the transaction temporarily to that value.
      -- Since all indexed contexts are bound in sys:MySystem, we cannot have a root context that is indexed.
      for_ ctxts \ctxt -> do
        r <- runExceptT $ constructContext Nothing
          ( ContextSerialization defaultContextSerializationRecord
              { ctype = unwrap qualifiedContextTypeIdentifier
              , id = localName
              }
          )
        case r of
          Left e -> do
            lift (renderPerspectivesError e >>= errorCompiler)
            pure $ Left e
          Right (ContextInstance newContext) -> pure $ Right newContext

compileContextAssignment (UQD _ (QF.CreateContext_ qualifiedContextTypeIdentifier) roleGetterDescription _ _ _) mnameGetterDescription = do
  (roleGetter :: (ContextInstance ~~> RoleInstance)) <- context2role roleGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure \(contextId :: ContextInstance) -> do
    roles <- lift (contextId ##= roleGetter)
    localName <- case mNameGetter of
      Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
      Nothing -> pure Nothing
    for_ roles \roleInstance -> do
      -- TODO. Breid qualifiedRoleIdentifier uit naar RoleType: nu hanteren we alleen EnumeratedRoleType.
      roleTypeToFill <- lift $ roleType_ roleInstance
      -- Get the context types whose external roles may be bound to this role type we're about to fill.
      -- Keep only those that are a specialisation of qualifiedContextTypeIdentifier.
      contextTypesToCreate <-
        lift
          ( bindingOfRole (ENR roleTypeToFill)
              >>= pure <<< (map contextOfADT)
              >>= pure <<< (map allLeavesInADT)
          )
          >>= maybe (pure []) (filterA \cType -> lift (cType ###>> hasContextAspect qualifiedContextTypeIdentifier))
      -- We can only create one context instance for this roleInstance. 
      -- Arbitrarily, we choose the first context type:
      case head contextTypesToCreate of
        Nothing -> pure unit
        Just contextTypeToCreate -> void $ do
          newContext <- runExceptT $ constructContext (Just $ ENR roleTypeToFill)
            ( ContextSerialization defaultContextSerializationRecord
                { ctype = unwrap contextTypeToCreate
                , id = localName
                }
            )
          case newContext of
            Left e -> do
              lift (renderPerspectivesError e >>= errorCompiler)
              pure $ Left e
            Right (ContextInstance ctxtId) -> do
              -- now bind it in the role instance.
              void $ setFirstBinding roleInstance (RoleInstance $ Identifier.buitenRol ctxtId) Nothing
              pure $ Right ctxtId

makeUQD :: Partial => QueryFunctionDescription -> QueryFunctionDescription
makeUQD (BQD dom qf contextGetterDescription _ ran fun man) =
  (UQD dom qf contextGetterDescription ran fun man)

-- | This is a special way to compile Creating assignment statements, that result in a function that actually returns
-- | something, as opposed to ordinary assignment statements (including Creating statements) that return nothing.
-- | For a context, the role that binds the external role of the newly created context is returned.
compileCreatingAssignments :: QueryFunctionDescription -> MP (ContextInstance -> MonadPerspectivesTransaction (Array String))
compileCreatingAssignments qfd@(UQD _ (QF.CreateContext qualifiedContextTypeIdentifier qualifiedRoleIdentifier) contextGetterDescription _ _ _) =
  unsafePartial compileContextCreatingAssignments qfd Nothing

compileCreatingAssignments qfd@(BQD _ (QF.CreateContext qualifiedContextTypeIdentifier qualifiedRoleIdentifier) contextGetterDescription mnameGetterDescription _ _ _) =
  unsafePartial compileContextCreatingAssignments (unsafePartial makeUQD qfd) (Just mnameGetterDescription)

compileCreatingAssignments qfd@(UQD _ (QF.CreateRootContext qualifiedContextTypeIdentifier) contextGetterDescription _ _ _) =
  unsafePartial compileContextCreatingAssignments qfd Nothing

compileCreatingAssignments qfd@(BQD _ (QF.CreateRootContext qualifiedContextTypeIdentifier) contextGetterDescription mnameGetterDescription _ _ _) =
  unsafePartial compileContextCreatingAssignments (unsafePartial makeUQD qfd) (Just mnameGetterDescription)

compileCreatingAssignments qfd@(UQD _ (QF.CreateRole qualifiedRoleIdentifier) _ _ _ _) =
  unsafePartial compileRoleCreatingAssignments qfd Nothing

compileCreatingAssignments qfd@(BQD _ (QF.CreateRole qualifiedRoleIdentifier) _ nameGetterDescription _ _ _) =
  unsafePartial compileRoleCreatingAssignments
    (unsafePartial makeUQD qfd)
    (Just nameGetterDescription)

compileCreatingAssignments qfd = pure \ci -> pure []

compileRoleCreatingAssignments :: Partial => QueryFunctionDescription -> Maybe QueryFunctionDescription -> MP (ContextInstance -> MonadPerspectivesTransaction (Array String))
compileRoleCreatingAssignments (UQD _ (QF.CreateRole qualifiedRoleIdentifier) contextGetterDescription _ _ _) mnameGetterDescription = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure \contextId -> do
    ctxts <- lift (contextId ##= contextGetter)
    localName <- case mNameGetter of
      Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
      Nothing -> pure Nothing
    concat <$> for ctxts \ctxt -> do
      roleTypesToCreate <- roleContextualisations ctxt qualifiedRoleIdentifier
      catMaybes <$> for roleTypesToCreate
        -- If the role type is indexed, adds the created instance to the indexed roles in PerspectivesState.
        \roleTypeToCreate -> do
          mroleIdentifier <- createAndAddRoleInstance
            roleTypeToCreate
            (unwrap ctxt)
            (RolSerialization { id: localName, properties: PropertySerialization empty, binding: Nothing })
          pure (unwrap <$> mroleIdentifier)

-- | The context types to instantiate for `create context X bound to R`, where R has been contextualised
-- | to `roleType`. These are the leaves of R's filler restriction that specialise X (X itself included).
-- | When there are none, but X specialises one of those leaves, X itself is an acceptable filler.
-- | If more than one specialisation qualifies, X itself is left out.
contextTypesToCreateFor :: ContextType -> EnumeratedRoleType -> MP (Array ContextType)
contextTypesToCreateFor requested roleType = do
  mfillerLeaves <- map (allLeavesInADT <<< contextOfADT) <$> bindingOfRole (ENR roleType)
  case mfillerLeaves of
    Nothing -> pure []
    Just fillerLeaves -> do
      specialisations <- filterA (\cType -> cType ###>> hasContextAspect requested) fillerLeaves
      if null specialisations then do
        generalisations <- filterA (\cType -> requested ###>> hasContextAspect cType) fillerLeaves
        pure $ if null generalisations then [] else [ requested ]
      else if length specialisations > 1 then pure $ filter (notEq requested) specialisations
      else pure specialisations

compileContextCreatingAssignments :: Partial => QueryFunctionDescription -> Maybe QueryFunctionDescription -> MP (ContextInstance -> MonadPerspectivesTransaction (Array String))
compileContextCreatingAssignments (UQD _ (QF.CreateContext qualifiedContextTypeIdentifier qualifiedRoleIdentifier) contextGetterDescription _ _ _) mnameGetterDescription = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure \(contextId :: ContextInstance) -> do
    ctxts <- lift (contextId ##= contextGetter)
    localName <- case mNameGetter of
      Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
      Nothing -> pure Nothing
    results <- concat <$> for ctxts \ctxt -> do
      case qualifiedRoleIdentifier of
        -- calculatedType is guaranteed by the statementcompiler to be a DBQ role.
        -- Create a context without binding contextrole.
        CR calculatedType -> singleton <$> do
          r <- runExceptT $ constructContext
            Nothing
            ( ContextSerialization defaultContextSerializationRecord
                { ctype = unwrap qualifiedContextTypeIdentifier
                , id = localName
                }
            )
          case r of
            Left e -> do
              lift (renderPerspectivesError e >>= errorCompiler)
              pure $ Left e
            Right ci -> pure $ Right $ buitenRol $ unwrap ci

        ENR enumeratedType -> do
          -- Get the contextualised versions of the role type that we should create.
          roleTypesToCreate <- roleContextualisations ctxt enumeratedType
          -- Now, each of these role types may have a more restricted filler.
          concat <$> for roleTypesToCreate \roleTypeToCreate -> do
            contextTypesToCreate' <- lift $ contextTypesToCreateFor qualifiedContextTypeIdentifier roleTypeToCreate
            for contextTypesToCreate' \contextTypeToCreate -> do
              r <- runExceptT $ constructContext (Just $ ENR roleTypeToCreate)
                ( ContextSerialization defaultContextSerializationRecord
                    { ctype = unwrap contextTypeToCreate
                    , id = localName
                    }
                )
              case r of
                Left e -> do
                  lift (renderPerspectivesError e >>= errorCompiler)
                  pure $ Left e
                Right (ContextInstance contextIdentifier) -> do
                  mroleIdentifier <- createAndAddRoleInstance
                    roleTypeToCreate
                    (unwrap ctxt)
                    ( RolSerialization
                        { id: Nothing
                        , properties: PropertySerialization empty
                        , binding: Just $ Identifier.buitenRol contextIdentifier
                        }
                    )
                  case mroleIdentifier of
                    Nothing -> pure $ Left $ Custom ("Could not create role instance of type " <> show roleTypeToCreate <> " in context " <> unwrap ctxt <> " because this functional role already has an instance")
                    Just roleIdentifier -> pure $ Right $ unwrap roleIdentifier
    pure $ catMaybes (hush <$> results)

compileContextCreatingAssignments (UQD _ (QF.CreateRootContext qualifiedContextTypeIdentifier) contextGetterDescription _ _ _) mnameGetterDescription = do
  (contextGetter :: (ContextInstance ~~> ContextInstance)) <- context2context contextGetterDescription
  (mNameGetter :: Maybe (ContextInstance ~~> String)) <- case mnameGetterDescription of
    Just nameGetterDescription -> Just <$> context2string nameGetterDescription
    Nothing -> pure Nothing
  pure \(contextId :: ContextInstance) -> do
    originalRole <- gets (_.authoringRole <<< unwrap)
    modify (over Transaction \t -> t { authoringRole = (ENR $ EnumeratedRoleType sysUser) })
    ctxts <- lift (contextId ##= contextGetter)
    localName <- case mNameGetter of
      Just nameGetter -> lift $ Just <$> (contextId ##>> nameGetter)
      Nothing -> pure Nothing
    -- As root contexts should be constructed by sys:PerspectivesSystem$User, we set the authoringRole of the transaction temporarily to that value.
    (r :: Array (Either PerspectivesError String)) <- for ctxts \ctxt -> do
      contextCreationResult <- runExceptT $ constructContext Nothing
        ( ContextSerialization defaultContextSerializationRecord
            { ctype = unwrap qualifiedContextTypeIdentifier
            , id = localName
            }
        )
      case contextCreationResult of
        Left e -> do
          lift (renderPerspectivesError e >>= errorCompiler)
          pure $ Left e
        Right (ContextInstance ctxtId) -> pure $ Right ctxtId
    modify (over Transaction \t -> t { authoringRole = originalRole })
    pure $ catMaybes (hush <$> r)

-- | Temporarily change the subject of effects to a particular role type (not necessarily the instance of sys:PerspectivesSystem$User)
withAuthoringRole :: forall a. RoleType -> Updater a -> a -> MonadPerspectivesTransaction Unit
withAuthoringRole aRole updater a = do
  originalRole <- gets (_.authoringRole <<< unwrap)
  modify (over Transaction \t -> t { authoringRole = aRole })
  catchError (updater a) \e -> do
    modify (over Transaction \t -> t { authoringRole = originalRole })
    throwError e
  modify (over Transaction \t -> t { authoringRole = originalRole })
