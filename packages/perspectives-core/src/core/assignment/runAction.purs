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

module Perspectives.Assignment.RunAction where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.Trans.Class (lift)
import Perspectives.Checking.ActionParameters (bindActionArguments)
import Data.Array (elem)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Effect.Exception (error)
import Foreign.Object as Object
import Partial.Unsafe (unsafePartial)
import Perspectives.CompileActionEffect (compileActionEffectWith)
import Perspectives.CompileAssignment (compileAssignment, withAuthoringRole)
import Perspectives.CompileRoleAssignment (compileAssignmentFromRole)
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction, (##=), (##>))
import Perspectives.DomeinCache (lookupStableModelUri, retrieveDomeinFile)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.HumanReadableType (translateType)
import Perspectives.Identifiers (isTypeUri, typeUri2ModelUri)
import Perspectives.Instances.Me (getMeInRoleAndContext)
import Perspectives.Instances.ObjectGetters (contextType_, roleType_)
import Perspectives.Logging (debugAction)
import Perspectives.PerspectivesState (addBinding, pushFrame, restoreFrame)
import Perspectives.Representation.Action (Action(..)) as ACTION
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.Action (DeclaredContextAction)
import Perspectives.Representation.Class.Role (getRoleType)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..))
import Perspectives.Representation.Perspective (Perspective(..))
import Perspectives.Representation.TypeIdentifiers (ActionIdentifier(..), RoleType(..))
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Types.ObjectGetters (equalsOrSpecialisesContextADT, equalsOrSpecialisesRoleType_, findPerspective, findPerspectiveForObject, getAction, getActionFromUnqualifiedName, getContextAction, getContextActionFromUnqualifiedName)

getDeclaredContextAction :: String -> MonadPerspectives (Maybe DeclaredContextAction)
getDeclaredContextAction name = case typeUri2ModelUri name of
  Nothing -> pure Nothing
  Just owner -> do
    DomeinFile { declaredContextActions } <- lookupStableModelUri (ModelUri owner) >>= retrieveDomeinFile
    pure $ declaredContextActions >>= Object.lookup name

-- | Execute a context action on behalf of a user role type in a context instance.
-- | Parameters:
-- |   user       – String identifying the user role type
-- |   actionName – String identifying the action (qualified or unqualified)
-- |   context    – String identifying the context instance
-- | Throws an error when the action or the user role instance cannot be found.
runContextAction :: String -> String -> String -> MonadPerspectivesTransaction Unit
runContextAction user actionName context = runContextActionWithArguments user actionName context []

runContextActionWithArguments :: String -> String -> String -> Array (Array String) -> MonadPerspectivesTransaction Unit
runContextActionWithArguments user actionName context arguments = do
  declaredUserRoleType <- lift $ getRoleType user
  declaration <- lift $ getDeclaredContextAction actionName
  for_ declaration \signature -> do
    actualContextType <- lift $ contextType_ (ContextInstance context)
    compatible <- lift $ equalsOrSpecialisesContextADT (UET actualContextType) (UET signature.contextType)
    if compatible then pure unit
    else throwError $ error $ "Action '" <> actionName <> "' cannot execute in context '" <> context <> "': incompatible context type."
  muserRoleInstance <- lift ((ContextInstance context) ##> getMeInRoleAndContext declaredUserRoleType)
  maction' <- lift $ findAction declaredUserRoleType
  -- The declared user role type may be a generalisation (e.g. when the context is only statically known
  -- by an aspect) that lacks the action. Then dispatch on the actual type of the user role instance.
  Tuple userRoleType maction <- case declaration, maction', muserRoleInstance of
    Just signature, _, Just userInstance -> do
      compatible <- case signature.userRoleType of
        CR _ -> do
          actors <- lift ((ContextInstance context) ##= getMeInRoleAndContext signature.userRoleType)
          pure $ elem userInstance actors
        ENR _ -> do
          instanceType <- lift $ ENR <$> roleType_ userInstance
          lift $ equalsOrSpecialisesRoleType_ instanceType signature.userRoleType
      if compatible then pure $ Tuple signature.userRoleType (Just signature.action)
      else throwError $ error $ "Action '" <> actionName <> "' cannot execute for user role '" <> user <> "': incompatible user role type."
    Nothing, Nothing, Just userInstance -> do
      instanceType <- lift $ ENR <$> roleType_ userInstance
      Tuple instanceType <$> lift (findAction instanceType)
    _, _, _ -> pure $ Tuple declaredUserRoleType maction'
  case muserRoleInstance, maction of
    Just userInstance, Just namedAction@(ACTION.Action { qfd: action }) -> do
      oldFrame <- lift $ pushFrame
      catchError
        ( do
            lift $ addBinding "currentcontext" [ context ]
            lift $ addBinding "currentactor" [ unwrap userInstance ]
            bindActionArguments namedAction arguments
            updater <- lift $ compileActionEffectWith compileAssignment action userRoleType Nothing
            readableUserRoleType <- lift $ toReadable userRoleType
            lift $ debugAction ("Executing context action '" <> actionName <> "' for user role type '" <> show readableUserRoleType <> "' in context '" <> context <> "'.")
            withAuthoringRole userRoleType updater (ContextInstance context)
        )
        \e -> do
          lift $ restoreFrame oldFrame
          throwError e
      lift $ restoreFrame oldFrame
    Nothing, _ -> do
      readableUserRoleType <- lift $ toReadable userRoleType
      throwError $ error
        $ "cannot find instance of user role type '" <> show readableUserRoleType
            <> "' when executing action with name '"
            <> actionName
            <> "'."
    _, _ -> do
      readableUserRoleType <- lift $ toReadable userRoleType
      throwError $ error
        $ "cannot identify Action with role type '" <> show readableUserRoleType
            <> "' and action name '"
            <> actionName
            <> "'."
  where
  findAction rt =
    if isTypeUri actionName then getContextAction actionName rt
    else getContextActionFromUnqualifiedName actionName rt

-- | Execute a perspective action on behalf of an authoring role in a context instance.
-- | Parameters:
-- |   authoringRole – RoleType of the user role executing the action
-- |   perspectiveId – String identifying the perspective
-- |   actionName    – String identifying the action within the perspective
-- |   context       – String identifying the context instance (= 'object' in Perspectives.Api)
-- |   object        – String identifying the role instance that is the perspective object (= 'predicate' in Perspectives.Api)
-- | Throws an error when the action or the authoring role instance cannot be found.
runAction :: RoleType -> String -> String -> String -> String -> MonadPerspectivesTransaction Unit
runAction authoringRole perspectiveId actionName context object = runActionWithArguments authoringRole perspectiveId actionName context object []

runActionWithArguments :: RoleType -> String -> String -> String -> String -> Array (Array String) -> MonadPerspectivesTransaction Unit
runActionWithArguments authoringRole perspectiveId actionName context object arguments = do
  -- maction <- lift $ (map $ getAction actionName) <$> (findPerspective authoringRole (\(Perspective { id }) -> pure $ id == perspectiveId))
  maction <-
    lift $
      map
        ( \perspective ->
            getAction actionName perspective
              <|> getActionFromUnqualifiedName actionName perspective
        )
        <$> findPerspective authoringRole (\(Perspective { id }) -> pure $ id `eq` perspectiveId)

  mauthoringRoleInstance <- lift ((ContextInstance context) ##> getMeInRoleAndContext authoringRole)
  case mauthoringRoleInstance, maction of
    Just author, Just (Just namedAction@(ACTION.Action { qfd: action })) -> do
      oldFrame <- lift $ pushFrame
      catchError
        ( do
            bindActionArguments namedAction arguments
            lift $ addBinding "currentcontext" [ context ]
            lift $ addBinding "currentactor" [ unwrap author ]
            updater <- lift $ compileActionEffectWith compileAssignmentFromRole action authoringRole Nothing
            readableAuthoringRole <- lift $ toReadable authoringRole
            readableActionName <- lift $ translateType (ActionIdentifier actionName)
            lift $ debugAction ("Executing perspective action '" <> readableActionName <> "' for authoring role type '" <> show readableAuthoringRole <> "' in context '" <> context <> "'.")
            withAuthoringRole authoringRole updater (RoleInstance object)
        )
        \e -> do
          lift $ restoreFrame oldFrame
          throwError e
      lift $ restoreFrame oldFrame
    _, _ -> do
      readableAuthoringRole <- lift $ toReadable authoringRole
      throwError $ error
        $ "cannot identify Action with role type '" <> show readableAuthoringRole
            <> "', perspectiveId '"
            <> perspectiveId
            <> "' and action name '"
            <> actionName
            <> "'."

-- | Execute a perspective action on behalf of an authoring role in a context instance,
-- | finding the perspective by matching the object role type instead of by perspective id.
-- | Parameters:
-- |   authoringRole – RoleType of the user role executing the action
-- |   actionName    – String identifying the action within the perspective
-- |   context       – String identifying the context instance (= 'object' in Perspectives.Api)
-- |   object        – String identifying the role instance that is the perspective object (= 'predicate' in Perspectives.Api)
-- | Throws an error when the perspective, action, or authoring role instance cannot be found.
-- | PARTIAL: can only be used after perspective objects have been compiled in PhaseThree.
runActionForObject :: RoleType -> String -> String -> String -> MonadPerspectivesTransaction Unit
runActionForObject authoringRole actionName context object = runActionForObjectWithArguments authoringRole actionName context object []

runActionForObjectWithArguments :: RoleType -> String -> String -> String -> Array (Array String) -> MonadPerspectivesTransaction Unit
runActionForObjectWithArguments authoringRole actionName context object arguments = do
  objectRoleType <- lift $ roleType_ (RoleInstance object)
  mperspective <- lift $ unsafePartial $ findPerspectiveForObject authoringRole (ENR objectRoleType)
  -- maction <- pure $ mperspective >>= getAction actionName
  maction <- pure $ mperspective >>= \perspective ->
    (getAction actionName perspective <|> getActionFromUnqualifiedName actionName perspective)
  mauthoringRoleInstance <- lift ((ContextInstance context) ##> getMeInRoleAndContext authoringRole)
  case mauthoringRoleInstance, maction of
    Just author, Just namedAction@(ACTION.Action { qfd: action }) -> do
      oldFrame <- lift $ pushFrame
      catchError
        ( do
            bindActionArguments namedAction arguments
            lift $ addBinding "currentcontext" [ context ]
            lift $ addBinding "currentactor" [ unwrap author ]
            updater <- lift $ compileActionEffectWith compileAssignmentFromRole action authoringRole Nothing
            readableAuthoringRole <- lift $ toReadable authoringRole
            readableActionName <- lift $ translateType (ActionIdentifier actionName)
            lift $ debugAction ("Executing perspective action '" <> readableActionName <> "' for authoring role type '" <> show readableAuthoringRole <> "' in context '" <> context <> "' on object '" <> object <> "'.")
            withAuthoringRole authoringRole updater (RoleInstance object)
        )
        \e -> do
          lift $ restoreFrame oldFrame
          throwError e
      lift $ restoreFrame oldFrame
    _, _ -> do
      readableAuthoringRole <- lift $ toReadable authoringRole
      throwError $ error
        $ "cannot identify Action with role type '" <> show readableAuthoringRole
            <> "' and action name '"
            <> actionName
            <> "' for object '"
            <> object
            <> "'."
