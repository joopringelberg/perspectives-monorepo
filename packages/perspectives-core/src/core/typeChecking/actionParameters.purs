-- SPDX-License-Identifier: GPL-3.0-or-later
module Perspectives.Checking.ActionParameters where

import Prelude

import Control.Monad.Error.Class (throwError) as Error
import Control.Monad.Error.Class (try)
import Data.Array (elem, length, nub, zip)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Exception (error)
import Foreign.Object as Object
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction)
import Perspectives.DomeinCache (lookupStableModelUri, retrieveDomeinFile)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Identifiers (isTypeUri, typeUri2ModelUri)
import Perspectives.Parsing.Arc.AST (ActionParameterE, ActionParameterTypeE(..))
import Perspectives.Query.ExpressionCompiler (qualifyLocalContextName, qualifyLocalRoleName)
import Perspectives.Parsing.Arc.PhaseTwoDefs (PhaseThree, addBinding, getsDF, lift2, throwError)
import Perspectives.Parsing.Arc.Position (ArcPosition)
import Perspectives.Parsing.Arc.Token (isReservedName, perspectDef)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.PerspectivesState (addBinding) as Runtime
import Perspectives.Query.QueryTypes (Domain(..), QueryFunctionDescription(..), functional, range)
import Perspectives.Representation.ADT (ADT(..), equalsOrSpecialises_)
import Perspectives.Representation.Action (Action(..), ActionParameter)
import Perspectives.Representation.Class.PersistentType (tryGetPerspectType)
import Perspectives.Representation.Context (Context)
import Perspectives.Representation.Class.Role (getRoleType, roleADTOfRoleType, toConjunctiveNormalForm_)
import Perspectives.Representation.QueryFunction (QueryFunction(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), RoleType, roletype2string)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.Types.ObjectGetters (equalsOrSpecialisesContextADT)
import Control.Monad.Trans.Class (lift)

compileParameters :: Array ActionParameterE -> PhaseThree (Array ActionParameter)
compileParameters declarations = do
  let names = _.name <$> declarations
  if length names /= length (nub names) then throwError $ Custom "Duplicate action parameter name."
  else pure unit
  traverse compileParameter declarations
  where
  compileParameter parameter = do
    if isReservedName perspectDef parameter.name || elem parameter.name [ "origin", "currentcontext", "currentactor", "notifieduser" ] then
      throwError $ Custom $ "Reserved action parameter name: " <> parameter.name
    else pure unit
    parameterDomain <- case parameter.parameterType of
      ValueParameter r -> pure $ VDOM r Nothing
      ContextParameter name -> do
        contexts <- getsDF (Object.keys <<< _.contexts)
        context <-
          if isTypeUri name then pure $ ContextType name
          else qualifyLocalContextName parameter.position name contexts
        target <- lift2 $ tryGetPerspectType context
        case target of
          Nothing -> throwError $ UnknownContext parameter.position parameter.position context
          Just (_ :: Context) -> pure unit
        pure $ CDOM $ UET context
      RoleParameter name -> do
        role <-
          if isTypeUri name then do
            resolved <- lift2 $ try $ getRoleType name >>= toReadable
            case resolved of
              Left _ -> throwError $ UnknownRole parameter.position parameter.position name
              Right result -> pure result
          else qualifyLocalRoleName parameter.position name
        RDOM <$> lift2 (roleADTOfRoleType role)
    pure { name: parameter.name, domain: parameterDomain }

bindParameterTypes :: Domain -> Array ActionParameter -> PhaseThree Unit
bindParameterTypes origin parameters = for_ parameters \parameter ->
  addBinding parameter.name $ SQD origin (VariableLookup parameter.name) parameter.domain True True

lookupActionParameters :: String -> MonadPerspectives (Maybe (Array ActionParameter))
lookupActionParameters name = case typeUri2ModelUri name of
  Nothing -> pure Nothing
  Just owner -> do
    DomeinFile model <- lookupStableModelUri (ModelUri owner) >>= retrieveDomeinFile
    pure $ model.actionParameters >>= Object.lookup name

checkActionArguments :: String -> RoleType -> Array QueryFunctionDescription -> ArcPosition -> ArcPosition -> PhaseThree Unit
checkActionArguments name actor arguments start end = do
  local <- getsDF (_.actionParameters)
  let qualifiedName = if isTypeUri name then name else roletype2string actor <> "$" <> name
  signature <- case local >>= Object.lookup qualifiedName of
    Just parameters -> pure $ Just parameters
    Nothing -> lift2 $ lookupActionParameters qualifiedName >>= traverse
      ( traverse \parameter -> do
          parameterDomain <- toReadable parameter.domain
          pure $ parameter { domain = parameterDomain }
      )
  case signature of
    Nothing | length arguments == 0 -> pure unit
    Nothing -> throwError $ Custom $ "Cannot resolve typed action signature: " <> name
    Just parameters -> do
      if length parameters /= length arguments then
        throwError $ WrongNumberOfArguments start end name (length parameters) (length arguments)
      else pure unit
      for_ (zip parameters arguments) \(Tuple parameter argument) -> do
        if functional argument == True then pure unit
        else throwError $ Custom $ "Action argument '" <> parameter.name <> "' for " <> name <> " must be functional."
        compatible <- lift2 $ compatibleDomain (range argument) parameter.domain
        if compatible then pure unit
        else throwError $ Custom $ "Action argument '" <> parameter.name <> "' for " <> name
          <> " has type "
          <> show (range argument)
          <> "; expected "
          <> show parameter.domain
          <> "."

compatibleDomain :: Domain -> Domain -> MonadPerspectives Boolean
compatibleDomain (VDOM actual _) (VDOM expected _) = pure $ actual == expected
compatibleDomain (CDOM actual) (CDOM expected) = equalsOrSpecialisesContextADT actual expected
compatibleDomain (RDOM actual) (RDOM expected) = do
  actualType <- toConjunctiveNormalForm_ actual
  expectedType <- toConjunctiveNormalForm_ expected
  pure $ equalsOrSpecialises_ actualType expectedType
compatibleDomain _ _ = pure false

bindActionArguments :: Action -> Array (Array String) -> MonadPerspectivesTransaction Unit
bindActionArguments (Action action) arguments = do
  parameters <- lift $ fromMaybe [] <$> lookupActionParameters action.readable
  if length parameters /= length arguments then Error.throwError $ error $
    "Action " <> action.readable <> " expects " <> show (length parameters)
      <> " arguments, received "
      <> show (length arguments)
      <> "."
  else for_ (zip parameters arguments) \(Tuple parameter values) -> do
    if length values == 1 then lift $ Runtime.addBinding parameter.name values
    else Error.throwError $ error $ "Action argument '" <> parameter.name <> "' for " <> action.readable
      <> " must contain exactly one item, received "
      <> show (length values)
      <> "."
