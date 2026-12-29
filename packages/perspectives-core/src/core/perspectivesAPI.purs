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

module Perspectives.Api where

-- import Control.Aff.Sockets (ConnectionProcess, connectionConsumer, connectionProducer, dataProducer, defaultTCPOptions, writeData)

import Control.Alternative (guard)
import Control.Coroutine (Consumer, Producer, await, runProcess, transform, ($$), ($~))
import Control.Coroutine.Aff (produce')
import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.Except (runExceptT)
import Control.Monad.Rec.Class (forever)
import Control.Monad.Reader (ask)
import Control.Monad.Trans.Class (lift)
import Control.Plus ((<|>))
import Data.Array (catMaybes, elemIndex, foldM, head, null)
import Data.Either (Either(..))
import Data.Foldable (any, elem, for_)
import Data.List.Types (NonEmptyList)
import Data.Maybe (Maybe(..), fromJust, isJust, maybe)
import Data.Newtype (class Newtype, unwrap)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (catchError, forkAff, try)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Foreign (Foreign, ForeignError, unsafeToForeign)
import Foreign.Object (empty, fromFoldable)
import Partial.Unsafe (unsafePartial)
import Perspectives.ApiTypes (ApiEffect, RequestType(..)) as Api
import Perspectives.ApiTypes (ContextSerialization(..), ContextsSerialisation(..), PropertySerialization(..), RecordWithCorrelationidentifier(..), Request(..), RequestRecord, Response(..), ResponseWithWarnings(..), RolSerialization(..), ApiEffect, mkApiEffect, showRequestRecord)
import Perspectives.Assignment.RunAction (runAction, runContextAction)
import Perspectives.Assignment.SerialiseAsDeltas (noNewPeer, serialisedAsDeltasFor_)
import Perspectives.Assignment.PropertyBearingRole (RoleProp(..), getPropertyBearingRoleInstance)
import Perspectives.Assignment.Update (addProperty, deleteProperty, saveFile, setPreferredUserRoleType, setProperty)
import Perspectives.Checking.PerspectivesTypeChecker (checkBinding, validatePublicFiller)
import Perspectives.Conversation (getHelpConversation)
import Perspectives.ContextSearch (getContextSearchModels, getContextSearchTypes, getContextSearchInstances)
import Perspectives.CoreTypes (MP, MonadPerspectives, MonadPerspectivesTransaction, PropertyValueGetter, RoleGetter, liftToInstanceLevel, runMonadPerspectives, (##=), (##>), (##>>), (###=))
import Perspectives.DependencyTracking.Array.Trans (ArrayT(..), runArrayT)
import Perspectives.DependencyTracking.Dependency (registerSupportedEffect, unregisterSupportedEffect)
import Perspectives.DomeinCache (retrieveDomeinFile)
import Perspectives.Error.Pretty (renderMultiplePerspectivesErrors, renderPerspectivesError)
import Perspectives.Fuzzysort (matchIndexedContextNames)
import Perspectives.HumanReadableType (translateType)
import Perspectives.Identifiers (buitenRol, deconstructBuitenRol, isExternalRole, isTypeUri, typeUri2ModelUri_, typeUri2couchdbFilename)
import Perspectives.Inspector.Factories (makeInspectableContext, makeInspectableRole)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.Extern.Help (getConversationBranch, mergeConversationBranchLocally)
import Perspectives.Instances.Builders (createAndAddRoleInstance, constructContext)
import Perspectives.Instances.Combinators (filter)
import Perspectives.Instances.Me (getAllMyRoleTypes, getMyType, isMe)
import Perspectives.Instances.ObjectGetters (binding, context, contextType, contextType_, externalRole, getAllFilledRoles, getContextActions, getFilledRoles, getMe, getProperty, roleType, roleType_, siblings)
import Perspectives.Instances.Values (parsePerspectivesFile)
import Perspectives.Logging (errorOther)
import Perspectives.ModelDependencies (actualSharedFileServer, allSettings, fileShareCredentials, identifiableFirstName, identifiableLastName, isOnScreen, itemOnClipboardClipboardData, itemsOnClipboard, lastShownOnScreen, mySharedFileServices, restart, selectedClipboardItem, sharedFileServices, sysUser, wwwUser)
import Perspectives.ModelGraph (constructModelGraph)
import Perspectives.Names (expandDefaultNamespaces, getMySystem, getUserIdentifier, lookupIndexedContext)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (getAttachment, toFile)
import Perspectives.Persistence.State (getSystemIdentifier)
import Perspectives.Persistence.Durability (isReadOnly)
import Perspectives.Persistent (getPerspectContext, getPerspectRol, saveMarkedResourcesOrFail)
import Perspectives.PerspectivesState (getPerspectivesUser, getPublicRolesJustLoaded, getWarnings, resetWarnings, withTransactionPriority)
import Perspectives.Proxy (createRequestEmitter, retrieveRequestEmitter)
import Perspectives.Query.QueryTypes (roleInContext2Role)
import Perspectives.Query.UnsafeCompiler (getDynamicPropertyGetter, getDynamicPropertyGetterFromLocalName, getPropertyFromTelescope, getPropertyValues, getPublicUrl, getRoleFunction, getRoleInstances)
import Perspectives.Representation.ADT (ADT, allLeavesInADT)
import Perspectives.Representation.Class.PersistentType (getCalculatedRole, getContext, getEnumeratedRole, getPerspectType)
import Perspectives.Representation.Class.Role (getRoleType, kindOfRole, perspectivesOfRoleType, rangeOfRoleCalculation, roleKindOfRoleType, completeDeclaredFillerRestriction, displayNameOfRoleType)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), PerspectivesUser(..), RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType(..), CalculatedRoleType(..), ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleKind(..), RoleType(..), StateIdentifier(..), ViewType, propertytype2string, roletype2string, toRoleType_)
import Perspectives.Representation.View (View, propertyReferences)
import Perspectives.ResourceIdentifiers (createPublicIdentifier, guid, resourceIdentifier2DocLocator)
import Perspectives.RoleStateCompiler (evaluateRoleState)
import Perspectives.RunMonadPerspectivesTransaction (detectPublicStateChanges, runMonadPerspectivesTransaction, runMonadPerspectivesTransaction')
import Perspectives.Sync.PendingTransactions (DrainMode(..), discardPendingTransactionById, drainPendingTransactions, pendingTransactionSummaries, restartPendingTransactionById)
import Perspectives.SaveUserData (FillBindingMode(..), findExactFiller, removeAllRoleInstances, removeBinding, removeContextIfUnbound, scheduleContextRemoval, scheduleRoleRemoval, setBindingWithMode, setFirstBinding, synchronise)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sync.HandleTransaction (executeTransaction)
import Perspectives.Sync.TransactionForPeer (TransactionForPeer(..))
import Perspectives.TransactionQueue (TransactionPriority(..))
import Perspectives.TypePersistence.ContextSerialisation (screenForContextAndUser, serialisedTableFormForContextAndUser)
import Perspectives.TypePersistence.PerspectiveSerialisation (getReadableName, perspectiveForContextAndUser, perspectivesForContextAndUser, settingsPerspective)
import Perspectives.Types.ObjectGetters (isDatabaseQueryRole, localRoleSpecialisation, lookForRoleType, lookForUnqualifiedRoleType, lookForUnqualifiedViewType, propertiesOfRole, rolesWithPerspectiveOnRoleAndProperty, string2EnumeratedRoleType, string2RoleType)
import Prelude (Unit, bind, discard, identity, map, negate, not, pure, show, unit, void, when, ($), (&&), (||), (/=), (<$>), (<<<), (<>), (==), (>=>), (>>=), (*>))
import Perspectives.Lsp.Server (handleLspMessage)
import Simple.JSON (read, readJSON_, unsafeStringify, writeJSON)
import Unsafe.Coerce (unsafeCoerce)

-----------------------------------------------------------
-- REQUEST, RESPONSE AND CHANNEL
-----------------------------------------------------------
-- A Producer for Requests.
requestProducer :: Producer Foreign (MonadPerspectives) Unit
requestProducer = produce' createRequestEmitter

resumeApi :: MonadPerspectives Unit
resumeApi = runProcess $ ((produce' retrieveRequestEmitter) $~ (forever (transform decodeRequest))) $$ consumeRequest

-- | Create a process that consumes requests from a producer fed by the user interface.
setupApi :: MonadPerspectives Unit
setupApi = runProcess $ (requestProducer $~ (forever (transform decodeRequest))) $$ consumeRequest

decodeRequest :: Foreign -> Request
decodeRequest f = case read f of
  (Right r) -> r
  (Left e) -> case read f of
    -- If we have a correlation identifier and a callback, we can send a message back to the client.
    Right (RecordWithCorrelationidentifier { corrId, reactStateSetter }) ->
      Request
        { request: Api.WrongRequest
        , subject: ("Perspectives could not decode this request: '" <> show e <> "'")
        , predicate: (unsafeStringify f)
        , object: ""
        , corrId
        , reactStateSetter
        , contextDescription: unsafeToForeign ""
        , rolDescription: Nothing
        , authoringRole: Nothing
        , onlyOnce: false
        }
    -- NOTE that this request will never lead to a response to the client.
    Left _ -> Request
      { request: Api.WrongRequest
      , subject: ("Perspectives could not decode this request: '" <> show e <> "'")
      , predicate: (unsafeStringify f)
      , object: ""
      , corrId: -1
      , reactStateSetter: Just $ unsafeToForeign (\_ -> pure unit :: Effect Unit)
      , contextDescription: unsafeToForeign ""
      , rolDescription: Nothing
      , authoringRole: Nothing
      , onlyOnce: false
      }

consumeRequest :: Consumer Request MonadPerspectives Unit
consumeRequest = forever do
  (Request request) <- await
  lift $ handleRequest request

handleRequest :: RequestRecord -> MonadPerspectives Unit
handleRequest request@{ corrId, reactStateSetter } = do
  state <- ask
  let
    logError e = errorOther (show (ApiErrorBoundary ((showRequestRecord request) <> ": " <> (show e))))
    onError e = do
      logError e
      sendResponse (Error corrId ("Request could not be handled, because: " <> (show e))) (mkApiEffect reactStateSetter)
    dispatch = catchError (dispatchOnRequest request) onError
    checkPublicStates = catchError detectPublicStateChanges onError
  readOnly <- liftEffect isReadOnly
  if readOnly then
    if not $ requestInducesTransaction request.request || elem request.request [ Api.RetryPendingTransaction, Api.DiscardPendingTransaction ] then dispatch
    -- MyContexts keeps track of what the user looks at; that is not a change of the user.
    else if request.request == Api.SetProperty && elem request.predicate [ isOnScreen, lastShownOnScreen, restart ] then
      sendResponse (Result corrId []) (mkApiEffect reactStateSetter)
    else sendResponse (Error corrId "This is a read-only copy: it cannot be changed") (mkApiEffect reactStateSetter)
  else if requestInducesTransaction request.request then
    -- Keep transaction-inducing requests FIFO without blocking the API consumer.
    liftAff $ void $ forkAff $ runMonadPerspectives
      (withTransactionPriority UserTransaction (dispatch *> checkPublicStates))
      state
  else do
    dispatch
    -- Loading public resources can induce a transaction; do not block later reads on it.
    publicRoles <- getPublicRolesJustLoaded
    if null publicRoles then pure unit
    else liftAff $ void $ forkAff $ runMonadPerspectives
      (withTransactionPriority BackgroundTransaction (catchError detectPublicStateChanges logError))
      state

requestInducesTransaction :: Api.RequestType -> Boolean
requestInducesTransaction = case _ of
  Api.RemoveRoleFromClipboard -> true
  Api.CreateContext -> true
  Api.CreateContext_ -> true
  Api.ImportTransaction -> true
  Api.ImportContexts -> true
  Api.RemoveRole -> true
  Api.RemoveContext -> true
  Api.DeleteRole -> true
  Api.CreateRole -> true
  Api.CreateRole_ -> true
  Api.Bind -> true
  Api.Bind_ -> true
  Api.FillWithProvidedType -> true
  Api.FillWithRequiredType -> true
  Api.RemoveBinding -> true
  Api.SetProperty -> true
  Api.SaveConversationBranch -> true
  Api.AddProperty -> true
  Api.DeleteProperty -> true
  Api.SaveFile -> true
  Api.Action -> true
  Api.ContextAction -> true
  Api.SetPreferredUserRoleType -> true
  Api.Save -> true
  Api.EvaluateRoleInstance -> true
  Api.RestoreContextForUser -> true
  _ -> false

dispatchOnRequest :: RequestRecord -> MonadPerspectives Unit
dispatchOnRequest r@{ request, subject, predicate, object, reactStateSetter, corrId, contextDescription, rolDescription, authoringRole: as, onlyOnce } = do
  -- The authoringRole is the System User by default.
  authoringRole <- case as of
    Nothing -> pure $ ENR $ EnumeratedRoleType sysUser
    Just x -> getRoleType x
  let
    dispatchBindInRole :: FillBindingMode -> MonadPerspectives Unit
    dispatchBindInRole mode = withLocalName predicate (ContextType object)
      \(qrolname :: RoleType) -> case qrolname of
        (CR ctype) -> sendResponse (Error corrId ("Cannot construct an instance of CalculatedRole '" <> unwrap ctype <> "'!")) setter
        (ENR eroltype) -> do
          let roleDescription = unsafePartial $ fromJust rolDescription
          RolSerialization { binding: mbnd } <- pure roleDescription
          case mbnd of
            Just bnd -> do
              contextInstanceId <- ContextInstance <$> (expandDefaultNamespaces subject)
              bindings <- contextInstanceId ##= (getRoleInstances qrolname >=> binding)
              if isJust $ elemIndex (RoleInstance bnd) bindings then sendResponse (Error corrId ("Cannot not bind the same role instance twice in the same role type")) setter
              else do
                let
                  roleWithoutBinding = case roleDescription of
                    RolSerialization rec -> RolSerialization (rec { binding = Nothing })
                mrole <- runMonadPerspectivesTransaction authoringRole $ createAndAddRoleInstance eroltype subject roleWithoutBinding
                case mrole of
                  Nothing -> sendResponse (Error corrId ("Could not create role instance of " <> show eroltype)) setter
                  Just rol -> do
                    void $ runMonadPerspectivesTransaction authoringRole do
                      void $ setBindingWithMode mode rol (RoleInstance bnd) Nothing
                    sendResponse (Result corrId [ (unwrap rol) ]) setter
            Nothing -> do
              mrole <- runMonadPerspectivesTransaction authoringRole $ createAndAddRoleInstance eroltype subject roleDescription
              case mrole of
                Nothing -> sendResponse (Error corrId ("Could not create role instance of " <> show eroltype)) setter
                Just rol -> sendResponse (Result corrId [ (unwrap rol) ]) setter

    dispatchBindToRole :: FillBindingMode -> MonadPerspectives Unit
    dispatchBindToRole mode = catchError
      do
        bindings <- (RoleInstance subject) ##= siblings >=> binding
        if isJust $ elemIndex (RoleInstance object) bindings then sendResponse (Result corrId [ "false" ]) setter
        else do
          void $ runMonadPerspectivesTransaction authoringRole do
            void $ setBindingWithMode mode (RoleInstance subject) (RoleInstance object) Nothing
          sendResponse (Result corrId [ "true" ]) setter
      (\e -> sendResponse (Error corrId (show e)) setter)
  case request of
    -- Given the context instance identifier and the qualified name of the RolType.
    -- Api.GetRolBinding -> do
    --   (f :: RoleGetter) <- (getRoleFunction predicate)
    --   registerSupportedEffect corrId setter (f >=> binding) (ContextInstance subject)
    -- Given the rolinstance;
    Api.GetBinding -> registerSupportedEffect corrId setter binding (RoleInstance subject) onlyOnce
    -- {request: "GetBindingType", subject: <EnumeratedRoleType>}
    -- Returns an array of {roleType, readableName} for each allowed filler type of the role.
    Api.GetBindingType -> catchError
      ( do
          roletype <- string2EnumeratedRoleType subject
          role <- getEnumeratedRole roletype
          mrestriction <- completeDeclaredFillerRestriction role
          case mrestriction of
            Nothing -> sendResponse (Result corrId []) setter
            Just restriction -> do
              let leaves = allLeavesInADT restriction
              namesAndTypes <- traverse
                ( \ric -> do
                    let rt = ENR (roleInContext2Role ric)
                    name <- displayNameOfRoleType rt
                    pure $ writeJSON { roleType: roletype2string rt, readableName: name }
                )
                leaves
              sendResponse (Result corrId namesAndTypes) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)

    -- {request: "GetRoleBinders", subject: <RoleInstance>, predicate: <EnumeratedRoleType>, object: Maybe <ContextType>}
    -- The empty string represents Nothing when used as object.
    -- subject is the Filler.
    -- predicate is the type of Filled.
    -- object is the context type of Filled.
    Api.GetRoleBinders -> (try $ getPerspectRol (RoleInstance subject)) >>=
      case _ of
        Left err -> do
          errorOther (show $ RolErrorBoundary "Api.GetRoleBinders" (show err))
          sendResponse (Error corrId (show $ RolErrorBoundary "Api.GetRoleBinders" (show err))) setter
        Right (PerspectRol { pspType: fillerType }) -> case object of
          "" -> (try $ getPerspectType (EnumeratedRoleType predicate)) >>=
            case _ of
              Left err -> do
                errorOther (show $ TypeErrorBoundary "Api.GetRoleBinders" (show err))
                sendResponse (Error corrId (show $ TypeErrorBoundary "Api.GetRoleBinders" (show err))) setter
              Right (EnumeratedRole { context: filledContextType }) -> do
                void $ retrieveDomeinFile (ModelUri $ unsafePartial typeUri2ModelUri_ (unwrap fillerType))
                registerSupportedEffect corrId setter (getFilledRoles filledContextType (EnumeratedRoleType predicate)) (RoleInstance subject) onlyOnce
          filledContextType -> (try $ getContext (ContextType filledContextType)) >>=
            case _ of
              Left err -> do
                errorOther (show $ ContextErrorBoundary "Api.GetRoleBinders" (show err))
                sendResponse (Error corrId (show $ ContextErrorBoundary "Api.GetRoleBinders" (show err))) setter
              Right _ -> do
                void $ retrieveDomeinFile (ModelUri $ unsafePartial typeUri2ModelUri_ (unwrap fillerType))
                registerSupportedEffect corrId setter (getFilledRoles (ContextType filledContextType) (EnumeratedRoleType predicate)) (RoleInstance subject) onlyOnce
    Api.GetRol -> do
      (f :: RoleGetter) <- (getRoleFunction predicate)
      registerSupportedEffect corrId setter f (ContextInstance subject) onlyOnce

    Api.GetUnqualifiedRol -> do
      mctype <- (ContextInstance subject) ##> contextType
      case mctype of
        Nothing -> sendResponse (Error corrId ("No contexttype found for '" <> subject <> "'")) setter
        (Just (ctype :: ContextType)) -> do
          rtypes <- runArrayT $ lookForUnqualifiedRoleType predicate ctype
          case head rtypes of
            Nothing -> sendResponse (Error corrId ("No roletype found for '" <> predicate <> "' on '" <> subject <> "'")) setter
            (Just (rtype :: RoleType)) -> do
              (f :: RoleGetter) <- (getRoleFunction (roletype2string rtype))
              registerSupportedEffect corrId setter f (ContextInstance subject) onlyOnce
    Api.GetRolContext -> do
      res <- (RoleInstance subject) ##= context
      sendResponse (Result corrId (unwrap <$> res)) setter
    Api.GetContextType -> do
      res <- (ContextInstance subject) ##= contextType
      sendResponse (Result corrId (unwrap <$> res)) setter
    Api.GetRolType -> do
      res <- (RoleInstance subject) ##= roleType
      sendResponse (Result corrId (unwrap <$> res)) setter
    Api.GetRoleKind -> do
      kind <- ((getEnumeratedRole $ EnumeratedRoleType subject) >>= pure <<< kindOfRole) <|> ((getCalculatedRole $ CalculatedRoleType subject) >>= pure <<< kindOfRole)
      sendResponse (Result corrId [ show kind ]) setter
    -- {request: "GetUnqualifiedRolType", subject: contextType, predicate: localRolName}
    Api.GetUnqualifiedRolType -> do
      rtypes <- runArrayT $ lookForUnqualifiedRoleType predicate (ContextType subject)
      case head rtypes of
        Nothing -> sendResponse (Error corrId ("No roletype found for '" <> predicate <> "' on '" <> subject <> "'")) setter
        (Just rtype) -> sendResponse (Result corrId [ roletype2string rtype ]) setter
    -- Api.GetUnqualifiedRolType -> do
    --   mctype <- (ContextInstance subject) ##> contextType
    --   case mctype of
    --     Nothing -> sendResponse (Error corrId ("No contexttype found for '" <> subject <> "'")) setter
    --     (Just (ctype :: ContextType)) -> do
    --       rtypes <- runArrayT $ lookForUnqualifiedRoleType predicate ctype
    --       case head rtypes of
    --         Nothing -> sendResponse (Error corrId ("No roletype found for '" <> predicate <> "' on '" <> subject <> "'")) setter
    --         (Just rtype) -> sendResponse (Result corrId [roletype2string rtype]) setter

    -- Looks up a property on the role instance and recursively on its binding.
    -- {request: "GetProperty", subject: rolID, predicate: propertyName, object: roleType}
    Api.GetProperty -> do
      (adt :: ADT EnumeratedRoleType) <- getRoleType object >>= rangeOfRoleCalculation
      result <- try (getDynamicPropertyGetter predicate adt)
      case result of
        Left e -> sendResponse (Error corrId ("No propertytype '" <> predicate <> "' found on roletype '" <> object <> "': " <> show e)) setter
        Right (f :: PropertyValueGetter) -> registerSupportedEffect corrId setter f (RoleInstance subject) onlyOnce

    -- Looks up a property on the role instance and recursively on its binding,
    -- given its local name.
    -- {request: "GetPropertyFromLocalName", subject: rolID, predicate: propertyName, object: roleType}
    Api.GetPropertyFromLocalName -> do
      (adt :: ADT EnumeratedRoleType) <- getRoleType object >>= rangeOfRoleCalculation
      result <- try (getDynamicPropertyGetterFromLocalName predicate adt)
      case result of
        Left e -> sendResponse (Error corrId ("No propertytype '" <> predicate <> "' found on roletype '" <> object <> "': " <> show e)) setter
        Right (f :: PropertyValueGetter) -> registerSupportedEffect corrId setter f (RoleInstance subject) onlyOnce

    -- For a Role and a View, return the properties in that View.
    -- If View equals "allProperties", return all properties of the Role.
    -- {request: "GetViewProperties", subject: RoleType, predicate: unqualifiedViewName}
    -- Note that RoleType actually is the qualified name of either an EnumeratedRoleType or a CalculatedRoleType,
    -- not the Newtype.
    Api.GetViewProperties ->
      if (predicate == "allProperties") then do
        props <- runArrayT $ propertiesOfRole subject
        sendResponse (Result corrId (propertytype2string <$> props)) setter
      else do
        views <- getRoleType subject >>= runArrayT <<< lookForUnqualifiedViewType predicate
        case head views of
          Nothing -> sendResponse (Error corrId ("View '" <> predicate <> "' is not available for role '" <> subject <> "'.")) setter
          -- NOTE: we arbitrarily take the first matching View.
          (Just (v :: ViewType)) -> do
            (props :: Array PropertyType) <- ((getPerspectType v) :: MP View) >>= pure <<< propertyReferences
            sendResponse (Result corrId (propertytype2string <$> props)) setter
    -- E.g. send in an External Role instance, get back the type of role the current user plays in the context. Returns the role type with local name "Guest" if the user has no role.
    -- If the role is a contextrole, we treat it as if we got its binding.
    Api.GetMeForContext -> do
      roleKind <- roleType_ (RoleInstance subject) >>= getEnumeratedRole >>= pure <<< kindOfRole
      case roleKind of
        ContextRole -> registerSupportedEffect corrId setter (map toRoleType_ <<< (binding >=> context >=> getMyType)) (RoleInstance subject) onlyOnce
        _ -> registerSupportedEffect corrId setter (map toRoleType_ <<< (context >=> getMyType)) (RoleInstance subject) onlyOnce
    -- E.g. send in an External Role instance, get back the role instance in the context ultimately filled by the PerspectivesUser
    -- that represents the current user.
    -- If the role is a contextrole, we treat it as if we got its binding.
    Api.GetMeInContext -> do
      roleKind <- roleType_ (RoleInstance subject) >>= getEnumeratedRole >>= pure <<< kindOfRole
      case roleKind of
        ContextRole -> registerSupportedEffect corrId setter ((binding >=> context >=> getMe)) (RoleInstance subject) onlyOnce
        _ -> registerSupportedEffect corrId setter ((context >=> getMe)) (RoleInstance subject) onlyOnce
    Api.IsMe -> registerSupportedEffect corrId setter
      ( \rid -> ArrayT do
          b <- lift $ isMe rid
          pure [ Value $ show b ]
      )
      (RoleInstance subject)
      onlyOnce
    Api.GetFileShareCredentials -> do
      me <- getUserIdentifier
      registerSupportedEffect
        corrId
        setter
        ( \_ -> ArrayT $ lift do
            -- Ensure model://perspectives.domains#SharedFileServices is available.
            void $ retrieveDomeinFile (ModelUri sharedFileServices)
            -- Get the indexed context sfs:MySharedFileServices
            -- Then get the role ActualSharedFileServer
            -- Finally return the property FileShareCredentials
            mservices <- lookupIndexedContext mySharedFileServices
            case mservices of
              Nothing -> pure []
              Just services -> services ##= (getRoleInstances (CR $ CalculatedRoleType actualSharedFileServer) >=> getPropertyValues (CP $ CalculatedPropertyType fileShareCredentials))
        )
        -- Notice that the argument plays no role in the computation, but it has to be provided.
        (RoleInstance me)
        onlyOnce
    -- `subject` is a role instance. Returns all RoleTypes that sys:Me
    -- ultimately fills an instance of in the corresponding context instance.
    -- Filter out role types that do not produce a screen (i.e., no perspectives for the user role in this context).
    Api.GetAllMyRoleTypes -> do
      contextInstance <- (RoleInstance subject) ##>> context
      allUserRoleTypes <- contextInstance ##= getAllMyRoleTypes
      filteredUserRoleTypes <- foldM
        ( \acc rt -> do
            ps <- perspectivesOfRoleType rt
            case head ps of
              Nothing -> pure acc
              Just _ -> pure (acc <> [ rt ])
        )
        []
        allUserRoleTypes
      -- Add translations for the filtered list only
      result <- fromFoldable <$> for filteredUserRoleTypes \roleType -> do
        translation <- translateType roleType
        pure $ Tuple (roletype2string roleType) translation
      sendResponse (Result corrId [ (writeJSON result) ]) setter
    -- { request: "GetLocalRoleSpecialisation", subject: contextInstance, predicate: localAspectName}
    Api.GetLocalRoleSpecialisation -> registerSupportedEffect corrId setter (contextType >=> (liftToInstanceLevel $ localRoleSpecialisation predicate)) (ContextInstance subject) onlyOnce
    -- {request: "matchContextName", subject: name}
    Api.MatchContextName -> do
      mysystem <- getMySystem
      registerSupportedEffect corrId setter (matchIndexedContextNames subject) (ContextInstance mysystem) onlyOnce
    Api.GetChatParticipants -> registerSupportedEffect
      corrId
      setter
      ( \(chatRoleInstance :: RoleInstance) -> ArrayT do
          chatRoleType <- lift $ roleType_ chatRoleInstance
          chatContextInstance <- runArrayT $ context chatRoleInstance
          -- We now need the type of the context that the chat role instance is in; not its lexical context type!
          contextType <- lift $ contextType_ (unsafePartial $ fromJust $ head chatContextInstance)
          userRoleTypes <- lift $ contextType ###= (unsafePartial rolesWithPerspectiveOnRoleAndProperty (ENR chatRoleType) (ENP $ EnumeratedPropertyType predicate))
          userRoles <- foldM
            ( \cumulator userRoleType -> do
                is <- runArrayT (getRoleInstances userRoleType (unsafePartial fromJust $ head chatContextInstance))
                pure (cumulator <> is)
            )
            []
            userRoleTypes
          -- {roleInstance, firstname, lastname, avatar [OPTIONAL]}
          for userRoles \roleInstance -> do
            firstname <- head <$> (runArrayT $ getPropertyFromTelescope (EnumeratedPropertyType identifiableFirstName) roleInstance)
            lastname <- head <$> (runArrayT $ getPropertyFromTelescope (EnumeratedPropertyType identifiableLastName) roleInstance)
            pure $ ChatParticipant (writeJSON ({ firstname, lastname, roleInstance, avatar: Nothing } :: ChatParticipantFields))
      )
      (RoleInstance subject)
      onlyOnce
    Api.GetCouchdbUrl -> do
      url <- gets \s -> maybe "" identity s.couchdbUrl
      sendResponse (Result corrId [ url ]) setter
    -- {object: Role Instance}
    Api.GetRoleName -> registerSupportedEffect
      corrId
      setter
      (roleType >=> lift <<< lift <<< translateType >=> pure <<< Value)
      (RoleInstance object)
      onlyOnce
    Api.GetSystemIdentifier -> do
      sysId <- getSystemIdentifier
      sendResponse (Result corrId [ sysId ]) setter
    Api.GetPerspectivesUser -> do
      PerspectivesUser id <- getPerspectivesUser
      sendResponse (Result corrId [ id ]) setter
    -- Pending incoming transactions (docsources/delta-ordering.md §10.7).
    -- One JSON summary per pending transaction, oldest first.
    Api.GetPendingTransactions -> do
      summaries <- pendingTransactionSummaries
      sendResponse (Result corrId (map writeJSON summaries)) setter
    -- {subject: the id of a pending transaction}. Responds with "true", or "false" if there is no such record.
    -- The retry itself runs in a drain, outside any transaction.
    Api.RetryPendingTransaction -> do
      restarted <- restartPendingTransactionById subject
      sendResponse (Result corrId [ show restarted ]) setter
      when restarted do
        state <- ask
        liftAff $ void $ forkAff $ runMonadPerspectives (drainPendingTransactions AfterIncoming) state
    -- {subject: the id of a pending transaction}. The user accepts the loss of the transaction.
    Api.DiscardPendingTransaction -> do
      discardPendingTransactionById subject
      sendResponse (Result corrId [ "true" ]) setter
    Api.GetPublicUrl -> do
      mrepoUrl <- getPublicUrl (ContextInstance subject)
      case mrepoUrl of
        Nothing -> sendResponse (Result corrId []) setter
        Just repoUrl -> do
          schemeLess <- guid subject
          sendResponse (Result corrId [ (createPublicIdentifier repoUrl schemeLess) ]) setter
    -- { request: "GetPerspectives", subject: roleType, object: contextInstance }
    Api.GetPerspectives -> do
      userRoleType <- getRoleType subject
      subjectGetter <- getRoleFunction subject
      muserRoleInstance <- (ContextInstance object) ##> subjectGetter
      case muserRoleInstance of
        Nothing -> sendResponse (Error corrId ("There is no user role instance for role type '" <> subject <> "' in context instance '" <> object <> "'!")) setter
        Just userRoleInstance -> registerSupportedEffect
          corrId
          setter
          (perspectivesForContextAndUser userRoleInstance userRoleType)
          (ContextInstance object)
          onlyOnce

    -- { request: "GetPerspective", subject: PerspectiveObjectRoleType OPTIONAL, predicate: RoleInstanceOfContext }
    Api.GetPerspective -> do
      contextInstance <- (RoleInstance predicate) ##>> context
      (objectRoleType :: RoleType) <-
        if subject == ""
        -- No explicit type given for the perspective object; assume that the predicate has the instance of the role that we want a perspective on.
        then ENR <$> ((RoleInstance predicate) ##>> roleType)
        -- Type has been given in subject. 
        else string2RoleType subject
      (muserRoleType :: Maybe RoleType) <- contextInstance ##> getMyType
      case muserRoleType of
        Nothing -> do
          sendResponse (Error corrId ("Cannot find your role in the context " <> show contextInstance)) setter
        Just userRoleType -> do
          muserRoleInstance <- contextInstance ##> getRoleInstances userRoleType
          case muserRoleInstance of
            Nothing -> sendResponse (Error corrId ("There is no user role instance for role type '" <> subject <> "' in context instance '" <> object <> "'!")) setter
            Just userRoleInstance -> registerSupportedEffect
              corrId
              setter
              (perspectiveForContextAndUser userRoleInstance userRoleType objectRoleType)
              contextInstance
              onlyOnce

    -- { request: "GetPerspectiveForUser", subject: PerspectiveObjectRoleType OPTIONAL, predicate: RoleInstanceOfContext, object: UserRoleType }
    Api.GetPerspectiveForUser -> do
      contextInstance <- (RoleInstance predicate) ##>> context
      (objectRoleType :: RoleType) <-
        if subject == ""
        -- No explicit type given for the perspective object; assume that the predicate has the instance of the role that we want a perspective on.
        then ENR <$> ((RoleInstance predicate) ##>> roleType)
        -- Type has been given in subject. 
        else string2RoleType subject
      userRoleType <- string2RoleType object
      muserRoleInstance <- contextInstance ##> getRoleInstances userRoleType
      case muserRoleInstance of
        Nothing -> do
          contextType <- contextType_ contextInstance
          sendResponse (Error corrId ("There is no user role instance of role type '" <> object <> "' with a perspective on '" <> roletype2string objectRoleType <> "' in instance '" <> show contextInstance <> "'(" <> show contextType <> ")!")) setter
        Just userRoleInstance -> registerSupportedEffect
          corrId
          setter
          (perspectiveForContextAndUser userRoleInstance userRoleType objectRoleType)
          contextInstance
          onlyOnce

    -- { request: "GetHelpConversation", subject: ContextInstance,
    --   predicate: AudienceRoleType, object: optional TargetRoleType,
    --   contextDescription: { perspectiveId: optional stable Perspective.id } }
    Api.GetHelpConversation -> do
      audienceRoleType <- string2RoleType predicate
      targetRoleType <- if object == "" then pure Nothing else Just <$> string2RoleType object
      case read contextDescription of
        Left err -> sendResponse (Error corrId $ "Incorrectly formed GetHelpConversation contextDescription: " <> show err) setter
        Right ({ perspectiveId } :: { perspectiveId :: Maybe String }) -> do
          ContextType stableContextType <- contextType_ (ContextInstance subject)
          conversation <- getHelpConversation stableContextType audienceRoleType targetRoleType perspectiveId
          sendResponse
            ( Result corrId $ case conversation of
                Nothing -> []
                Just body -> [ body ]
            )
            setter

    -- { request: "GetScreen", subject: UserRoleType, predicate: ContextType, object: ContextInstance }
    Api.GetConversationBranch -> do
      branch <- getConversationBranch subject predicate
      sendResponse
        ( Result corrId $ case branch of
            Nothing -> []
            Just value -> [ writeJSON value ]
        )
        setter

    -- { request: "GetScreen", subject: UserRoleType, predicate: ContextType, object: ContextInstance }
    Api.GetScreen -> do
      userRoleType <- getRoleType subject
      subjectGetter <- getRoleFunction subject
      muserRoleInstance <- (ContextInstance object) ##> subjectGetter
      case muserRoleInstance of
        Nothing -> sendResponse (Error corrId ("There is no user role instance for role type '" <> subject <> "' in context instance '" <> object <> "'!")) setter
        Just userRoleInstance -> registerSupportedEffect
          corrId
          setter
          (screenForContextAndUser userRoleInstance userRoleType (ContextType predicate))
          (ContextInstance object)
          onlyOnce
    -- { request: "GetTableForm", subject: UserRoleType, predicate: ContextInstance, object: RoleType }
    Api.GetTableForm -> do
      userRoleType <- getRoleType subject
      objectRoleType <- getRoleType object
      subjectGetter <- getRoleFunction subject
      contextType <- contextType_ (ContextInstance predicate)
      muserRoleInstance <- (ContextInstance predicate) ##> subjectGetter
      case muserRoleInstance of
        Nothing -> sendResponse (Error corrId ("There is no user role instance for role type '" <> subject <> "' in context instance '" <> predicate <> "'!")) setter
        Just userRoleInstance -> registerSupportedEffect
          corrId
          setter
          (serialisedTableFormForContextAndUser userRoleInstance userRoleType contextType objectRoleType)
          (ContextInstance predicate)
          onlyOnce
    -- { request: GetContextActions
    -- , subject: RoleType // the user role type
    -- , object: ContextInstance
    -- }
    Api.GetContextActions -> do
      userRoleType <- getRoleType subject
      subjectGetter <- getRoleFunction subject
      muserRoleInstance <- (ContextInstance object) ##> subjectGetter
      case muserRoleInstance of
        Nothing -> sendResponse (Error corrId ("There is no user role instance for role type '" <> subject <> "' in context instance '" <> object <> "'!")) setter
        -- The computation of actions depends on subject- and context state, but the client will always send a new request.
        Just userRoleInstance -> do
          res <- (ContextInstance object) ##= getContextActions userRoleType userRoleInstance
          sendResponse (Result corrId (writeJSON <$> res)) setter

    Api.GetSettings -> do
      sysId <- getMySystem
      registerSupportedEffect
        corrId
        setter
        ( \system -> ArrayT do
            theSettings <- runArrayT $ getRoleInstances (CR $ CalculatedRoleType allSettings) system
            catMaybes <$>
              ( for theSettings \setting -> do
                  typeOfSetting <- lift $ roleType_ setting
                  -- Safely assume that the context of the setting will not change.
                  contextOfSetting <- lift (setting ##>> context)
                  -- This is not entirely correct as the user role might change. 
                  (muserRoleType :: Maybe RoleType) <- lift (contextOfSetting ##> getMyType)
                  case muserRoleType of
                    Nothing -> pure Nothing
                    Just userRoleType -> do
                      -- Given a user role type, the user role instance will not change. No need to register a dependency.
                      muserRoleInstance <- lift (contextOfSetting ##> getRoleInstances userRoleType)
                      case muserRoleInstance of
                        Nothing -> pure Nothing
                        Just userRoleInstance -> head <$> (runArrayT $ (settingsPerspective userRoleInstance userRoleType (ENR typeOfSetting) contextOfSetting))
              )
        )
        (ContextInstance sysId)
        onlyOnce

    Api.GetWiderContexts -> do
      registerSupportedEffect corrId setter
        ( \erole -> do
            system <- lift $ lift getMySystem
            widerContextExternalRole <- ((getAllFilledRoles) >=> context >=> externalRole) erole
            guard ((widerContextExternalRole /= RoleInstance (buitenRol system)) && (widerContextExternalRole /= erole))
            widerContextRoleType <- roleType widerContextExternalRole
            widerContextType <- contextType (ContextInstance $ deconstructBuitenRol $ unwrap widerContextExternalRole)
            readableName <- lift $ getReadableName widerContextRoleType widerContextExternalRole
            pure $ Value $ writeJSON { externalRole: widerContextExternalRole, readableName, contextType: widerContextType }
        )
        (RoleInstance subject)
        onlyOnce

    Api.GetInspectableContext ->
      registerSupportedEffect corrId setter
        ( \contextInstance -> do
            inspectable <- lift $ lift (getPerspectContext contextInstance >>= makeInspectableContext)
            pure $ Value $ writeJSON inspectable
        )
        (ContextInstance subject)
        onlyOnce

    Api.GetInspectableRole ->
      registerSupportedEffect corrId setter
        ( \roleInstance -> do
            inspectable <- lift $ lift (getPerspectRol roleInstance >>= makeInspectableRole)
            pure $ Value $ writeJSON inspectable
        )
        (RoleInstance subject)
        onlyOnce

    -- { request: "Lsp", subject: <JSON-RPC message> }
    -- The PDR doubles as Language Server for ARC. Analysis may take a while, so it does not block the API consumer.
    Api.Lsp -> do
      state <- ask
      liftAff $ void $ forkAff $ runMonadPerspectives
        ( catchError
            (handleLspMessage subject >>= \messages -> sendResponse (Result corrId messages) setter)
            (\e -> sendResponse (Error corrId ("LSP message could not be handled: " <> show e)) setter)
        )
        state

    -- { request: "GetModelContextGraph", subject: ContextType }
    Api.GetModelContextGraph -> do
      graphJson <- constructModelGraph (ContextType subject)
      sendResponse (Result corrId [ graphJson ]) setter

    Api.GetContextSearchModels -> do
      options <- getContextSearchModels
      sendResponse (Result corrId [ writeJSON options ]) setter

    Api.GetContextSearchTypes -> do
      options <- getContextSearchTypes subject
      sendResponse (Result corrId [ writeJSON options ]) setter

    Api.GetContextSearchInstances -> do
      options <- getContextSearchInstances (ContextType subject)
      sendResponse (Result corrId [ writeJSON options ]) setter

    Api.SubscribeSelectedRoleFromClipboard -> do
      -- Get the SelectedClipboardItem.
      -- Then get its ClipboardData and return that.
      mysystem <- getMySystem
      registerSupportedEffect
        corrId
        setter
        ((getRoleInstances (CR $ CalculatedRoleType selectedClipboardItem)) >=> getPropertyValues (ENP $ EnumeratedPropertyType itemOnClipboardClipboardData))
        (ContextInstance mysystem)
        onlyOnce

    Api.RemoveRoleFromClipboard -> do
      mysystem <- getMySystem
      mrole <- (ContextInstance mysystem) ##> filter
        (getRoleInstances (ENR $ EnumeratedRoleType itemsOnClipboard))
        (binding >=> \rid -> pure (rid == RoleInstance subject))
      case mrole of
        Nothing -> sendResponse (Error corrId ("Role not found on clipboard")) setter
        Just role -> do
          void $ runMonadPerspectivesTransaction (ENR $ EnumeratedRoleType wwwUser) $ scheduleRoleRemoval synchronise role
          sendResponse (Result corrId []) setter

    -- { request: "CreateContext"
    -- , subject: contextinstance                       the context instance to add a role instance to.
    -- , predicate: roleType                            the qualified identifier of the role type to create.
    -- , contextDescription: contextDescription
    -- , authoringRole: myroletype },
    --
    -- roleType may be a local name.
    -- The context type given in object must be described in a locally installed model.
    Api.CreateContext -> do
      qrolname <- getRoleType predicate
      case qrolname of
        -- If a CalculatedRole AND a Database Query Role, do not create a role instance.
        (CR _) -> do
          isDBQ <- isDatabaseQueryRole qrolname
          if isDBQ then withNewContext authoringRole (Just qrolname)
            \(ContextInstance id) -> lift $ sendResponse (Result corrId [ buitenRol id ]) setter
          else sendResponse (Error corrId (predicate <> " is Calculated but not a Database Query Role!")) setter
        (ENR eroltype) -> withNewContext authoringRole (Just qrolname)
          \(ContextInstance id) -> do
            -- now bind it in a new instance of the roletype in the given context.
            -- Notice that createAndAddRoleInstance adds the model describing the eroltype if necessary.
            mcontextRole <- createAndAddRoleInstance eroltype subject
              ( RolSerialization
                  { id: Nothing
                  , properties: PropertySerialization empty
                  , binding: Just $ buitenRol id
                  }
              )
            case mcontextRole of
              Nothing -> lift $ sendResponse (Error corrId ("Could not create context role instance of " <> show eroltype)) setter
              Just contextRole -> lift $ sendResponse (Result corrId [ buitenRol id, unwrap contextRole ]) setter
    -- {request: "CreateContext_", subject: roleInstance, contextDescription: contextDescription, authoringRole: myroletype}
    Api.CreateContext_ -> do
      rtype <- roleType_ (RoleInstance subject)
      withNewContext authoringRole (Just $ ENR rtype)
        \(ContextInstance id) -> do
          -- now bind it in the role instance.
          void $ setFirstBinding (RoleInstance subject) (RoleInstance $ buitenRol id) Nothing
          lift $ sendResponse (Result corrId [ buitenRol id ]) setter
    Api.ImportTransaction -> case read contextDescription of
      (Left e :: Either (NonEmptyList ForeignError) TransactionForPeer) -> sendResponse (Error corrId (show e)) setter
      (Right tfp@(TransactionForPeer _)) -> do
        ( runMonadPerspectivesTransaction'
            false
            (ENR $ EnumeratedRoleType sysUser)
            (executeTransaction tfp)
        )
        sendResponse (Result corrId []) setter
    -- TODO/NOTE that we cannot provide a context role type that will bind these contexts.
    -- This can only be correct if the contexts have the aspect RootContext.
    -- TODO/NOTE the context type must be fully qualified with a model URN.
    Api.ImportContexts -> case read contextDescription of
      (Left e :: Either (NonEmptyList ForeignError) ContextsSerialisation) -> sendResponse (Error corrId (show e)) setter
      (Right (ContextsSerialisation ctxts) :: Either (NonEmptyList ForeignError) ContextsSerialisation) -> void $
        runMonadPerspectivesTransaction' false authoringRole do
          result <- runExceptT $ traverse
            ( \ctxt@(ContextSerialization { ctype }) -> do
                void $ lift $ lift $ retrieveDomeinFile (ModelUri $ unsafePartial typeUri2ModelUri_ ctype)
                constructContext Nothing ctxt
            )
            ctxts
          case result of
            Left e -> lift $ sendResponse (Error corrId (show e)) setter
            Right ids -> lift $ sendResponse (Result corrId (unwrap <$> ids)) setter
    -- {request: "RemoveRol", subject: rolID[], predicate: rolName, object: contextType, authoringRole: myroletype}
    -- The context type given in object must be described in a locally installed model.
    -- the predicate is the type of the role to be removed. It is the 'authorizedRole'
    Api.RemoveRole -> do
      mrids :: Maybe (Array RoleInstance) <- pure $ readJSON_ subject
      case mrids of
        Nothing -> sendResponse (Error corrId "Invalid role IDs") setter
        Just rids -> do
          if (isExternalRole predicate) then do
            (qrolname :: RoleType) <- string2RoleType predicate
            case qrolname of
              cr@(CR ctype) -> do
                isDBQ <- isDatabaseQueryRole cr
                if isDBQ then void $ runMonadPerspectivesTransaction authoringRole (for_ rids \rid -> removeContextIfUnbound rid (Just cr))
                else sendResponse (Error corrId ("Cannot remove an external role from non-database query role " <> (unwrap ctype))) setter
              (ENR rtype) -> sendResponse (Error corrId ("Cannot remove an external role from enumerated role " <> (unwrap rtype) <> " - use unbind instead!")) setter
          -- Removing just an external role (e.g. an instance of a calculated context role) would leave a dangling context.
          else if any (isExternalRole <<< unwrap) rids then sendResponse (Error corrId ("Cannot remove an external role as an instance of " <> predicate <> "; remove its context instead.")) setter
          else do
            void $ runMonadPerspectivesTransaction authoringRole (for_ rids \rid -> scheduleRoleRemoval synchronise rid)
            sendResponse (Result corrId []) setter
    -- {request: "RemoveContext", subject: rolID, predicate: rolName, authoringRole: myroletype}
    -- The context type given in object must be described in a locally installed model.
    -- The RoleType (given in the predicate) must be of kind ContextRole. It may be an unqualified name.
    Api.RemoveContext -> do
      (autorizedRole :: RoleType) <- string2RoleType predicate
      kind <- roleKindOfRoleType autorizedRole
      if kind == ContextRole then do
        void $ runMonadPerspectivesTransaction authoringRole
          -- A calculated context role may yield external roles; the roles they fill (if any) just lose their filler.
          if isExternalRole subject then scheduleContextRemoval (Just autorizedRole) [] (ContextInstance $ deconstructBuitenRol subject)
          else do
            mcontextToBeRemoved <- lift ((RoleInstance subject) ##> binding >=> context)
            case mcontextToBeRemoved of
              Nothing -> void $ scheduleRoleRemoval synchronise (RoleInstance subject)
              Just contextToBeRemoved -> do
                users <- scheduleRoleRemoval synchronise (RoleInstance subject)
                scheduleContextRemoval (Just autorizedRole) users contextToBeRemoved

        sendResponse (Result corrId []) setter
      else sendResponse (Error corrId ("Cannot remove a context from a non-context role kind: " <> show autorizedRole)) setter
    Api.DeleteRole -> do
      -- TODO. Hanteer het geval dat subject een DBQ role is. Of misschien veiliger om er DeleteAllInstances van te maken?
      void $ runMonadPerspectivesTransaction authoringRole $ removeAllRoleInstances (EnumeratedRoleType subject) (ContextInstance object)
      sendResponse (Result corrId []) setter
    -- subject :: ContextInstance, predicate :: EnumeratedRoleType
    Api.CreateRole -> do
      if isTypeUri predicate then do
        -- Notice that createAndAddRoleInstance adds the model describing the eroltype if necessary.
        mrolInst <- runMonadPerspectivesTransaction authoringRole $ createAndAddRoleInstance
          (EnumeratedRoleType predicate)
          subject
          (RolSerialization { id: Nothing, properties: PropertySerialization empty, binding: Nothing })
        case mrolInst of
          Nothing -> sendResponse (Error corrId ("Could not create a role instance for: " <> predicate <> " in " <> subject <> " because this functional role already has an instance")) setter
          Just rolInst -> sendResponse (Result corrId [ (unwrap rolInst) ]) setter
      else sendResponse (Error corrId ("Could not create a role instance for: " <> predicate <> " in " <> subject)) setter

    -- {request: "CreateRole_", subject: contextinstance, predicate: roleType, object: contextType, rolDescription: rolDescription, authoringRole: myroletype },
    Api.CreateRole_ -> dispatchOnRequest (r { request = Api.Bind })

    -- {request: "Bind", subject: contextinstance, predicate: roleType, object: contextType, rolDescription: rolDescription, authoringRole: myroletype },
    -- Provide the binding in the rolDescription!
    -- roleType may be a local name.
    -- The context type given in object must be described in a locally installed model.
    Api.Bind -> dispatchBindInRole FillWithRequiredType
    -- {request: "Bind_", subject: binder, object: binding, authoringRole: myroletype},
    Api.Bind_ -> dispatchBindToRole FillWithRequiredType
    Api.FillWithProvidedType -> if isJust rolDescription then dispatchBindInRole FillWithProvidedType else dispatchBindToRole FillWithProvidedType
    Api.FillWithRequiredType -> if isJust rolDescription then dispatchBindInRole FillWithRequiredType else dispatchBindToRole FillWithRequiredType
    -- {request: "RemoveBinding", subject: rolID}
    Api.RemoveBinding -> catchError
      do
        -- Remove the binding from subject. We don't know whether that binding will be removed itself, hence bindingRemoved=false.
        void $ runMonadPerspectivesTransaction authoringRole $ removeBinding (RoleInstance subject)
        sendResponse (Result corrId []) setter
      (\e -> sendResponse (Error corrId (show e)) setter)

    Api.GetSelectedRoleFromClipboard -> do
      -- Get the SelectedClipboardItem.
      -- Then get its ClipboardData and return that.
      mysystem <- getMySystem
      (try ((ContextInstance mysystem) ##= ((getRoleInstances (CR $ CalculatedRoleType selectedClipboardItem)) >=> getPropertyValues (ENP $ EnumeratedPropertyType itemOnClipboardClipboardData)))) >>=
        case _ of
          Left e -> do
            errorOther (show $ RolErrorBoundary "Api.GetSelectedRoleFromClipboard" (show e))
            sendResponse (Error corrId (show $ RolErrorBoundary "Api.GetSelectedRoleFromClipboard" (show e))) setter
          Right item -> sendResponse (Result corrId (unwrap <$> item)) setter

    -- Check whether the role type in predicate allows RolID as binding.
    -- The context type given in object must be described in a locally installed model.
    -- {request: "CheckBinding", predicate: localRolName, object: rolInstance}
    Api.CheckBinding -> do
      typeOfRoleToBindTo <- string2EnumeratedRoleType predicate
      (try $ getPerspectRol (RoleInstance object)) >>=
        case _ of
          Left err -> do
            errorOther (show $ RolErrorBoundary "Api.CheckBinding" (show err))
            sendResponse (Error corrId (show $ RolErrorBoundary "Api.CheckBinding" (show err))) setter
          Right (PerspectRol { pspType }) -> do
            void $ retrieveDomeinFile (ModelUri $ unsafePartial typeUri2ModelUri_ (unwrap pspType))
            ok <- checkBinding typeOfRoleToBindTo (RoleInstance object)
            sendResponse (Result corrId [ (show ok) ]) setter
    Api.GetMostGeneralAllowedBindingType -> catchError
      ( do
          filledType <- string2EnumeratedRoleType predicate
          validatePublicFiller filledType (RoleInstance object)
          mfiller <- findExactFiller filledType (RoleInstance object)
          case mfiller of
            Nothing -> sendResponse (Result corrId []) setter
            Just roleInstance -> do
              fillerType <- roleType_ roleInstance
              readableName <- translateType fillerType
              sendResponse (Result corrId [ writeJSON { roleType: roletype2string (ENR fillerType), readableName, roleInstance } ]) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    Api.SetProperty -> catchError
      ( do
          void $ runMonadPerspectivesTransaction authoringRole (setProperty [ (RoleInstance subject) ] (EnumeratedPropertyType predicate) Nothing [ (Value object) ])
          sendResponse (Result corrId []) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    Api.SaveConversationBranch -> catchError
      ( case read contextDescription of
          Left err -> sendResponse (Error corrId $ "Incorrectly formed SaveConversationBranch contextDescription: " <> show err) setter
          Right ({ contextTypePropertyType, conversationIdentifierPropertyType, conversationTextPropertyType } :: { contextTypePropertyType :: String, conversationIdentifierPropertyType :: String, conversationTextPropertyType :: String }) -> do
            void $ runMonadPerspectivesTransaction authoringRole
              ( mergeConversationBranchLocally
                  (EnumeratedPropertyType contextTypePropertyType)
                  (EnumeratedPropertyType conversationIdentifierPropertyType)
                  (EnumeratedPropertyType conversationTextPropertyType)
                  (RoleInstance subject)
              )
            sendResponse (Result corrId []) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    Api.AddProperty -> catchError
      ( do
          void $ runMonadPerspectivesTransaction authoringRole (addProperty [ (RoleInstance subject) ] (EnumeratedPropertyType predicate) [ (Tuple (Value object) Nothing) ])
          sendResponse (Result corrId []) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    -- {request: "DeleteProperty", subject: rolID, predicate: propertyName, authoringRole: myroletype}
    Api.DeleteProperty -> catchError
      ( do
          void $ runMonadPerspectivesTransaction authoringRole (deleteProperty [ (RoleInstance subject) ] (EnumeratedPropertyType predicate) Nothing)
          sendResponse (Result corrId []) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    -- { request: "SaveFile"
    -- , subject: PerspectivesFile serialised (may be without database)
    -- , contextDescription: buf
    -- , authoringRole: myroletype
    -- , onlyOnce: true}
    Api.SaveFile -> catchError
      ( case parsePerspectivesFile subject of
          Left errs -> sendResponse (Error corrId ("Could not parse PerspectivesFile: " <> subject <> ".")) setter
          Right { roleFileName, propertyType, mimeType, fileName } -> do
            newVal <- runMonadPerspectivesTransaction authoringRole
              ( do
                  result <- saveFile (RoleInstance roleFileName) propertyType contextDescription mimeType (Just fileName)
                  setProperty [ RoleInstance roleFileName ] propertyType Nothing [ Value result ]
                  pure result
              )
            sendResponse (Result corrId [ newVal ]) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    Api.GetFile -> catchError
      ( do
          mrid <- getPropertyBearingRoleInstance (EnumeratedPropertyType predicate) (RoleInstance subject)
          RoleProp rid replacementProperty <- case mrid of
            -- Notice that we now assume the property is indeed represented on instances of this type.
            -- This may go wrong when we actually have no property value yet but it should NOT be represented on the given instance.
            Nothing -> pure $ RoleProp (RoleInstance subject) (EnumeratedPropertyType predicate)
            Just x -> pure x
          { database, documentName } <- resourceIdentifier2DocLocator (unwrap rid)
          -- Cross-role legacy uploads may be stored on the requested role; retain their
          -- existing lookup until those attachments can be migrated unambiguously.
          let attachmentProperty = if rid == RoleInstance subject then unwrap replacementProperty else predicate
          ma <- getAttachment database documentName (typeUri2couchdbFilename attachmentProperty)
          case ma of
            Nothing -> sendResponse (Error corrId ("No file found for property " <> predicate <> ".")) setter
            -- NOTE that we force the Foreign value through the api. This MUST be handled correctly in the proxy!
            Just a -> do
              -- We need the property value because it may contain a user-specified name for the file to download.
              mv <- rid ##> getProperty replacementProperty
              case mv of
                Nothing -> sendResponse (Error corrId ("No file information found for property " <> predicate <> ".")) setter
                Just (Value v) -> case parsePerspectivesFile v of
                  Left e -> sendResponse (Error corrId (show (PerspectivesFileFormatError v (show e)))) setter
                  Right rec -> do
                    file <- liftEffect $ toFile rec.fileName rec.mimeType a
                    -- Notice that we force the foreign value to comply to String. 
                    -- The proxy will handle it!
                    sendResponse (Result corrId [ unsafeCoerce file ]) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)
    -- { request: Action
    -- , predicate: <object of perspective role instance>
    -- , object: <context instance>
    -- , contextDescription:
    --   { perspectiveId:
    --   , actionName:
    --   }
    -- ...}
    Api.Action -> catchError
      ( case read contextDescription of
          Left err -> sendResponse (Error corrId ("Incorrectly formed description of Action on applying an action in context instance '" <> object <> "' and object role instance '" <> predicate <> "'. Errors: " <> show err)) setter
          Right ({ perspectiveId, actionName } :: { perspectiveId :: String, actionName :: String }) -> do
            void $ runMonadPerspectivesTransaction authoringRole
              (runAction authoringRole perspectiveId actionName object predicate)
            sendResponse (Result corrId []) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)

    -- { request: Action
    -- , subject: RoleType // the user role type
    -- , predicate: String // action identifier
    -- , object: ContextInstance // the context identifier.
    -- }
    Api.ContextAction -> catchError
      ( do
          userRoleType <- getRoleType subject
          void $ runMonadPerspectivesTransaction userRoleType
            (runContextAction subject predicate object)
          sendResponse (Result corrId []) setter
      )
      (\e -> sendResponse (Error corrId (show e)) setter)

    -- `subject` is a role, object is a role type identifier (either
    -- enumerated or calculated).
    Api.SetPreferredUserRoleType -> catchError
      ( do
          mroleType <- (RoleInstance subject) ##> (context >=> contextType >=> (liftToInstanceLevel $ lookForRoleType object))
          case mroleType of
            Nothing -> sendResponse (Error corrId ("Cannot find a role type with name '" <> object <> "' in the context of the external role '" <> subject <> "'.")) setter
            Just roleType -> do
              ctxt <- (RoleInstance subject) ##>> context
              void $ runMonadPerspectivesTransaction authoringRole (setPreferredUserRoleType ctxt [ roleType ])
              sendResponse (Result corrId []) setter
      )
      \e -> sendResponse (Error corrId (show e)) setter

    Api.Save -> catchError
      ( do
          saveMarkedResourcesOrFail
          sendResponse (Result corrId []) setter
      )
      \e -> sendResponse (Error corrId (show e)) setter

    Api.EvaluateRoleInstance -> catchError
      ( do
          roleType <- roleType_ (RoleInstance subject)
          void $ runMonadPerspectivesTransaction authoringRole (evaluateRoleState (RoleInstance subject) (StateIdentifier $ unwrap roleType))
      )
      \e -> sendResponse (Error corrId (show e)) setter

    Api.RestoreContextForUser -> catchError
      ( do
          roleType <- getRoleType object
          kind <- roleKindOfRoleType roleType
          case kind of
            Public -> do
              proxyInstance <- (ContextInstance subject) ##>> getRoleInstances (ENR $ EnumeratedRoleType (object <> "Proxy"))
              void $ runMonadPerspectivesTransaction authoringRole (serialisedAsDeltasFor_ (ContextInstance subject) proxyInstance (ENR $ EnumeratedRoleType (object <> "Proxy")) noNewPeer)
              sendResponse (Result corrId []) setter
            _ -> do
              void $ runMonadPerspectivesTransaction authoringRole (serialisedAsDeltasFor_ (ContextInstance subject) (RoleInstance predicate) roleType noNewPeer)
              sendResponse (Result corrId []) setter
      )
      \e -> sendResponse (Error corrId (show e)) setter

    Api.Unsubscribe -> unregisterSupportedEffect corrId
    Api.WrongRequest -> sendResponse (Error corrId subject) setter
    _ -> sendResponse (Error corrId ("Perspectives could not handle this request: '" <> (showRequestRecord r) <> "'")) (mkApiEffect reactStateSetter)
  where
  setter :: ApiEffect
  setter = (mkApiEffect reactStateSetter)

  -- The identifier in the ContextType must be fully qualified.
  -- The model describing the ContextType must be locally installed.
  withLocalName :: String -> ContextType -> (RoleType -> MonadPerspectives Unit) -> MonadPerspectives Unit
  withLocalName localRoleName contextType effect = do
    qrolNames <-
      if isTypeUri localRoleName then
        if isExternalRole localRoleName then
          if deconstructBuitenRol localRoleName == (unwrap contextType) then pure [ (ENR $ (EnumeratedRoleType localRoleName)) ]
          else pure []
        else runArrayT $ lookForRoleType localRoleName contextType
      else runArrayT $ lookForUnqualifiedRoleType localRoleName contextType
    case head qrolNames of
      (Just (qrolname :: RoleType)) -> effect qrolname
      Nothing -> do
        qrolnames' <- runArrayT $ lookForRoleType localRoleName contextType
        case head qrolnames' of
          Nothing -> sendResponse (Error corrId ("Cannot find Rol with name '" <> localRoleName <> "' on context type '" <> unwrap contextType <> "'!")) setter
          (Just (qrolname :: RoleType)) -> effect qrolname

  withNewContext :: RoleType -> (Maybe RoleType) -> (ContextInstance -> MonadPerspectivesTransaction Unit) -> MonadPerspectives Unit
  withNewContext authoringRole mroleType effect = case read contextDescription of
    (Left e :: Either (NonEmptyList ForeignError) ContextSerialization) -> sendResponse (Error corrId (show e)) setter
    (Right cd@(ContextSerialization { ctype }) :: Either (NonEmptyList ForeignError) ContextSerialization) -> do
      void $ runMonadPerspectivesTransaction authoringRole do
        void $ lift $ retrieveDomeinFile (ModelUri $ unsafePartial typeUri2ModelUri_ ctype)
        ctxt <- runExceptT $ constructContext mroleType cd
        case ctxt of
          (Left messages) -> do
            rendered <- lift $ renderPerspectivesError messages
            lift $ sendResponse (Error corrId rendered) setter
          (Right ctxtId) -> effect ctxtId

-----------------------------------------------------------
-- API FUNCTIONS
-----------------------------------------------------------
type ReactStateSetter = Array String -> Effect Unit

type QueryUnsubscriber :: forall k. k -> Type
type QueryUnsubscriber e = Effect Unit

-- | Apply an ApiEffect to a Response, in effect sending it through the API to the caller.
sendResponse :: Response -> Api.ApiEffect -> MonadPerspectives Unit
sendResponse (Result correlationIdentifier values) ae = do
  warnings <- getWarnings
  resetWarnings
  liftEffect $ ae (ResultWithWarnings correlationIdentifier values (writeJSON <$> warnings))
sendResponse (Error correlationIdentifier message) ae = do
  warnings <- getWarnings
  resetWarnings
  liftEffect $ ae (ErrorWithWarnings correlationIdentifier message (writeJSON <$> warnings))

newtype ChatParticipant = ChatParticipant String

derive instance Newtype ChatParticipant _
type ChatParticipantFields = { roleInstance :: RoleInstance, firstname :: Maybe Value, lastname :: Maybe Value, avatar :: Maybe String } -- avatar will be a PSharedFile.
