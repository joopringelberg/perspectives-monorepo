-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2019 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Perspectives.Error.Pretty
  ( renderPerspectivesError
  , renderMultiplePerspectivesErrors
  , humanizePerspectivesError
  , humanizePerspectivesWarning
  , renderPerspectivesWarning
  , warnModellerPretty
  , warnModellerWithErrorPretty
  ) where

import Prelude

import Data.Foldable (intercalate)
import Data.Maybe (Maybe(..))
import Data.Traversable (for, traverse)
import Perspectives.CoreTypes (LogLevel(..), LogTopic(..), MonadPerspectives)
import Perspectives.Identifiers (typeUri2ModelUri, typeUri2LocalName_)
import Perspectives.Logging (pdrLog)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Query.QueryTypes (Domain(..), QueryFunctionDescription(..))
import Perspectives.Representation.TypeIdentifiers (PropertyType(..), RoleType(..))
import Perspectives.Sidecar.ToReadable (toReadable)
import Perspectives.Warning (PerspectivesWarning(..))

-- | Convert a PerspectivesError to a human-friendly string by replacing
-- | stable ids in typed fields with readable display names where possible.
-- | Falls back to `show` if a constructor isn't handled specially.
renderPerspectivesError :: PerspectivesError -> MonadPerspectives String
renderPerspectivesError e = humanizePerspectivesError e >>= pure <<< show

renderMultiplePerspectivesErrors :: Array PerspectivesError -> MonadPerspectives String
renderMultiplePerspectivesErrors errs = intercalate "\n" <$> traverse renderPerspectivesError errs

-- | Map typed identifiers inside an error to their readable counterparts.
-- | Keep everything else unchanged. This allows using the existing Show instance
-- | while still producing readable names.
humanizePerspectivesError :: PerspectivesError -> MonadPerspectives PerspectivesError
humanizePerspectivesError e = case e of
  PrivatePropertyInPerspectiveFilter role position property -> do
    role' <- swapRoleType role
    property' <- toReadable property
    pure $ PrivatePropertyInPerspectiveFilter role' position property'

  UserHasNoPerspective s o start end -> do
    s' <- swapRoleType s
    o' <- swapRoleType o
    pure (UserHasNoPerspective s' o' start end)

  UnauthorizedForRole who s o verbs mstart mend -> do
    s' <- swapRoleType s
    o' <- swapRoleType o
    pure (UnauthorizedForRole who s' o' verbs mstart mend)

  UnauthorizedForProperty who s o p v mstart mend -> do
    s' <- swapRoleType s
    o' <- swapRoleType o
    p' <- swapPropertyType p
    pure (UnauthorizedForProperty who s' o' p' v mstart mend)

  UnauthorizedForContext who s ct -> do
    s' <- swapRoleType s
    ct' <- toReadable ct
    pure (UnauthorizedForContext who s' ct')

  UnknownMarkDownConditionProperty start end prop rt -> do
    rt' <- swapRoleType rt
    pure (UnknownMarkDownConditionProperty start end prop rt')

  UnknownMarkDownAction start end action rt -> do
    rt' <- swapRoleType rt
    pure (UnknownMarkDownAction start end action rt')

  StateDoesNotExist sid start end -> do
    sid' <- toReadable sid
    pure (StateDoesNotExist sid' start end)

  NoNotificationAspect contextType start end -> do
    contextType' <- toReadable contextType
    pure (NoNotificationAspect contextType' start end)

  PublicRoleWithContextType ident contextType start end -> do
    contextType' <- toReadable contextType
    pure (PublicRoleWithContextType ident contextType' start end)

  PublicContextWithRoleType ident roleType start end -> do
    roleType' <- toReadable roleType
    pure (PublicContextWithRoleType ident roleType' start end)

  -- Constructors that carry only strings: try to prettify strings that look like URIs.
  UnknownProperty pos end qname adt -> do
    adt' <- for adt \x -> case x of
      ENR rtype -> ENR <$> toReadable rtype
      CR rtype -> CR <$> toReadable rtype

    qname' <- swapPropertyType qname
    pure (UnknownProperty pos end qname' adt')

  UnknownRole pos end s -> UnknownRole pos end <$> humanizeString s
  UnknownContext pos end s -> UnknownContext pos end <$> toReadable s
  UnknownView pos end s -> UnknownView pos end <$> humanizeString s
  NotAViewOfObject pos end s -> NotAViewOfObject pos end <$> humanizeString s
  NotUniquelyIdentifyingPropertyType pos end lname alts -> do
    lname' <- swapPropertyType lname
    alts' <- traverse swapPropertyType alts
    pure (NotUniquelyIdentifyingPropertyType pos end lname alts')
  NotUniquelyIdentifyingView pos end lname alts -> do
    lname' <- toReadable lname
    alts' <- traverse toReadable alts
    pure (NotUniquelyIdentifyingView pos end lname' alts')
  NotUniquelyIdentifyingContext pos end lname alts -> do
    lname' <- toReadable lname
    alts' <- traverse toReadable alts
    pure (NotUniquelyIdentifyingContext pos end lname' alts')
  DuplicateContextDeclaration pos end ctype -> do
    ctype' <- toReadable ctype
    pure (DuplicateContextDeclaration pos end ctype')
  NotUniquelyIdentifyingRoleType pos end lname alts -> do
    lname' <- swapRoleType lname
    alts' <- traverse swapRoleType alts
    pure (NotUniquelyIdentifyingRoleType pos end lname' alts')
  DuplicateRoleDeclaration pos end rtype -> do
    rtype' <- swapRoleType rtype
    pure (DuplicateRoleDeclaration pos end rtype')
  NotUniquelyIdentifyingState pos end lname alts -> do
    lname' <- toReadable lname
    alts' <- traverse toReadable alts
    pure (NotUniquelyIdentifyingState pos end lname' alts')
  NoCalculatedAspect pos end ert -> do
    ert' <- toReadable ert
    pure (NoCalculatedAspect pos end ert')
  CannotModifyCalculatedProperty props start end -> do
    props' <- traverse swapPropertyType props
    pure (CannotModifyCalculatedProperty props' start end)
  RoleHasNoProperty adt pt start end -> do
    -- It may be that this error arose during the compilation of a model. In that case
    -- compilation failed and this error will be in terms of Readable ids.
    adt' <- traverse toReadable adt
    pure (RoleHasNoProperty adt' pt start end)
  IncompatibleDomainsForJunction dom1 dom2 -> do
    dom1' <- humanizeDomain dom1
    dom2' <- humanizeDomain dom2
    pure (IncompatibleDomainsForJunction dom1' dom2')
  ContextHasNoRole contextADT roleType start end -> do
    contextADT' <- traverse toReadable contextADT
    pure (ContextHasNoRole contextADT' roleType start end)
  RoleHasNoEnumeratedProperty adt ert start end -> do
    adt' <- traverse toReadable adt
    pure (RoleHasNoEnumeratedProperty adt' ert start end)
  NotAContextDomain qfd dom start end -> do
    qfd' <- humanizeQueryFunctionDescription qfd
    dom' <- humanizeDomain dom
    pure (NotAContextDomain qfd' dom' start end)
  NotAStringDomain qfd start end -> do
    qfd' <- humanizeQueryFunctionDescription qfd
    pure (NotAStringDomain qfd' start end)
  NotARoleDomain dom start end -> do
    dom' <- humanizeDomain dom
    pure (NotARoleDomain dom' start end)
  DomainTypeRequired domains dom start end -> do
    dom' <- humanizeDomain dom
    pure (DomainTypeRequired domains dom' start end)

  -- Default: leave unchanged.
  _ -> pure e

-- Helpers

swapRoleType :: RoleType -> MonadPerspectives RoleType
swapRoleType rt = case rt of
  ENR ert -> ENR <$> toReadable ert
  CR crt -> CR <$> toReadable crt

swapPropertyType :: PropertyType -> MonadPerspectives PropertyType
swapPropertyType pt = case pt of
  ENP ept -> ENP <$> toReadable ept
  CP cpt -> CP <$> toReadable cpt

humanizeDomain :: Domain -> MonadPerspectives Domain
humanizeDomain dom = case dom of
  RDOM adt -> RDOM <$> traverse toReadable adt
  FROLE adt -> FROLE <$> traverse toReadable adt
  CDOM adt -> CDOM <$> traverse toReadable adt
  VDOM ran mprop -> VDOM ran <$> traverse swapPropertyType mprop
  ContextKind -> pure ContextKind
  RoleKind -> pure RoleKind
  AnyRoleType -> pure AnyRoleType

humanizeQueryFunctionDescription :: QueryFunctionDescription -> MonadPerspectives QueryFunctionDescription
humanizeQueryFunctionDescription qfd = case qfd of
  SQD dom fun ran f m -> do
    dom' <- humanizeDomain dom
    ran' <- humanizeDomain ran
    pure (SQD dom' fun ran' f m)
  UQD dom fun arg1 ran f m -> do
    dom' <- humanizeDomain dom
    arg1' <- humanizeQueryFunctionDescription arg1
    ran' <- humanizeDomain ran
    pure (UQD dom' fun arg1' ran' f m)
  BQD dom fun arg1 arg2 ran f m -> do
    dom' <- humanizeDomain dom
    arg1' <- humanizeQueryFunctionDescription arg1
    arg2' <- humanizeQueryFunctionDescription arg2
    ran' <- humanizeDomain ran
    pure (BQD dom' fun arg1' arg2' ran' f m)
  MQD dom fun args ran f m -> do
    dom' <- humanizeDomain dom
    args' <- traverse humanizeQueryFunctionDescription args
    ran' <- humanizeDomain ran
    pure (MQD dom' fun args' ran' f m)

-- If the string looks like a type URI, return the local name; otherwise unchanged.
humanizeString :: String -> MonadPerspectives String
humanizeString s = case typeUri2ModelUri s of
  Just _ -> pure (typeUri2LocalName_ s)
  Nothing -> pure s

-- | Map typed identifiers inside a warning to their readable counterparts.
-- | Constructors whose fields are already plain Strings are left unchanged.
humanizePerspectivesWarning :: PerspectivesWarning -> MonadPerspectives PerspectivesWarning
humanizePerspectivesWarning w = case w of
  OriginFilterSynchronizationIncomplete user perspective position -> do
    user' <- toReadable user
    pure (OriginFilterSynchronizationIncomplete user' perspective position)
  PeerPerspectiveOnIndexedRootContext user context -> do
    user' <- toReadable user
    context' <- toReadable context
    pure (PeerPerspectiveOnIndexedRootContext user' context')
  PropertySynchronizationIncomplete prop source destinations -> do
    prop' <- toReadable prop
    source' <- toReadable source
    destinations' <- traverse toReadable destinations
    pure (PropertySynchronizationIncomplete prop' source' destinations')
  PropertyProvenanceUnverifiable author perspective properties role receivers -> do
    author' <- toReadable author
    properties' <- traverse toReadable properties
    role' <- toReadable role
    receivers' <- traverse toReadable receivers
    pure (PropertyProvenanceUnverifiable author' perspective properties' role' receivers')
  PropertyProvenanceBindingUnverifiable author perspective properties dependency role receivers -> do
    author' <- toReadable author
    properties' <- traverse toReadable properties
    role' <- toReadable role
    receivers' <- traverse
      ( \reader -> do
          role' <- toReadable reader.role
          pure $ reader { role = role' }
      )
      receivers
    pure (PropertyProvenanceBindingUnverifiable author' perspective properties' dependency role' receivers')
  PropertyProvenanceInstallationContext author perspective properties context receivers -> do
    author' <- toReadable author
    properties' <- traverse toReadable properties
    context' <- toReadable context
    receivers' <- traverse toReadable receivers
    pure (PropertyProvenanceInstallationContext author' perspective properties' context' receivers')
  PropertyProvenanceIndexedContext author perspective properties context receivers -> do
    author' <- toReadable author
    properties' <- traverse toReadable properties
    context' <- toReadable context
    receivers' <- traverse toReadable receivers
    pure (PropertyProvenanceIndexedContext author' perspective properties' context' receivers')
  CalculatedRoleAuthorityUnverifiable author perspective dependency role receivers -> do
    author' <- toReadable author
    role' <- toReadable role
    receivers' <- traverse toReadable receivers
    pure (CalculatedRoleAuthorityUnverifiable author' perspective dependency role' receivers')
  RoleSynchronizationIncomplete role source destinations -> do
    role' <- toReadable role
    source' <- toReadable source
    destinations' <- traverse toReadable destinations
    pure (RoleSynchronizationIncomplete role' source' destinations')
  RoleBindingSynchronizationIncomplete role source destinations -> do
    role' <- toReadable role
    source' <- toReadable source
    destinations' <- traverse toReadable destinations
    pure (RoleBindingSynchronizationIncomplete role' source' destinations')
  NotificationError sid -> NotificationError <$> toReadable sid
  AutomaticActionError sid -> AutomaticActionError <$> toReadable sid
  ExecutingRolePropertyDelta deltaType roleId property -> do
    property' <- toReadable property
    pure (ExecutingRolePropertyDelta deltaType roleId property')
  ExecutingUniverseContextDelta deltaType contextId contextType -> do
    contextType' <- toReadable contextType
    pure (ExecutingUniverseContextDelta deltaType contextId contextType')
  ExecutingUniverseRoleDelta deltaType contextId roleInstance roleType subject -> do
    roleType' <- toReadable roleType
    subject' <- toReadable subject
    pure (ExecutingUniverseRoleDelta deltaType contextId roleInstance roleType' subject')
  ConstructContext contextType mAuthorizedRole contextInstance -> do
    contextType' <- toReadable contextType
    mRoleType' <- traverse toReadable mAuthorizedRole
    pure (ConstructContext contextType' mRoleType' contextInstance)
  FilledRoleInstance filled filledType filler fillerType -> do
    filledType' <- toReadable filledType
    fillerType' <- toReadable fillerType
    pure (FilledRoleInstance filled filledType' filler fillerType')
  ContextStateNotValid contextInstance stateId -> do
    stateId' <- toReadable stateId
    pure (ContextStateNotValid contextInstance stateId')
  AlreadyInContextState contextInstance stateId -> do
    stateId' <- toReadable stateId
    pure (AlreadyInContextState contextInstance stateId')
  RoleStateNotValid roleInstance stateId -> do
    stateId' <- toReadable stateId
    pure (RoleStateNotValid roleInstance stateId')
  AlreadyInRoleState roleInstance stateId -> do
    stateId' <- toReadable stateId
    pure (AlreadyInRoleState roleInstance stateId')
  NoContextToBindIn qualifiedRoleIdentifier contextId -> do
    qualifiedRoleIdentifier' <- toReadable qualifiedRoleIdentifier
    pure (NoContextToBindIn qualifiedRoleIdentifier' contextId)
  NoBindings qualifiedRoleIdentifier contextId -> do
    qualifiedRoleIdentifier' <- toReadable qualifiedRoleIdentifier
    pure (NoBindings qualifiedRoleIdentifier' contextId)
  NoRoleTypesToCreate eroleType ctxt userRoleType -> do
    eroleType' <- toReadable eroleType
    userRoleType' <- toReadable userRoleType
    pure (NoRoleTypesToCreate eroleType' ctxt userRoleType')
  CannotConstructMinimalSelfPerspective contextType roleType -> do
    contextType' <- toReadable contextType
    roleType' <- toReadable roleType
    pure (CannotConstructMinimalSelfPerspective contextType' roleType')
  ConstructedMinimalSelfPerspective contextType roleType -> do
    contextType' <- toReadable contextType
    roleType' <- toReadable roleType
    pure (ConstructedMinimalSelfPerspective contextType' roleType')
  NoRoleInstanceToSetProperty property value -> do
    property' <- toReadable property
    pure (NoRoleInstanceToSetProperty property' value)
  RoleInstanceAlreadyHasPropertyValue roleInstance property value -> do
    property' <- toReadable property
    pure (RoleInstanceAlreadyHasPropertyValue roleInstance property' value)
  NoUserForContextStateEvaluation contextInstance stateId -> do
    stateId' <- toReadable stateId
    pure (NoUserForContextStateEvaluation contextInstance stateId')
  ContextStateHasBeenEvaluatedBefore contextInstance stateId -> do
    stateId' <- toReadable stateId
    pure (ContextStateHasBeenEvaluatedBefore contextInstance stateId')
  RunContextStateAutomaticAction contextInstance stateId -> do
    stateId' <- toReadable stateId
    pure (RunContextStateAutomaticAction contextInstance stateId')
  RunRoleStateAutomaticAction roleInstance stateId -> do
    stateId' <- toReadable stateId
    pure (RunRoleStateAutomaticAction roleInstance stateId')
  RoleIsFunctional roleType contextInstance roleInstance -> do
    roleType' <- toReadable roleType
    pure (RoleIsFunctional roleType' contextInstance roleInstance)
  RoleStateHasBeenEvaluatedBefore roleInstance stateId -> do
    stateId' <- toReadable stateId
    pure (RoleStateHasBeenEvaluatedBefore roleInstance stateId')

  -- Default: leave unchanged.
  _ -> pure w

-- | Convert a PerspectivesWarning to a human-friendly string.
renderPerspectivesWarning :: PerspectivesWarning -> MonadPerspectives String
renderPerspectivesWarning w = humanizePerspectivesWarning w >>= pure <<< show

-- | Log a PerspectivesWarning to the console with human-readable type names,
-- | and accumulate it in the warnings list.
warnModellerPretty :: PerspectivesWarning -> MonadPerspectives Unit
warnModellerPretty warning = do
  humanized <- humanizePerspectivesWarning warning
  let msg = show humanized
  -- modify \(s@{ warnings }) -> s { warnings = cons ({ message: msg, error: "" }) warnings }
  pdrLog MODEL Warn msg

-- | Log a PerspectivesWarning with associated error detail, with human-readable
-- | type names, and accumulate it in the warnings list.
warnModellerWithErrorPretty :: PerspectivesWarning -> String -> MonadPerspectives Unit
warnModellerWithErrorPretty warning err = do
  humanized <- humanizePerspectivesWarning warning
  let msg = show humanized <> " Error: " <> err
  -- modify \(s@{ warnings }) -> s { warnings = cons ({ message: msg, error: err }) warnings }
  pdrLog MODEL Warn msg
