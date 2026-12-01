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

-- | Restore missing resources from the DeltaStore and report successful restoration
-- | through the warning piggybacking mechanism (see docsources/pdr-messaging.md).
-- | Missing construction evidence is not evidence of deletion.
module Perspectives.ReferentialIntegrity
  ( fixReferences
  ) where

import Prelude

import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Perspectives.ContextAndRole (context_buitenRol, context_displayName, rol_context)
import Perspectives.CoreTypes (MonadPerspectives, ResourceToBeStored(..))
import Perspectives.Identifiers (buitenRol, url2Authority)
import Perspectives.Logging (warnResource)
import Perspectives.Persistence.Authentication (getCredentials)
import Perspectives.Persistence.Types (withoutResourceRepair)
import Perspectives.Persistent (saveMarkedResources, tryGetPerspectContext)
import Perspectives.PerspectivesState (addWarning)
import Perspectives.Representation.Class.Cacheable (tryReadEntiteitFromCache)
import Perspectives.ResourceIdentifiers (databaseLocation, isInPublicScheme)
import Perspectives.RestoreResource (restoreResource)

fixReferences :: ResourceToBeStored -> MonadPerspectives Boolean
fixReferences resource = withoutResourceRepair do
  restoreResource resource
  case resource of
    Rle roleId -> do
      restored <- tryReadEntiteitFromCache roleId
      case restored of
        Nothing -> unavailable
        Just role -> do
          let contextId = rol_context role
          context <- tryGetPerspectContext contextId
          restoredResource (unwrap roleId) case context of
            Nothing -> { displayName: "", extRole: buitenRol (unwrap contextId) }
            Just ctxt -> { displayName: context_displayName ctxt, extRole: unwrap (context_buitenRol ctxt) }
    Ctxt contextId -> do
      restored <- tryReadEntiteitFromCache contextId
      case restored of
        Nothing -> unavailable
        Just ctxt -> restoredResource (unwrap contextId)
          { displayName: context_displayName ctxt, extRole: unwrap (context_buitenRol ctxt) }
    Dfile _ -> pure false
  where
  unavailable = do
    warnResource ("Cannot restore " <> show resource <> "; references are retained for later synchronization.")
    pure false

  restoredResource resourceId { displayName, extRole } = do
    addWarning
      { message: "RestoredMissingResource"
      , error: ""
      , externalRoleId: extRole
      , contextName: displayName
      }
    canSaveResource resourceId >>= flip when saveMarkedResources
    pure true

-- | Public resources may only be persisted when credentials for their authority are available.
canSaveResource :: String -> MonadPerspectives Boolean
canSaveResource resId
  | not (isInPublicScheme resId) = pure true
  | otherwise = do
      murl <- databaseLocation resId
      case murl >>= url2Authority of
        Nothing -> pure false
        Just authority -> isJust <$> getCredentials authority
