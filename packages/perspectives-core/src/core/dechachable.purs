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

module Decacheable where

import Prelude

import Control.Monad.AvarMonadAsk (gets)
import Data.Array (elemIndex)
import Data.Maybe (Maybe(..), isJust)
import Perspectives.CoreTypes (class Persistent, MonadPerspectives, ResourceToBeStored, removeInternally, resourceIdToBeStored)
import Perspectives.Couchdb.Revision (rev)
import Perspectives.DomeinFile (DomeinFile)
import Perspectives.InstanceRepresentation (PerspectContext, PerspectRol)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, RoleInstance)
import Perspectives.Representation.Class.Cacheable (tryReadEntiteitFromCache)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri, Stable)

class Persistent v i <= Decacheable v i | i -> v, v -> i where
  decache :: i -> MonadPerspectives Unit

instance Decacheable (DomeinFile Stable) (ModelUri Stable) where
  decache dfid = decache_ dfid

instance Decacheable PerspectContext ContextInstance where
  decache dfid = decache_ dfid

instance Decacheable PerspectRol RoleInstance where
  decache dfid = decache_ dfid

decache_ :: forall v i. Decacheable v i => i -> MonadPerspectives Unit
decache_ id = do
  pending <- isWaitingToBeSaved (resourceIdToBeStored id)
  if pending then pure unit
  else do
    cached <- tryReadEntiteitFromCache id
    -- The cached revision proves prior persistence, even after database deletion.
    -- No remote probe is needed; revisionless instances are still being constructed.
    case cached of
      Just entity | isJust (rev entity) -> void $ removeInternally id
      _ -> pure unit

isWaitingToBeSaved :: ResourceToBeStored -> MonadPerspectives Boolean
isWaitingToBeSaved r = do
  (toBeSaved :: Array ResourceToBeStored) <- gets _.entitiesToBeStored
  pure $ isJust $ elemIndex r toBeSaved
