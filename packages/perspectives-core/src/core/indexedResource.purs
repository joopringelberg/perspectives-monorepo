-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Perspectives.IndexedResource where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance, RoleInstance)
import Perspectives.Utilities (class PrettyPrint)

data IndexedResource
  = IndexedContext ContextInstance String
  | IndexedRole RoleInstance String

derive instance Generic IndexedResource _

instance Show IndexedResource where
  show = genericShow

instance PrettyPrint IndexedResource where
  prettyPrint' padding resource = padding <> show resource
