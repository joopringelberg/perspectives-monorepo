-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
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
-- Full text of this license can be found in the LICENSE directory in the
-- projects root.
-- END LICENSE

module Test.Lsp.Members where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Perspectives.DomeinCache (storeDomeinFileInCache)
import Perspectives.DomeinFile (DomeinFile(..), defaultDomeinFileRecord)
import Perspectives.Lsp.Server (isOnlookerReceiver, roleProperties)
import Perspectives.ModelDependencies as MD
import Perspectives.Parsing.Arc.Position (ArcPosition(..))
import Perspectives.Query.QueryTypes (Calculation(..), Domain(..), QueryFunctionDescription(..), RoleInContext(..))
import Perspectives.Representation.ADT (ADT(..))
import Perspectives.Representation.CalculatedRole (CalculatedRole(..), defaultCalculatedRole)
import Perspectives.Representation.EnumeratedRole (EnumeratedRole(..), defaultEnumeratedRole)
import Perspectives.Representation.QueryFunction (FunctionName(..), QueryFunction(..))
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedRoleType(..), ContextType(..), EnumeratedRoleType(..), RoleKind(UserRole), RoleType(..))
import Perspectives.Representation.TypeIdentifiers as T
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Test.Perspectives.Utils (runP)
import Test.Unit (TestSuite, suite, test)
import Test.Unit.Assert (equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest theSuite

theSuite :: TestSuite
theSuite = suite "Language-server member provenance" do
  test "Only Onlooker-only receiver types are filtered, including indirect and calculated roles" do
    let
      model = "model://example.org#ReceiverVisibility"
      system = "model://perspectives.domains#tiodn6tcyc"
      world = system <> "$xzummxis57"
      pos = ArcPosition { line: 0, column: 0 }
      role name = model <> "$" <> name
      leaf context name = UET $ RoleInContext { context: ContextType context, role: EnumeratedRoleType name }
      onlookers = leaf world MD.onlookers
      direct = leaf model (role "Direct")
      ordinary = leaf model (role "Ordinary")
      mixed = SUM [ direct, ordinary ]
      enumerated name kind filler = case defaultEnumeratedRole (role name) name kind model pos of
        EnumeratedRole r -> Tuple (role name) $ EnumeratedRole r { binding = filler }
      calculated name range = case defaultCalculatedRole (role name) name UserRole model pos of
        CalculatedRole r -> Tuple (role name) $ CalculatedRole r
          { calculation = Q $ SQD (CDOM $ UET $ ContextType model) (DataTypeGetter IdentityF) (RDOM range) True True }
      receiver name = ENR $ EnumeratedRoleType $ role name
      calculatedReceiver name = CR $ CalculatedRoleType $ role name
    classified <- runP do
      void $ storeDomeinFileInCache (ModelUri system) $ DomeinFile
        ( defaultDomeinFileRecord
            { id = ModelUri system
            , namespace = ModelUri system
            , enumeratedRoles = Object.singleton MD.onlookers
                (defaultEnumeratedRole MD.onlookers "Onlookers" UserRole world pos)
            }
        )
      void $ storeDomeinFileInCache (ModelUri model) $ DomeinFile
        ( defaultDomeinFileRecord
            { id = ModelUri model
            , namespace = ModelUri model
            , enumeratedRoles = Object.fromFoldable
                [ enumerated "Direct" UserRole (Just onlookers)
                , enumerated "Indirect" UserRole (Just direct)
                , enumerated "Ordinary" UserRole Nothing
                , enumerated "Mixed" UserRole (Just mixed)
                , enumerated "Thing" T.RoleInContext (Just onlookers)
                ]
            , calculatedRoles = Object.fromFoldable
                [ calculated "Calculated" direct
                , calculated "CalculatedMixed" mixed
                ]
            }
        )
      traverse isOnlookerReceiver
        [ ENR $ EnumeratedRoleType MD.onlookers
        , receiver "Direct"
        , receiver "Indirect"
        , receiver "Ordinary"
        , receiver "Mixed"
        , receiver "Thing"
        , calculatedReceiver "Calculated"
        , calculatedReceiver "CalculatedMixed"
        ]
    equal [ true, true, true, false, false, false, true, false ] classified

  test "stable filler references report readable origins for own and aspect properties" do
    let
      root = "model://example.org#Management$Administrators"
      users = "model://perspectives.domains#System$TheWorld$PerspectivesUsers"
      stableUsers = "model://perspectives.domains#tiodn6tcyc$worldcuid1$userscuid1"
      persons = "model://perspectives.domains#System$SocialEnvironment$Persons"
      identifiable = "model://perspectives.domains#System$Identifiable"
      addressable = "model://perspectives.domains#System$Addressable"
      property owner local = { name: owner <> "$" <> local, kind: "enumeratedProperty", origin: owner }
      view name = pure $ case name of
        _ | name == root -> Just
          { name: root
          , members: [ { name: root <> "$Local", kind: "enumeratedProperty" } ]
          , aspects: []
          , filler: Just (PROD [ ST persons, ST stableUsers ])
          }
        _ | name == persons -> Just
          { name: persons, members: [], aspects: [ addressable ], filler: Nothing }
        _ | name == stableUsers -> Just
          { name: users
          , members: [ { name: users <> "$SharedFileServerKey", kind: "enumeratedProperty" } ]
          , aspects: [ identifiable ]
          , filler: Nothing
          }
        _ | name == identifiable -> Just
          { name: identifiable
          , members: [ { name: identifiable <> "$TransportPublicKey", kind: "enumeratedProperty" } ]
          , aspects: []
          , filler: Nothing
          }
        _ | name == addressable -> Just
          { name: addressable
          , members: [ { name: addressable <> "$Street", kind: "enumeratedProperty" } ]
          , aspects: []
          , filler: Nothing
          }
        _ -> Nothing
    properties <- runP $ roleProperties view [] root
    equal
      [ property root "Local"
      , property addressable "Street"
      , property users "SharedFileServerKey"
      , property identifiable "TransportPublicKey"
      ]
      properties
