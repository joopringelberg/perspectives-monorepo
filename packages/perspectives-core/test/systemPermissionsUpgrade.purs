-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

module Test.SystemPermissionsUpgrade where

import Prelude

import Data.Array (find)
import Data.Either (Either(..))
import Data.Foldable (any, for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Foreign (unsafeToForeign)
import Foreign.Object as Object
import IDBKeyVal (idbGet, idbSet)
import Perspectives.DataUpgrade (runDataUpgrades)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Extern.Utilities (pdrVersion)
import Perspectives.ModelDependencies as DEP
import Perspectives.Persistent (getDomeinFile)
import Perspectives.PerspectivesState (defaultRuntimeOptions, lookupModelUri)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.Perspective (perspectiveSupportsPropertyWithOneofVerbs, perspectiveSupportsRoleVerb)
import Perspectives.Representation.TypeIdentifiers (PropertyType(..))
import Perspectives.Representation.Verbs (PropertyVerb(..), RoleVerb(..))
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Simple.JSON (read)
import Test.ModelFileCompilation (snapshotDirectory)
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.Unit (test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest $ test "PDR 3.3.13 refreshes System permissions once before GUI use" do
  withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
    runInPDR pdr do
      let optionalModel = ModelUri "model://perspectives.domains#ModelTestGroups"
      installedOptionalModel <- lookupModelUri optionalModel
      liftAff $ equal Nothing installedOptionalModel
      liftAff $ idbSet "CurrentPDRVersion" (unsafeToForeign "3.3.12")
      runDataUpgrades
      optionalModelAfterUpgrade <- lookupModelUri optionalModel
      liftAff $ equal Nothing optionalModelAfterUpgrade
      updated@(DomeinFile df) <- getDomeinFile (ModelUri DEP.systemModelName)
      currentVersion <- liftAff $ idbGet "CurrentPDRVersion"
      liftAff do
        equal (Just (Right pdrVersion)) (read <$> currentVersion)
        let
          roles = Object.values df.enumeratedRoles
          role name = find (\r -> unwrap (unwrap r).readableName == "model://perspectives.domains#System$PerspectivesSystem$" <> name) roles
        case role "WWWUser", role "User", role "Installer" of
          Just shell, Just user, Just installer -> do
            let
              perspectives = (unwrap shell).perspectives
              hasWrite p property = perspectiveSupportsPropertyWithOneofVerbs p (ENP property) (PSet [ SetPropertyValue ])
            for_
              [ { name: "ItemsOnClipboard", property: "ClipboardData", verb: Create }
              , { name: "RecentContexts", property: "LastShownOnScreen", verb: CreateAndFill }
              ]
              \expected ->
                case find (\p -> unwrap (unwrap p).readableName == "model://perspectives.domains#System$PerspectivesSystem$" <> expected.name <> "$" <> expected.property) (Object.values df.enumeratedProperties) of
                  Nothing -> assert ("Missing " <> expected.property) false
                  Just property ->
                    assert ("WWWUser must own " <> expected.name) $
                      any (\p -> (unwrap p).displayName == expected.name && hasWrite p (unwrap property).id && perspectiveSupportsRoleVerb p expected.verb) perspectives
            for_ [ "ItemsOnClipboard", "RecentContexts" ] \name ->
              assert ("User must relinquish " <> name)
                $ not
                $ any (\p -> (unwrap p).displayName == name) (unwrap user).perspectives
            assert "Installer must relinquish ModelsInUse"
              $ not
              $ any (\p -> (unwrap p).displayName == "ModelsInUse") (unwrap installer).perspectives
          _, _, _ -> assert "System user roles must remain available after upgrading" false
      runDataUpgrades
      repeated <- getDomeinFile (ModelUri DEP.systemModelName)
      liftAff $ equal (unwrap updated)._rev (unwrap repeated)._rev
