-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.ModelUpdatePublicFiller where

import Prelude

import Control.Monad.Trans.Class (lift)
import Data.Array (filter, mapMaybe)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Foreign.Object as Object
import Perspectives.CompileRoleAssignment (compileAssignmentFromRole)
import Perspectives.InstanceRepresentation (PerspectRol(..))
import Perspectives.PerspectivesState (addBinding, defaultRuntimeOptions, lookupVariableBinding, withFrame)
import Perspectives.Persistent (getPerspectRol)
import Perspectives.Query.UnsafeCompiler (typeTimeOnly)
import Perspectives.Representation.Action (Action(..), ActionEffect(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.Role (perspectivesOfRoleType)
import Perspectives.Representation.InstanceIdentifiers (RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..))
import Perspectives.ResourceIdentifiers (createPublicIdentifier, takeGuid)
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, runMonadPerspectivesTransaction')
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.Types.ObjectGetters (getActionFromUnqualifiedName)
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.RebootPropertyProvenance (calculatedSubject, compileModel, couchdb, indexContext, linkRole, newContext, newRole, snapshotDirectory, system)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest $ suite "Visitor UpdateModel public manifest binding" do
  test "private and public source bindings both produce the public manifest reference" $
    withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr ->
      runInPDR pdr do
        couchdbType <- toStable $ ContextType couchdb
        compileModel couchdb (unwrap couchdbType) "12.4" "src/model/systemmodels/couchdbManagement@12.4.arc"
        installation <- newContext $ system <> "$PerspectivesSystem"
        indexContext (system <> "$MySystem") installation.context
        server <- newContext $ couchdb <> "$CouchdbServer"
        repository <- newContext $ couchdb <> "$Repository"
        repositoryRef <- newRole server.context $ couchdb <> "$CouchdbServer$Repositories"
        linkRole repositoryRef repository.external
        namespace <- toStable $ EnumeratedPropertyType $ couchdb <> "$CouchdbServer$Repositories$NameSpace"
        PerspectRol ref <- getPerspectRol repositoryRef
        void $ cacheEntity repositoryRef $ PerspectRol ref
          { properties = Object.singleton (unwrap namespace) [ Value "test.example" ] }
        namespace_ <- toStable $ EnumeratedPropertyType $ system <> "$ManifestCollection$External$NameSpace_"
        PerspectRol repo <- getPerspectRol repository.external
        void $ cacheEntity repository.external $ PerspectRol repo
          { properties = Object.singleton (unwrap namespace_) [ Value "test_example" ] }
        manifest <- newContext $ couchdb <> "$ModelManifest"
        manifestRef <- newRole repository.context $ couchdb <> "$Repository$Manifests"
        linkRole manifestRef manifest.external
        version <- newContext $ couchdb <> "$VersionedModelManifest"
        versionRef <- newRole manifest.context $ couchdb <> "$ModelManifest$Versions"
        let publicVersion = RoleInstance $ createPublicIdentifier "https://test.example/cw_test_example/" (takeGuid $ unwrap version.external)
        PerspectRol private <- getPerspectRol version.external
        void $ cacheEntity publicVersion $ PerspectRol private { id = publicVersion }
        visitor <- calculatedSubject $ couchdb <> "$ModelManifest$Visitor"
        perspectives <- perspectivesOfRoleType visitor
        case mapMaybe (getActionFromUnqualifiedName "UpdateModel") perspectives of
          [ Action { qfd: ActionEffect action } ] ->
            for_ [ version.external, publicVersion ] \filler -> withFrame do
              linkRole versionRef filler
              addBinding "currentcontext" [ unwrap manifest.context ]
              runMonadPerspectivesTransaction' doNotShareWithPeers visitor $
                for_ (filter (not <<< typeTimeOnly) action.bindings) \binding -> do
                  update <- lift $ compileAssignmentFromRole binding
                  update versionRef
              actual <- lookupVariableBinding "publicversion"
              liftAff $ equal (Just [ unwrap publicVersion ]) actual
          _ -> liftAff $ assert "Expected exactly one Visitor UpdateModel action" false
