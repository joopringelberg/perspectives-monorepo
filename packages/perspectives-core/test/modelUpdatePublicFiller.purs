-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later
-- END LICENSE

module Test.ModelUpdatePublicFiller where

import Prelude

import Control.Monad.AvarMonadAsk as AA
import Control.Monad.AvarMonadAsk (modify)
import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Trans.Class (lift)
import Data.Array (filter, mapMaybe)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Foreign.Object as Object
import Perspectives.CompileActionEffect (compileActionEffectWith)
import Perspectives.CompileRoleAssignment (compileAssignmentFromRole)
import Perspectives.Checking.PropertyProvenance (checkPropertyProvenance, findPropertyProvenance)
import Perspectives.CoreTypes (MonadPerspectivesTransaction, (##=))
import Perspectives.External.CoreModules (addExternalFunctionForModule)
import Perspectives.External.HiddenFunctionCache (hiddenFunctionInsert)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.Me (computeMe_)
import Perspectives.Instances.ObjectGetters (binding_, getProperty)
import Perspectives.PerspectivesState (addBinding, defaultRuntimeOptions, getPerspectivesUser, lookupVariableBinding, withFrame)
import Perspectives.Persistent (getPerspectContext, getPerspectRol)
import Perspectives.Query.UnsafeCompiler (typeTimeOnly)
import Perspectives.Representation.Action (Action(..), ActionEffect(..))
import Perspectives.Representation.Class.Cacheable (cacheEntity)
import Perspectives.Representation.Class.Role (perspectivesOfRoleType)
import Perspectives.Representation.InstanceIdentifiers (PerspectivesUser(..), RoleInstance(..), Value(..))
import Perspectives.Representation.Verbs (PropertyVerb(..))
import Perspectives.Representation.ThreeValuedLogic as Three
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), RoleType(..))
import Perspectives.ResourceIdentifiers (createPublicIdentifier, takeGuid)
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, runMonadPerspectivesTransaction')
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.Sync.Transaction (Transaction(..))
import Perspectives.Types.ObjectGetters (getActionFromUnqualifiedName)
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.RebootPropertyProvenance (calculatedSubject, compileModel, couchdb, indexContext, linkRole, newContext, newRole, snapshotDirectory, system)
import Test.Unit (suite, test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)
import Unsafe.Coerce (unsafeCoerce)

main :: Effect Unit
main = runTest $ suite "Installation-scoped model updates" do
  test "Author and Visitor preserve public references and delegate bookkeeping to the target installation" $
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
        localName <- toStable $ EnumeratedPropertyType $ system <> "$ManifestCollection$Manifests$LocalModelName"
        PerspectRol manifestRegistration <- getPerspectRol manifestRef
        void $ cacheEntity manifestRef $ PerspectRol manifestRegistration
          { properties = Object.singleton (unwrap localName) [ Value "update" ] }
        version <- newContext $ couchdb <> "$VersionedModelManifest"
        versionRef <- newRole manifest.context $ couchdb <> "$ModelManifest$Versions"
        versionNumber <- toStable $ EnumeratedPropertyType $ system <> "$ModelManifest$Versions$Version"
        PerspectRol versionRegistration <- getPerspectRol versionRef
        void $ cacheEntity versionRef $ PerspectRol versionRegistration
          { properties = Object.singleton (unwrap versionNumber) [ Value "2.0" ] }
        let publicVersion = RoleInstance $ createPublicIdentifier "https://test.example/cw_test_example/" (takeGuid $ unwrap version.external)
        PerspectRol private <- getPerspectRol version.external
        void $ cacheEntity publicVersion $ PerspectRol private { id = publicVersion }
        visitor <- calculatedSubject $ couchdb <> "$ModelManifest$Visitor"
        authorType <- ENR <$> toStable (EnumeratedRoleType $ couchdb <> "$ModelManifest$Author")
        for_ [ authorType, visitor ] \subject -> do
          perspectives <- perspectivesOfRoleType subject
          case mapMaybe (getActionFromUnqualifiedName "UpdateModel") perspectives of
            [ Action { qfd: ActionEffect action } ] ->
              for_ [ version.external, publicVersion ] \filler -> withFrame do
                linkRole versionRef filler
                addBinding "currentcontext" [ unwrap manifest.context ]
                runMonadPerspectivesTransaction' doNotShareWithPeers subject $
                  for_ (filter (not <<< typeTimeOnly) action.bindings) \binding -> do
                    update <- lift $ compileAssignmentFromRole binding
                    update versionRef
                actual <- lookupVariableBinding "publicversion"
                liftAff $ equal (Just [ unwrap publicVersion ]) actual
            _ -> liftAff $ assert "Expected exactly one UpdateModel action" false

        actor <- computeMe_
        user <- newRole installation.context $ system <> "$PerspectivesSystem$User"
        linkRole user actor
        PerspectRol localUser <- getPerspectRol user
        void $ cacheEntity user $ PerspectRol localUser { isMe = true }
        PerspectContext localSystem <- getPerspectContext installation.context
        void $ cacheEntity installation.context $ PerspectContext localSystem { me = Just user }
        userType <- ENR <$> toStable (EnumeratedRoleType $ system <> "$PerspectivesSystem$User")
        installed <- newRole installation.context $ system <> "$PerspectivesSystem$ModelsInUse"
        linkRole installed publicVersion
        previousVersion <- newContext $ couchdb <> "$VersionedModelManifest"
        previousRef <- newRole manifest.context $ couchdb <> "$ModelManifest$Versions"
        linkRole previousRef previousVersion.external
        let publicPreviousVersion = RoleInstance $ createPublicIdentifier "https://test.example/cw_test_example/" (takeGuid $ unwrap previousVersion.external)
        PerspectRol previous <- getPerspectRol previousVersion.external
        void $ cacheEntity publicPreviousVersion $ PerspectRol previous { id = publicPreviousVersion }
        linkRole previousRef publicPreviousVersion
        filename <- toStable $ EnumeratedPropertyType $ system <> "$ModelManifest$External$DomeinFileName"
        PerspectRol manifestExternal <- getPerspectRol manifest.external
        void $ cacheEntity manifest.external $ PerspectRol manifestExternal
          { properties = Object.insert (unwrap filename) [ Value "test_example-update" ] manifestExternal.properties }
        otherInstallation <- newContext $ system <> "$PerspectivesSystem"
        unrelated <- newRole otherInstallation.context $ system <> "$PerspectivesSystem$ModelsInUse"
        linkRole unrelated publicVersion
        indexContext (system <> "$MySystem") otherInstallation.context
        modelToRemove <- toStable $ EnumeratedPropertyType $ system <> "$PerspectivesSystem$ModelsInUse$ModelToRemove"
        calls <- liftEffect $ Ref.new 0
        let
          updateModel :: Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit
          updateModel uris dependencies _ = do
            Transaction transaction <- AA.get
            target <- lift $ lookupVariableBinding "currentcontext"
            liftAff do
              equal [ "model://test.example#update@2.0" ] uris
              equal [ "false" ] dependencies
              equal userType transaction.authoringRole
              equal (Just [ unwrap installation.context ]) target
            lift $ indexContext (system <> "$MySystem") otherInstallation.context
            liftEffect $ Ref.modify_ (_ + 1) calls
        void $ pure $ hiddenFunctionInsert "model://perspectives.domains#Couchdb$UpdateModel" (unsafeCoerce updateModel) 2 Three.True true
        result <- try $ for_ [ authorType, visitor ] \subject -> withFrame do
          linkRole installed publicPreviousVersion
          indexContext (system <> "$MySystem") installation.context
          addBinding "currentcontext" [ unwrap manifest.context ]
          perspectives <- perspectivesOfRoleType subject
          case mapMaybe (getActionFromUnqualifiedName "UpdateModel") perspectives of
            [ Action { qfd: action } ] -> do
              update <- compileActionEffectWith compileAssignmentFromRole action subject Nothing
              runMonadPerspectivesTransaction' doNotShareWithPeers subject $ update versionRef
            _ -> liftAff $ assert "Expected exactly one UpdateModel action" false
          actualBinding <- binding_ installed
          actualVersion <- installed ##= getProperty modelToRemove
          unrelatedBinding <- binding_ unrelated
          unrelatedVersion <- unrelated ##= getProperty modelToRemove
          liftAff do
            equal (Just publicVersion) actualBinding
            equal [ Value "model://test.example#update@2.0" ] actualVersion
            equal (Just publicVersion) unrelatedBinding
            equal [] unrelatedVersion
        addExternalFunctionForModule "model://perspectives.domains#Couchdb"
        either throwError pure result
        callCount <- liftEffect $ Ref.read calls
        liftAff $ equal 2 callCount
        author <- getPerspectivesUser
        proof <- findPropertyProvenance author userType installed modelToRemove [ SetPropertyValue ]
        case proof of
          Just provenance -> do
            liftAff do
              equal user provenance.subjectInstance
              equal installation.context provenance.evaluationContext
              equal installed provenance.objectInstance
            modify \state -> state { perspectivesUser = PerspectivesUser "def:#receiving-peer" }
            checked <- checkPropertyProvenance author userType installed modelToRemove SetPropertyValue provenance
            modify \state -> state { perspectivesUser = author }
            liftAff $ equal (Right unit) checked
          Nothing -> liftAff $ assert "Expected installation-owned update provenance" false
        for_ [ authorType, visitor ] \subject -> do
          manifestProof <- findPropertyProvenance author subject installed modelToRemove [ SetPropertyValue ]
          liftAff $ assert "Manifest roles must no longer authorize installation bookkeeping" $ not $ isJust manifestProof
        unrelatedProof <- findPropertyProvenance author userType unrelated modelToRemove [ SetPropertyValue ]
        liftAff $ assert "The installation User must not authorize another installation's bookkeeping" $ not $ isJust unrelatedProof
