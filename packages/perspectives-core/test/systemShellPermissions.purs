module Test.SystemShellPermissions where

import Prelude

import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.Error.Class (throwError)
import Data.Array (find, length)
import Data.Either (Either(..))
import Data.Foldable (any, for_)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), contains)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, error)
import Effect.Aff.AVar as AffAVar
import Effect.Aff.Class (liftAff)
import Effect.AVar as AVar
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Foreign (Foreign, unsafeToForeign)
import Node.Encoding (Encoding(..))
import Node.FS.Aff (readTextFile)
import Perspectives.Api (dispatchOnRequest)
import Perspectives.ApiTypes (PropertySerialization(..), RequestType(..), RolSerialization(..))
import Perspectives.CoreTypes ((##=), (##>), (##>>))
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Instances.Builders (createAndAddRoleInstance_)
import Perspectives.Instances.ObjectGetters (binding, context, getProperty)
import Perspectives.ModelDependencies as DEP
import Perspectives.Names (getMySystem)
import Perspectives.Persistent (tryGetPerspectRol)
import Perspectives.PerspectivesState (defaultRuntimeOptions)
import Perspectives.Query.UnsafeCompiler (getPropertyFromTelescope, getRoleInstances)
import Perspectives.Representation.ExplicitSet (ExplicitSet(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.Perspective (Perspective, perspectiveSupportsPropertyWithOneofVerbs, perspectiveSupportsRoleVerb)
import Perspectives.Representation.TypeIdentifiers (EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..))
import Perspectives.Representation.Verbs (PropertyVerb(..), RoleVerb(..))
import Perspectives.Representation.Verbs as Verbs
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, runMonadPerspectivesTransaction')
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..))
import Perspectives.Sidecar.StableIdMapping (fromLocalModels, loadStableMapping)
import Perspectives.TypePersistence.LoadArc (loadCompileAndStoreArcFile_)
import Perspectives.TypePersistence.PerspectiveSerialisation (perspectiveForContextAndUser)
import Simple.JSON (read, readJSON)
import Test.ModelFileCompilation (snapshotDirectory)
import Test.PDRInstance (noBus, testPouchdbUser, withPDRCached)
import Test.PDRInstance.Types (runInPDR)
import Test.TransactionQueue (requestRecord)
import Test.Unit (test)
import Test.Unit.Assert (assert, equal)
import Test.Unit.Main (runTest)

main :: Effect Unit
main = runTest $ test "System shell permissions preserve identity editing and isolate local bookkeeping" do
  source <- readTextFile UTF8 "src/model/systemmodels/perspectivesSysteem@7.0.arc"
  withPDRCached (testPouchdbUser "alice") defaultRuntimeOptions Nothing noBus snapshotDirectory \pdr -> do
    result <- runInPDR pdr do
      mapping <- loadStableMapping (ModelUri "model://perspectives.domains#tiodn6tcyc") fromLocalModels >>= case _ of
        Nothing -> throwError $ error "System stable-id mapping is required in the regression snapshot."
        Just installedMapping -> pure installedMapping
      runMonadPerspectivesTransaction' doNotShareWithPeers (ENR $ EnumeratedRoleType DEP.sysUser)
        (loadCompileAndStoreArcFile_ (ModelUri "model://perspectives.domains#tiodn6tcyc@7.0") source true "tiodn6tcyc" "model://perspectives.domains#System@7.0" Nothing (Just mapping))
    case result of
      Left errors -> assert ("System compilation failed: " <> show errors) false
      Right (Tuple (DomeinFile df) _) -> do
        user <- require "User" (\r -> unwrap (unwrap r).readableName == system <> "$PerspectivesSystem$User") $ Object.values df.enumeratedRoles
        installer <- require "Installer" (\r -> unwrap (unwrap r).readableName == system <> "$PerspectivesSystem$Installer") $ Object.values df.enumeratedRoles
        shell <- require "WWWUser" (\r -> unwrap (unwrap r).readableName == system <> "$PerspectivesSystem$WWWUser") $ Object.values df.enumeratedRoles
        me <- require "Me" (\r -> unwrap (unwrap r).readableName == system <> "$SocialEnvironment$Me") $ Object.values df.calculatedRoles
        upgrader <- require "Upgrader" (\r -> unwrap (unwrap r).readableName == system <> "$Upgrader") $ Object.values df.calculatedRoles
        initializer <- require "Initializer" (\r -> unwrap (unwrap r).readableName == system <> "$TheWorld$Initializer") $ Object.values df.calculatedRoles
        hasKey <- require "HasKey" (\p -> unwrap (unwrap p).readableName == system <> "$UserWithHasKey$HasKey") $ Object.values df.enumeratedProperties
        let hasKeyProperty = ENP (unwrap hasKey).id
        assert "Upgrader must not retain the obsolete HasKey write or delete permission"
          $ not
          $ any
              (\p -> perspectiveSupportsPropertyWithOneofVerbs p hasKeyProperty (PSet [ SetPropertyValue, Verbs.DeleteProperty ]))
              (unwrap upgrader).perspectives
        keyAcquisition <- perspective "PerspectivesUsers" (unwrap initializer).perspectives
        assert "Initializer must retain normal HasKey acquisition" $
          perspectiveSupportsPropertyWithOneofVerbs keyAcquisition hasKeyProperty (PSet [ SetPropertyValue ])
        for_ [ "PublicKey", "TransportPublicKey" ] \name -> do
          property <- require name (\p -> unwrap (unwrap p).readableName == system <> "$Identifiable$" <> name) $ Object.values df.enumeratedProperties
          assert ("Initializer must still initialize " <> name) $
            perspectiveSupportsPropertyWithOneofVerbs keyAcquisition (ENP (unwrap property).id) (PSet [ SetPropertyValue ])
        upgradeHook <- perspective "SystemDataUpgrade" (unwrap upgrader).perspectives
        lastHandled <- require "LastHandledUpgrade" (\p -> unwrap (unwrap p).readableName == system <> "$SystemDataUpgrade$LastHandledUpgrade") $ Object.values df.enumeratedProperties
        assert "Upgrader must retain the general upgrade hook" $
          perspectiveSupportsPropertyWithOneofVerbs upgradeHook (ENP (unwrap lastHandled).id) (PSet [ SetPropertyValue ])
        let
          userPerspectives = (unwrap user).perspectives
          shellPerspectives = (unwrap shell).perspectives
        globalHook <- perspective "GlobalUpgradeHook" userPerspectives
        for_ [ Create, Fill ] \verb ->
          assert ("User must retain upgrade-hook construction: " <> show verb) $
            perspectiveSupportsRoleVerb globalHook verb
        assert "User must still read the upgrade marker" $
          perspectiveSupportsPropertyWithOneofVerbs globalHook (ENP (unwrap lastHandled).id) (PSet [ Consult ])
        assert "User must not manually write the upgrade marker"
          $ not
          $ perspectiveSupportsPropertyWithOneofVerbs globalHook (ENP (unwrap lastHandled).id) (PSet [ SetPropertyValue ])
        assert "Installer must not retain ModelsInUse authority"
          $ not
          $ any (\p -> (unwrap p).displayName == "ModelsInUse") (unwrap installer).perspectives
        registration <- perspective "ModelsInUse" userPerspectives
        for_ [ Create, CreateAndFill, Fill ] \verb ->
          assert ("User must register installed models: " <> show verb) $ perspectiveSupportsRoleVerb registration verb
        for_ [ "InstalledPatch", "InstalledBuild", "ModelToRemove" ] \name -> do
          property <- require name (\p -> unwrap (unwrap p).readableName == system <> "$PerspectivesSystem$ModelsInUse$" <> name) $ Object.values df.enumeratedProperties
          assert ("User must initialize installation metadata: " <> name) $
            perspectiveSupportsPropertyWithOneofVerbs registration (ENP (unwrap property).id) (PSet [ SetPropertyValue ])
        for_ [ "ItemsOnClipboard", "SelectedClipboardItem", "RecentContexts" ] \name ->
          assert ("User must not retain " <> name) $ not $ any (\p -> (unwrap p).displayName == name) userPerspectives
        clipboard <- perspective "ItemsOnClipboard" shellPerspectives
        for_ [ Create, Fill, Remove, Delete ] \verb ->
          assert ("WWWUser must manage clipboard roles: " <> show verb) $ perspectiveSupportsRoleVerb clipboard verb
        for_ [ "Selected", "ClipboardData" ] \name -> do
          property <- require name (\p -> unwrap (unwrap p).readableName == system <> "$PerspectivesSystem$ItemsOnClipboard$" <> name) $ Object.values df.enumeratedProperties
          for_ [ Consult, SetPropertyValue ] \verb ->
            assert ("WWWUser must access clipboard " <> name <> ": " <> show verb) $
              perspectiveSupportsPropertyWithOneofVerbs clipboard (ENP (unwrap property).id) (PSet [ verb ])
        history <- perspective "RecentContexts" shellPerspectives
        for_ [ CreateAndFill, Remove, Delete ] \verb ->
          assert ("WWWUser must manage history roles: " <> show verb) $ perspectiveSupportsRoleVerb history verb
        timestamp <- require "LastShownOnScreen" (\p -> unwrap (unwrap p).readableName == system <> "$PerspectivesSystem$RecentContexts$LastShownOnScreen") $ Object.values df.enumeratedProperties
        for_ [ Consult, SetPropertyValue ] \verb ->
          assert ("WWWUser must access history timestamps: " <> show verb) $
            perspectiveSupportsPropertyWithOneofVerbs history (ENP (unwrap timestamp).id) (PSet [ verb ])
        for_ [ "FirstName", "LastName" ] \name -> do
          property <- require name (\p -> unwrap (unwrap p).readableName == system <> "$Identifiable$" <> name) $ Object.values df.enumeratedProperties
          let propertyType = ENP (unwrap property).id
          for_ [ "Contacts", "ActiveContacts" ] \contactRole -> do
            contacts <- perspective contactRole userPerspectives
            assert ("Contact " <> name <> " must remain readable") $
              perspectiveSupportsPropertyWithOneofVerbs contacts propertyType (PSet [ Consult ])
            assert ("Contact " <> name <> " must not be editable through " <> contactRole)
              $ not
              $ perspectiveSupportsPropertyWithOneofVerbs contacts propertyType (PSet [ SetPropertyValue ])
          self <- perspective "Me" (unwrap me).perspectives
          assert ("Self-identity " <> name <> " must remain editable as Me") $
            perspectiveSupportsPropertyWithOneofVerbs self propertyType (PSet [ SetPropertyValue ])
          shellSelf <- perspective "User" shellPerspectives
          assert ("WWWUser must still read self-identity " <> name) $
            perspectiveSupportsPropertyWithOneofVerbs shellSelf propertyType (PSet [ Consult ])
          assert ("WWWUser must not write self-identity " <> name)
            $ not
            $ perspectiveSupportsPropertyWithOneofVerbs shellSelf propertyType (PSet [ SetPropertyValue ])
          others <- perspective "OtherPersons" (unwrap me).perspectives
          assert ("NonPerspectivesUsers " <> name <> " must remain editable") $
            perspectiveSupportsPropertyWithOneofVerbs others propertyType (PSet [ SetPropertyValue ])
        userSelf <- perspective "User" userPerspectives
        for_ [ "FirstName", "LastName", "PublicKey" ] \name -> do
          property <- require name (\p -> unwrap (unwrap p).readableName == system <> "$Identifiable$" <> name) $ Object.values df.enumeratedProperties
          assert ("User must not retain shared-identity write authority for " <> name)
            $ not
            $ perspectiveSupportsPropertyWithOneofVerbs userSelf (ENP (unwrap property).id) (PSet [ SetPropertyValue ])
        for_ [ "BackupAutomatically", "StoreDataRemotely" ] \name -> do
          property <- require name (\p -> unwrap (unwrap p).readableName == system <> "$PerspectivesSystem$User$" <> name) $ Object.values df.enumeratedProperties
          assert ("User must retain installation settings authority for " <> name) $
            perspectiveSupportsPropertyWithOneofVerbs userSelf (ENP (unwrap property).id) (PSet [ SetPropertyValue ])
        runInPDR pdr do
          warnings <- gets _.warnings
          liftAff $ assert "WWWUser must not produce an installation-context warning for identity writes"
            $ not
            $ any
                (\w -> contains (Pattern "PropertyProvenanceInstallationContext") (w.message <> w.error) && contains (Pattern "$WWWUser'") (w.message <> w.error))
                warnings
          liftAff $ assert "User must not produce an installation-context warning for shared-identity writes"
            $ not
            $ any
                (\w -> contains (Pattern "PropertyProvenanceInstallationContext") (w.message <> w.error) && contains (Pattern "through perspective 'User'") (w.message <> w.error))
                warnings
          liftAff $ assert "The retired HasKey migration must not produce binding-provenance warnings"
            $ not
            $ any
                (\w -> contains (Pattern "PropertyProvenanceBindingUnverifiable") (w.message <> w.error) && contains (Pattern "HasKey") (w.message <> w.error))
                warnings
          for_ [ "ItemsOnClipboard", "RecentContexts", "Contacts", "ActiveContacts", "ModelsInUse", "GlobalUpgradeHook" ] \name ->
            liftAff $ assert ("No installation-context warning should remain for " <> name)
              $ not
              $ any
                  (\w -> contains (Pattern "PropertyProvenanceInstallationContext") (w.message <> w.error) && contains (Pattern ("perspective '" <> name <> "'")) (w.message <> w.error))
                  warnings
          systemId <- getMySystem
          let
            sourceRole = RoleInstance $ systemId <> "$External"
            actor = ENR $ EnumeratedRoleType DEP.wwwUser
            addItem filler = runMonadPerspectivesTransaction' doNotShareWithPeers actor $
              createAndAddRoleInstance_ (EnumeratedRoleType DEP.itemsOnClipboard) systemId
                ( RolSerialization
                    { id: Nothing
                    , properties: PropertySerialization $ Object.singleton DEP.itemOnClipboardSelected [ "true" ]
                    , binding: Just $ unwrap filler
                    }
                )
                false
          userRole <- (ContextInstance systemId) ##> getRoleInstances (ENR $ EnumeratedRoleType DEP.sysUser)
          case userRole of
            Nothing -> liftAff $ assert "Snapshot must have a User role" false
            Just userInstance -> do
              identity <- userInstance ##>> binding
              identityContext <- identity ##>> context
              let selfType = CR (unwrap me).id
              selfPerspectives <- identityContext ##= perspectiveForContextAndUser identity selfType selfType
              liftAff do
                assert "Identity editing must not use the installation context" $ identityContext /= ContextInstance systemId
                equal 1 (length selfPerspectives)
                for_ selfPerspectives \serialized ->
                  case readJSON (unwrap serialized) of
                    Left errors -> assert ("Invalid identity perspective: " <> show errors) false
                    Right (self :: { userRoleType :: String, contextInstance :: String, roleInstances :: Object.Object { roleId :: String } }) -> do
                      equal (unwrap (unwrap me).id) self.userRoleType
                      equal (unwrap identityContext) self.contextInstance
                      equal [ unwrap identity ] (map _.roleId (Object.values self.roleInstances))
              for_ [ "FirstName", "LastName" ] \name -> do
                property <- liftAff $ require name (\p -> unwrap (unwrap p).readableName == system <> "$Identifiable$" <> name) $ Object.values df.enumeratedProperties
                completed <- liftEffect AVar.empty
                response <- liftEffect AVar.empty
                dispatchOnRequest $ (requestRecord SetProperty 2 completed)
                  { subject = unwrap identity
                  , predicate = unwrap (unwrap property).id
                  , object = "Self-edited " <> name
                  , authoringRole = Just $ unwrap (unwrap me).id
                  , reactStateSetter = Just $ unsafeToForeign \value -> void $ AVar.tryPut (value :: Foreign) response
                  }
                result <- liftAff $ AffAVar.take response
                liftAff $ case read result of
                  Left errors -> assert ("Invalid identity-write response: " <> show errors) false
                  Right (value :: { responseType :: String, error :: Maybe String }) ->
                    assert ("Identity write failed: " <> show value.error) $ value.responseType == "APIresult"
                values <- identity ##= getPropertyFromTelescope (unwrap property).id
                liftAff $ equal [ Value ("Self-edited " <> name) ] values
              firstItem <- addItem sourceRole
              secondItem <- addItem userInstance
              previousSelection <- firstItem ##= getProperty (EnumeratedPropertyType DEP.itemOnClipboardSelected)
              newSelection <- secondItem ##= getProperty (EnumeratedPropertyType DEP.itemOnClipboardSelected)
              liftAff do
                equal [ Value "false" ] previousSelection
                equal [ Value "true" ] newSelection
              completed <- liftEffect AVar.empty
              dispatchOnRequest $ (requestRecord RemoveRoleFromClipboard 1 completed) { subject = unwrap sourceRole }
              remainingItem <- tryGetPerspectRol firstItem
              remainingSource <- tryGetPerspectRol sourceRole
              remainingOtherItem <- tryGetPerspectRol secondItem
              liftAff do
                assert "Removing a copied role must remove its clipboard entry" $ isNothing remainingItem
                assert "Removing a clipboard entry must preserve the copied role" $ isJust remainingSource
                assert "Removing a clipboard entry must preserve the other entries" $ isJust remainingOtherItem

system :: String
system = "model://perspectives.domains#System"

require :: forall a. String -> (a -> Boolean) -> Array a -> Aff a
require description predicate candidates = case find predicate candidates of
  Nothing -> throwError $ error ("Missing " <> description)
  Just found -> pure found

perspective :: String -> Array Perspective -> Aff Perspective
perspective name = require ("perspective " <> name) (\p -> (unwrap p).displayName == name)
