-- BEGIN LICENSE
-- Perspectives Distributed Runtime
-- SPDX-FileCopyrightText: 2024 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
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

-- | A 'data-upgrade' is a procedure that is carried out on stored data of an installation, in order to ensure
-- | that they can be handled by a new version of the PDR.

module Perspectives.DataUpgrade
  ( Entity(..)
  , PDRVersion
  , Upgrade
  , addFixingUpdates
  , addIsSystemModel
  , addSettingsType
  , addKamerNotificationAspect
  , getAllSideCars
  , indexedQueries
  , normalizeIndexedNames
  , normalizeTypes
  , removeSocialEnvironmentMeInstances
  , removeSocialMeIndexedRole
  , runDataUpgrades
  , runUpgrade
  , save
  , stadskamersSortedRoleTypes
  , updateModels0250
  , updateModels0254
  , updateModels0260
  , updateModels02611
  , updateModels0266
  , updateModels0267
  , updateModels0269
  ) where

import Prelude

import Control.Monad.AvarMonadAsk (gets)
import Control.Monad.Cont (lift)
import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader.Trans (runReaderT)
import Control.Monad.Writer (runWriterT)
import Data.Array (catMaybes, elemIndex, foldM, head, length, union)
import Data.Either (Either(..))
import Data.Foldable (for_, maximum)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromJust, isJust)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), Replacement(..), replace)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), fst)
import Effect.Aff.Class (liftAff)
import Effect.Class.Console (log)
import Effect.Exception (error)
import Foreign (unsafeToForeign)
import Foreign.Object (Object, empty, fromFoldable, lookup, toUnfoldable)
import IDBKeyVal (idbGet, idbSet)
import Main.RecompileBasicModels (UninterpretedDomeinFile(..), executeInTopologicalOrder, recompileModel)
import Partial.Unsafe (unsafePartial)
import Perspectives.ApiTypes (PropertySerialization(..), RolSerialization(..))
import Perspectives.Assignment.Update (cacheAndSave, setProperty)
import Perspectives.ContextAndRole (deleteContext_rolInContext, removeContext_rolInContext, rol_property)
import Perspectives.CoreTypes (MonadPerspectives, MonadPerspectivesTransaction, removeInternally, (##=))
import Perspectives.CoreTypes as CT
import Perspectives.Data.EncodableMap as EM
import Perspectives.DataUpgrade.AddContextKeyMigration (addContextKeyToDeltas)
import Perspectives.DataUpgrade.DeltaStoreKeyMigration (migrateDeltaStoreKeys)
import Perspectives.DataUpgrade.DeltasMigration (migrateDeltasToStore)
import Perspectives.DataUpgrade.PatchModels (patchModels)
import Perspectives.DataUpgrade.PatchModels.PDR030306 as PDR030306
import Perspectives.DataUpgrade.PatchModels.PDR3061 as PDR3061
import Perspectives.DataUpgrade.RecompileLocalModels (recompileLocalModel, recompileLocalModels)
import Perspectives.DataUpgrade.UpdateLocalModels (updateLocalModels)
import Perspectives.DependencyTracking.Array.Trans (runArrayT)
import Perspectives.DomeinCache (storeDomeinFileInCache, storeDomeinFileInCouchdbPreservingAttachments)
import Perspectives.DomeinFile (DomeinFile(..))
import Perspectives.Error.Pretty (renderMultiplePerspectivesErrors)
import Perspectives.ErrorLogging (logPerspectivesError)
import Perspectives.Extern.Couchdb (addModelToLocalStore, contextInstancesOfType, isInitialLoad, roleInstancesFromCouchdb, updateModel', updateModelForUpgrade, updateModel_)
import Perspectives.Extern.Utilities (isLowerVersion, nextRank, pdrVersion, rolesOfSameType)
import Perspectives.External.CoreModules (addAllExternalFunctions)
import Perspectives.Identifiers (buitenRol, splitTypeUri, unversionedModelUri)
import Perspectives.InstanceRepresentation (PerspectContext(..), PerspectRol(..))
import Perspectives.Instances.Builders (createAndAddRoleInstance)
import Perspectives.Instances.Combinators (filter)
import Perspectives.Instances.ObjectGetters (binding, getProperty, getUnlinkedRoleInstances)
import Perspectives.Instances.Values (PerspectivesFile, parsePerspectivesFile, writePerspectivesFile)
import Perspectives.ModelDependencies (filterValueProperty, identifiableLastName, indexedContext, indexedContextName, indexedRole, indexedRoleName, isSystemModel, mySocialEnvironment, repositoryRegistryModelName, rootName, settings, socialEnvironmentMe, socialEnvironmentPersons, startContexts, sysUser, systemModelName, theSystem)
import Perspectives.Names (getMySystem, lookupIndexedContext)
import Perspectives.Parsing.Arc.PhaseTwoDefs (toReadableDomeinFile, toStableDomeinFile)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (Keys(..), addDocument_, databaseInfo, deleteDocument, documentsInDatabase, includeDocs, resetViewIndex)
import Perspectives.Persistence.State (getSystemIdentifier)
import Perspectives.Persistent (entitiesDatabaseName, forceSaveContext, getDomeinFile, getPerspectContext, getPerspectRol, saveEntiteit_, saveMarkedResources, tryGetPerspectEntiteit, tryGetPerspectRol, tryRemoveEntiteit)
import Perspectives.Persistent.FromViews (getSafeViewOnDatabase)
import Perspectives.PerspectivesState (lookupModelUri, modelsDatabaseName, pushMessage, removeMessage, setModelUri)
import Perspectives.Query.UnsafeCompiler (getPropertyValues, getRoleInstances)
import Perspectives.Representation.Class.Identifiable (identifier)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (ContextType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..))
import Perspectives.RunMonadPerspectivesTransaction (runMonadPerspectivesTransaction')
import Perspectives.SetupCouchdb (setContext2RoleView, setContextView, setCredentialsView, setFilled2FillerView, setFiller2FilledView, setFilterValueView, setRole2ContextView, setRoleFromContextView, setRoleView)
import Perspectives.SetupUser (setupInvertedQueryDatabase)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri(..), Readable, Stable)
import Perspectives.Sidecar.NormalizeTypeNames (fqn2tid, normalize, normalizeTypeNames)
import Perspectives.Sidecar.StableIdMapping (StableIdMapping, fromRepository, loadStableMapping, lookupContextIndividualId, lookupRoleIndividualId)
import Perspectives.Sidecar.ToStable (toStable)
import Perspectives.UnschemedIdentifiers (unschemeRoleInstance)
import Simple.JSON (read)
import Simple.JSON as JSON
import Unsafe.Coerce (unsafeCoerce)

type PDRVersion = String

type Upgrade = Unit -> MonadPerspectives Unit

runDataUpgrades :: MonadPerspectives Unit
runDataUpgrades = do
  -- Get the current PDR version
  mcurrentVersion <- liftAff $ idbGet "CurrentPDRVersion"
  (installedVersion :: String) <- case mcurrentVersion of
    Just installedVersion -> pure (unsafeCoerce installedVersion)
    Nothing -> do
      -- This mechanism was introduced during development of version 0.25.
      -- Installations existing prior to 0.25 will be brought to heel with these instructions.
      liftAff $ idbSet "CurrentPDRVersion" (unsafeToForeign "0.24")
      pure "0.24"

  ----------------------------------------------------------------------------------------
  -- NOTE ON PATCHING.
  -- A 'patch' actually is a complete model source text, with some modifications.
  -- As the PDR that executes upgrades is always the most recent version, it expects the latest syntax.
  -- Comment out any older patches!
  -- NOTE ON UPDATING MODELS
  -- Similar reasoning holds for updating models. The latest (recommended) version is fetched and installed
  -- locally. This obviously has to happen only once for a model.
  ----------------------------------------------------------------------------------------
  runUpgrade installedVersion "0.24.1" addFixingUpdates
  runUpgrade installedVersion "0.24.2" indexedQueries
  -- runUpgrade installedVersion "0.25.0" updateModels0250
  -- runUpgrade installedVersion "0.25.2" 
  --   (do 
  --     patchModels PDR2501.replacements
  --     void recompileLocalModels)
  -- runUpgrade installedVersion "0.25.3" 
  --   (do 
  --     patchModels PDR2503.replacements
  --     void recompileLocalModels)
  -- runUpgrade installedVersion "0.25.4" updateModels0254
  -- runUpgrade installedVersion "0.25.5" 
  --   (do 
  --     patchModels PDR2505.replacements
  --     void recompileLocalModels)
  -- runUpgrade installedVersion "0.25.6" 
  --   (void recompileLocalModels)
  runUpgrade installedVersion "0.26.0"
    \_ -> do
      updateModels0260 unit
      void recompileLocalModels
  runUpgrade installedVersion "0.26.3"
    (\_ -> void recompileLocalModels)
  runUpgrade installedVersion "0.26.5"
    (\_ -> void recompileLocalModels)
  -- As 0.26.7 upgrade performs the same actions as 0.26.6 (and more), it is no longer necessary to perform updateModels0266.
  -- runUpgrade installedVersion "0.26.6"
  --   updateModels0266
  runUpgrade installedVersion "0.26.7"
    updateModels0267
  runUpgrade installedVersion "0.26.9"
    ( \_ -> do
        updateModels0269 unit
        addIsSystemModel unit
        addSettingsType unit
    -- Add IsSystemModel to various models.
    )
  runUpgrade installedVersion "0.26.10"
    ( \_ -> do
        -- Add IsSystemModel to various models.
        addIsSystemModel unit
        -- Add SettingsType to the system model.
        addSettingsType unit
    )

  runUpgrade installedVersion "0.26.11"
    ( \_ -> do
        -- We reload the libraries. They now have translations. 
        -- This prevents the non-critical error messages on startup.
        updateModels02611 unit
    )

  runUpgrade installedVersion "3.0.6"
    ( \_ -> do
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@3.0"
        addSettingsType unit
    )

  runUpgrade installedVersion "3.0.7"
    (\_ -> void recompileLocalModels)

  runUpgrade installedVersion "3.0.8"
    ( \_ -> do
        -- Add IsSystemModel to various models.
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@3.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#CouchdbManagement@8.0"
    )

  runUpgrade installedVersion "3.0.9"
    ( \_ -> do
        -- Add IsSystemModel to various models.
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@3.0"
            void $ createAndAddRoleInstance
              (EnumeratedRoleType $ systemModelName <> "$SystemDataUpgrade")
              "def:#perspectives_domains-System_modelRootContext"
              (RolSerialization { id: Nothing, properties: PropertySerialization empty, binding: Nothing })
            system <- lift getMySystem
            void $ createAndAddRoleInstance
              (EnumeratedRoleType $ theSystem <> "$SystemDataUpgrade")
              system
              (RolSerialization { id: Nothing, properties: PropertySerialization empty, binding: Nothing })
    )

  runUpgrade installedVersion "3.0.11"
    ( \_ -> do
        -- Add IsSystemModel to various models.
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@3.0"
    )

  runUpgrade installedVersion "3.0.39"
    ( \_ -> do
        normalizeTypes unit
        normalizeIndexedNames unit
    )

  runUpgrade installedVersion "3.0.48" normalizeLocalDomeinFiles

  -- runUpgrade installedVersion "3.0.59"
  --   ( \_ -> do
  --       fixDatabaseInPerspectivesFiles unit
  --   )

  runUpgrade installedVersion "3.0.60"
    ( \_ -> do
        addToStableIndexedRolesToModels unit
        void recompileLocalModels
    )

  runUpgrade installedVersion "3.0.61"
    ( \_ -> do
        patchModels PDR3061.replacements
        void recompileLocalModels
    )

  runUpgrade installedVersion "3.0.64"
    ( \_ -> do
        void $ updateLocalModels
    )

  runUpgrade installedVersion "3.0.74"
    ( \_ -> do
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            -- "false" means: do not update dependencies.
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.1"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#BodiesWithAccounts@5.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#CouchdbManagement@12.1"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#BrokerServices@6.1"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Introduction@1.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Disconnect@1.1"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#SharedFileServices@4.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#HyperContext@1.0"
    )

  runUpgrade installedVersion "3.0.78"
    ( \_ -> do
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.2"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#CouchdbManagement@12.2"
            addModelToLocalStore (ModelUri repositoryRegistryModelName) isInitialLoad
    )

  -- Migrate deltas from old embedded format to the new DeltaStore.
  -- This creates the DeltaStore and ResourceVersionStore databases (via databaseInfo)
  -- and populates them from the entity data.
  -- No transaction needed: old SignedDeltas are preserved as-is (not re-signed).
  runUpgrade installedVersion "3.1.0"
    ( \_ -> do
        -- Ensure the DeltaStore and ResourceVersionStore databases exist.
        sysId <- getSystemIdentifier
        void $ databaseInfo (sysId <> "_deltastore")
        void $ databaseInfo (sysId <> "_resourceversions")
        -- Run the migration (reads old delta fields, stores them in DeltaStore, re-saves entities).
        migrateDeltasToStore
    )

  runUpgrade installedVersion "3.1.1"
    ( \_ -> do
        -- Rebuild all entity views whose definitions have changed
        -- (proxy checks for role/context documents).
        db <- entitiesDatabaseName
        setRoleView db
        setRoleFromContextView db
        setFiller2FilledView db
        setFilled2FillerView db
        setContext2RoleView db
        setRole2ContextView db
        setContextView db
        setCredentialsView db
    )

  -- Migrate DeltaStore and ResourceVersionStore document IDs from old
  -- URL-unsafe format (containing def:#, model://, etc.) to the new
  -- safe format produced by safeKey. This also re-runs the original
  -- delta migration with the new (safe) key scheme.
  runUpgrade installedVersion "3.1.2"
    ( \_ -> do
        migrateDeltaStoreKeys
    )

  runUpgrade installedVersion "3.1.4"
    ( \_ -> do
        removeSocialEnvironmentMeInstances unit
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            -- The upgrade in System set the UserWithHasKey$HasKey property to true for me >> binding.
            -- It also removes PerspectivesUsers$HasKey from me >> binding.
            -- We have moved the HasKey property from PerspectivesUsers to the aspect UserWithHasKey.
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.3"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#BrokerServices@6.1"
    )

  runUpgrade installedVersion "3.1.5"
    ( \_ -> do
        removeSocialMeIndexedRole unit
    )

  -- Populate the contextKey field on ContextDelta records in the DeltaStore.
  -- Before 3.2.0, contextKey was absent (Nothing); this upgrade fills it in
  -- so that getDeltasForContextKey can filter without deserialising signedDelta.
  runUpgrade installedVersion "3.2.0"
    ( \_ -> do
        addContextKeyToDeltas unit
    )

  runUpgrade installedVersion "3.3.2"
    ( \_ -> do
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            -- This adds the facet RoleWithFilter.
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.3"
            -- We need to set the FilterValue property for the RoleWithFilter aspect on each Persons instance, so that the typeaheadfiller widget can filter by last name.
            msocEnv <- lift $ lookupIndexedContext mySocialEnvironment
            case msocEnv of
              Just socEnv -> do
                persons <- lift (socEnv ##= getUnlinkedRoleInstances (EnumeratedRoleType socialEnvironmentPersons))
                for_ persons \person -> do
                  lastName <- lift (person ##= getPropertyValues (ENP $ EnumeratedPropertyType identifiableLastName))
                  setProperty [ person ] (EnumeratedPropertyType filterValueProperty) Nothing lastName
              Nothing -> logPerspectivesError (Custom "Could not find mySocialEnvironment during data upgrade to 3.3.0; cannot set FilterValue for RoleWithFilter aspect.")
        -- Set the new view through Pouchdb.
        entitiesDatabaseName >>= setFilterValueView
    )

  runUpgrade installedVersion "3.3.3"
    ( \_ -> void recompileLocalModels
    )

  runUpgrade installedVersion "3.3.4"
    migrateLegacySystemUserIdentifier

  runUpgrade installedVersion "3.3.5"
    ( \_ -> do
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          do
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Parsing@3.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Sensor@3.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Files@3.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#RabbitMQ@2.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Utilities@3.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Serialise@3.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Couchdb@4.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.3"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#RepositoryRegistry@1.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#BodiesWithAccounts@5.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#CouchdbManagement@12.2"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#HyperContext@1.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Disconnect@1.1"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#BrokerServices@6.1"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#SharedFileServices@4.0"
            updateModelForUpgrade $ ModelUri "model://perspectives.domains#Introduction@1.0"

    )

  runUpgrade installedVersion "3.3.8"
    ( \_ -> do
        -- patch the System model to use the new syntax to remove a filler.
        setModelUri (ModelUri "model://perspectives.domains#System@6.3") (ModelUri "model://perspectives.domains#tiodn6tcyc")
        patchModels PDR030306.replacements
        void $ recompileLocalModel (ModelUri "model://perspectives.domains#System")
    )

  runUpgrade installedVersion "3.3.9"
    ( \_ ->
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          (updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.3")
    )

  runUpgrade installedVersion "3.3.10"
    ( \_ ->
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          ( do
              updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@6.3"
              updateModelForUpgrade $ ModelUri "model://perspectives.domains#CouchdbManagement@12.4"
              updateModelForUpgrade $ ModelUri "model://joopringelberg.nl#StadsKamers@5.0"
          )
    )

  runUpgrade installedVersion "3.3.12"
    ( \_ ->
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          (updateModelForUpgrade $ ModelUri "model://perspectives.domains#CouchdbManagement@12.4")
    )

  runUpgrade installedVersion "3.3.13"
    ( \_ ->
        runMonadPerspectivesTransaction'
          false
          (ENR $ EnumeratedRoleType sysUser)
          ( do
              updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@7.0"
              updateModelForUpgrade $ ModelUri "model://perspectives.domains#ModelTestGroups@1.0"
          )
    )

  runUpgrade installedVersion "3.3.14"
    ( \_ -> do
        runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) do
          for_
            [ "model://perspectives.domains#Parsing@3.0"
            , "model://perspectives.domains#Sensor@3.0"
            , "model://perspectives.domains#Files@3.0"
            , "model://perspectives.domains#RabbitMQ@2.0"
            , "model://perspectives.domains#Utilities@3.0"
            , "model://perspectives.domains#Serialise@3.0"
            , "model://perspectives.domains#Couchdb@4.0"
            , "model://perspectives.domains#System@7.0"
            , "model://perspectives.domains#RepositoryRegistry@1.0"
            , "model://perspectives.domains#BodiesWithAccounts@5.0"
            , "model://perspectives.domains#CouchdbManagement@12.4"
            , "model://perspectives.domains#HyperContext@1.0"
            , "model://perspectives.domains#Disconnect@1.1"
            , "model://perspectives.domains#BrokerServices@7.0"
            , "model://perspectives.domains#SharedFileServices@4.0"
            , "model://perspectives.domains#Introduction@1.0"
            , "model://perspectives.domains#HelpLib@1.0"
            , "model://perspectives.domains#HelpProject@3.0"
            , "model://perspectives.domains#ModelTestGroups@1.0"
            , "model://joopringelberg.nl#Stadskamers@7.0"
            ]
            (updateModelForUpgrade <<< ModelUri)
        addKamerNotificationAspect
    )

  runUpgrade installedVersion "3.3.17" migrateStadskamersSortedRoles

  log ("Data upgrades complete. Current version: " <> pdrVersion)
  -- Add new upgrades above this line and provide the pdr version number in which they were introduced.

  ----------------------------------------------------------------------------------------
  ------- SET CURRENT VERSION
  ----------------------------------------------------------------------------------------
  if installedVersion `isLowerVersion` pdrVersion then liftAff $ idbSet "CurrentPDRVersion" (unsafeToForeign pdrVersion)
  else pure unit

-- Adapt and use this function until the upgrade mechanism is fully implemented. It is called at every system startup, and can be used to patch models, recompile them, etc.
atEverySystemStartup :: MonadPerspectives Unit
atEverySystemStartup = do
  -- patch the System model to use the new syntax to remove a filler.
  setModelUri (ModelUri "model://perspectives.domains#System@6.3") (ModelUri "model://perspectives.domains#tiodn6tcyc")
  patchModels PDR030306.replacements
  void $ recompileLocalModel (ModelUri "model://perspectives.domains#System")

----------------------------------------------------------------------------------------
---- RUN UPGRADE
----------------------------------------------------------------------------------------
-- | Runs the upgrade iff
-- |    * the currently installed PDR  version is lower than the upgradeVersion argument
-- |    * AND
-- |    * the upgradeVersion argument is lower than or equal to the package version (pdrVersion: the version in package.json)
runUpgrade :: PDRVersion -> PDRVersion -> Upgrade -> MonadPerspectives Unit
runUpgrade installedVersion upgradeVersion upgrade =
  if
    isLowerVersion installedVersion upgradeVersion &&
      (isLowerVersion upgradeVersion pdrVersion || upgradeVersion == pdrVersion)
  -- Run the upgrade
  then do
    log ("Running upgrade to version " <> upgradeVersion)
    pushMessage ("Upgrading to PDR version " <> upgradeVersion)
    upgrade unit
    removeMessage ("Upgrading to PDR version " <> upgradeVersion)
  else pure unit

----------------------------------------------------------------------------------------
---- SPECIFIC UPGRADES
----------------------------------------------------------------------------------------

addFixingUpdates :: Unit -> MonadPerspectives Unit
addFixingUpdates _ = do
  db <- entitiesDatabaseName
  setFiller2FilledView db
  setFilled2FillerView db
  setContext2RoleView db
  setRole2ContextView db

indexedQueries :: Unit -> MonadPerspectives Unit
indexedQueries _ = do
  addAllExternalFunctions
  sysId <- getSystemIdentifier
  -- Create the indexedQueries database
  void $ databaseInfo $ sysId <> "_invertedqueries"
  -- set all the views
  setupInvertedQueryDatabase
  -- Fix the source of model:System
  (DomeinFile dfr) <- getDomeinFile (ModelUri "model://perspectives.domains#System")
  void $ saveEntiteit_ (ModelUri "model://perspectives.domains#System")
    (DomeinFile dfr { arc = replace (Pattern "    state InitMe = not exists Me") (Replacement "\n    external \n      aspect sys:RootContext$External\n    state InitMe = not exists Me") dfr.arc })
  -- recompile local models.
  modelsDb <- modelsDatabaseName
  { rows: allModels } <- documentsInDatabase modelsDb includeDocs
  -- As doc is still uninterpreted, we can only rely on the rows.id member of the PouchdbAllDocs record. These, however, are DomeinFileIdentifiers.
  -- We do not have a useful test on the form of such identifiers.
  uninterpretedDomeinFiles <- for allModels \({ id, doc }) -> case read <$> doc of
    Just (Left errs) -> (logPerspectivesError (Custom ("Cannot interpret model document as UninterpretedDomeinFile: '" <> id <> "' " <> show errs))) *> pure Nothing
    Nothing -> logPerspectivesError (Custom ("No document retrieved for model '" <> id <> "'.")) *> pure Nothing
    Just (Right (df :: UninterpretedDomeinFile)) -> pure $ Just df
  r <- runMonadPerspectivesTransaction'
    false
    (ENR $ EnumeratedRoleType sysUser)
    (runExceptT (executeInTopologicalOrder (catMaybes uninterpretedDomeinFiles) recompileModel))
  case r of
    Left errors -> do
      rendered <- renderMultiplePerspectivesErrors errors
      logPerspectivesError (Custom ("recompileLocalModels: " <> rendered))
    Right success -> saveMarkedResources

updateModels0250 :: Upgrade
updateModels0250 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#System@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BodiesWithAccounts@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#CouchdbManagement@2.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BrokerServices@3.0" ] [ "false" ] (RoleInstance "")

updateModels0254 :: Upgrade
updateModels0254 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#System@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#CouchdbManagement@2.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BrokerServices@3.0" ] [ "false" ] (RoleInstance "")

updateModels0260 :: Upgrade
updateModels0260 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#System@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BodiesWithAccounts@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#CouchdbManagement@3.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BrokerServices@3.0" ] [ "false" ] (RoleInstance "")

updateModels0266 :: Upgrade
updateModels0266 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#System@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#CouchdbManagement@6.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BrokerServices@3.0" ] [ "false" ] (RoleInstance "")

updateModels0267 :: Upgrade
updateModels0267 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#System@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BodiesWithAccounts@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#CouchdbManagement@6.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BrokerServices@3.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Disconnect@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#HyperContext@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Introduction@2.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#SharedFileServices@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#SimpleChat@1.0" ] [ "false" ] (RoleInstance "")

----------------------------------------------------------------------------------------
---- VERSION 0.26.8
----------------------------------------------------------------------------------------
updateModels0269 :: Upgrade
updateModels0269 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#System@3.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BodiesWithAccounts@2.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#CouchdbManagement@8.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#BrokerServices@4.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#HyperContext@2.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#SharedFileServices@2.0" ] [ "false" ] (RoleInstance "")

addIsSystemModel :: Upgrade
addIsSystemModel _ = do
  systemId <- getMySystem
  targets <- (ContextInstance systemId) ##= filter
    ((getRoleInstances (ENR $ EnumeratedRoleType startContexts)) >=> binding)
    ((getProperty (EnumeratedPropertyType rootName)) >=> \(Value name) -> pure $ isJust $ elemIndex name [ "My System", "Broker Services App", "Couchdb Management App", "Hypertext types", "Shared File Services App" ])
  runMonadPerspectivesTransaction'
    false
    (ENR $ EnumeratedRoleType sysUser)
    (for_ targets \roleInstance -> setProperty [ roleInstance ] (EnumeratedPropertyType isSystemModel) Nothing [ Value "true" ])

addSettingsType :: Upgrade
addSettingsType _ = do
  systemId <- getMySystem
  PerspectRol rec@{ allTypes } <- getPerspectRol (RoleInstance $ buitenRol systemId)
  cacheAndSave (RoleInstance $ buitenRol systemId) (PerspectRol rec { allTypes = [ (EnumeratedRoleType settings) ] `union` allTypes })
  saveMarkedResources

addKamerNotificationAspect :: MonadPerspectives Unit
addKamerNotificationAspect = do
  let
    model = ModelUri "model://joopringelberg.nl#Stadskamers"
    kamer = ContextType "model://joopringelberg.nl#Stadskamers$Kamer"
    notification = ContextType "model://perspectives.domains#System$ContextWithNotification"
  lookupModelUri model >>= case _ of
    Nothing -> log "Stadskamers is not installed; no Kamer instances to upgrade"
    Just stableModel -> do
      DomeinFile stadskamers <- getDomeinFile stableModel
      systemModel <- lookupModelUri (ModelUri "model://perspectives.domains#System") >>= case _ of
        Nothing -> throwError $ error "Cannot upgrade Kamer instances: System is not installed"
        Just uri -> getDomeinFile uri
      stableKamer <- case EM.lookup kamer stadskamers.toStableContextType of
        Nothing -> throwError $ error "Cannot upgrade Kamer instances: no stable mapping for Stadskamers$Kamer"
        Just ct -> pure ct
      stableNotification <- case EM.lookup notification (unwrap systemModel).toStableContextType of
        Nothing -> throwError $ error "Cannot upgrade Kamer instances: no stable mapping for System$ContextWithNotification"
        Just ct -> pure ct
      contexts <- contextInstancesOfType stableKamer
      for_ contexts \contextId -> do
        PerspectContext context <- getPerspectContext contextId
        if isJust $ elemIndex stableNotification context.allTypes then do
          pending <- gets _.entitiesToBeStored
          when (isJust $ elemIndex (CT.Ctxt contextId) pending) $ forceSaveContext contextId
        else do
          void $ saveEntiteit_ contextId (PerspectContext context { allTypes = context.allTypes <> [ stableNotification ] })
          forceSaveContext contextId

migrateStadskamersSortedRoles :: Upgrade
migrateStadskamersSortedRoles _ = do
  runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) do
    updateModelForUpgrade $ ModelUri "model://perspectives.domains#System@7.0"
    updateModelForUpgrade $ ModelUri "model://joopringelberg.nl#Stadskamers@7.0"
  addSortedRoleAspectAndIndexes

stadskamersSortedRoleTypes :: Array EnumeratedRoleType
stadskamersSortedRoleTypes =
  [ EnumeratedRoleType "model://joopringelberg.nl#Stadskamers$Stadskamer$Participatieladder"
  , EnumeratedRoleType "model://joopringelberg.nl#Stadskamers$Stadskamer$RedenNietGestart"
  , EnumeratedRoleType "model://joopringelberg.nl#Stadskamers$Stadskamer$Woonsituatie"
  , EnumeratedRoleType "model://joopringelberg.nl#Stadskamers$Stadskamer$ActivityKind"
  , EnumeratedRoleType "model://joopringelberg.nl#Stadskamers$Stadskamer$MeldCode"
  , EnumeratedRoleType "model://joopringelberg.nl#Stadskamers$Stadskamer$RelatieSoort"
  ]

sortedRoleType :: EnumeratedRoleType
sortedRoleType = EnumeratedRoleType "model://perspectives.domains#System$SortedRole"

sortedRoleIndexProperty :: EnumeratedPropertyType
sortedRoleIndexProperty = EnumeratedPropertyType "model://perspectives.domains#System$SortedRole$Index"

addSortedRoleAspectAndIndexes :: MonadPerspectives Unit
addSortedRoleAspectAndIndexes = do
  let stadskamersModel = ModelUri "model://joopringelberg.nl#Stadskamers"
  lookupModelUri stadskamersModel >>= case _ of
    Nothing -> log "Stadskamers is not installed; no SortedRole instances to upgrade"
    Just stableModel -> do
      DomeinFile stadskamers <- getDomeinFile stableModel
      DomeinFile system <- lookupModelUri (ModelUri "model://perspectives.domains#System") >>= case _ of
        Nothing -> throwError $ error "Cannot upgrade Stadskamers SortedRole instances: System is not installed"
        Just uri -> getDomeinFile uri
      stableSortedRole <- case EM.lookup sortedRoleType system.toStableEnumeratedRoleType of
        Nothing -> throwError $ error "Cannot upgrade Stadskamers SortedRole instances: no stable mapping for System$SortedRole"
        Just roleType -> pure roleType
      stableIndexProperty <- case EM.lookup sortedRoleIndexProperty system.toStableEnumeratedPropertyType of
        Nothing -> throwError $ error "Cannot upgrade Stadskamers SortedRole instances: no stable mapping for System$SortedRole$Index"
        Just propertyType -> pure propertyType
      for_ stadskamersSortedRoleTypes \readableRoleType -> do
        case EM.lookup readableRoleType stadskamers.toStableEnumeratedRoleType of
          Nothing -> throwError $ error $ "Cannot upgrade Stadskamers SortedRole instances: no stable mapping for " <> unwrap readableRoleType
          Just _ -> do
            roleInstances <- fst <$> runWriterT
              (runArrayT $ roleInstancesFromCouchdb [ unwrap readableRoleType ] (ContextInstance ""))
            for_ roleInstances \roleInstance -> do
              PerspectRol role <- getPerspectRol roleInstance
              unless (isJust $ elemIndex stableSortedRole role.allTypes) do
                cacheAndSave roleInstance (PerspectRol role { allTypes = [ stableSortedRole ] `union` role.allTypes })
      saveMarkedResources

      runMonadPerspectivesTransaction' false (ENR $ EnumeratedRoleType sysUser) do
        for_ stadskamersSortedRoleTypes \readableRoleType -> do
          roleInstances <- lift $ fst <$> runWriterT
            (runArrayT $ roleInstancesFromCouchdb [ unwrap readableRoleType ] (ContextInstance ""))
          for_ roleInstances \roleInstance -> do
            existingIndexes <- lift (roleInstance ##= getPropertyValues (ENP stableIndexProperty))
            case existingIndexes of
              [] -> do
                indexesInContext <- lift
                  (roleInstance ##= (rolesOfSameType >=> getPropertyValues (ENP stableIndexProperty)))
                let
                  previousIndex = case maximum (map (\(Value index) -> index) indexesInContext) of
                    Nothing -> []
                    Just index -> [ index ]
                indexValues <- lift (roleInstance ##= nextRank previousIndex)
                case head indexValues of
                  Nothing -> throwError $ error "Could not generate an index for a Stadskamers SortedRole instance"
                  Just index -> setProperty [ roleInstance ] stableIndexProperty Nothing [ Value index ]
              _ -> pure unit

-- | Removes obsolete instances of SocialEnvironment$Me from the local SocialEnvironment context.
-- | An earlier version of domain model://perspectives.domains#System@6.3 defined SocialEnvironment$Me
-- | as an Enumerated role. The current version defines it as a Calculated role.
-- | Old installations still have instances of this role type stored in SocialEnvironment's rolInContext,
-- | causing errors when the PDR tries to look up the (no longer existing) EnumeratedRoleType definition.
removeSocialEnvironmentMeInstances :: Upgrade
removeSocialEnvironmentMeInstances _ = do
  mSocialEnvId <- lookupIndexedContext mySocialEnvironment
  case mSocialEnvId of
    Nothing -> log "removeSocialEnvironmentMeInstances: no SocialEnvironment found, skipping"
    Just socialEnvId -> do
      mctxt <- tryGetPerspectEntiteit socialEnvId
      case mctxt of
        Nothing -> log "removeSocialEnvironmentMeInstances: cannot retrieve SocialEnvironment, skipping"
        Just ctxt@(PerspectContext { rolInContext }) ->
          case lookup socialEnvironmentMe rolInContext of
            Nothing -> log "removeSocialEnvironmentMeInstances: no obsolete Me role instances found"
            Just instances -> do
              for_ instances \roleId -> tryRemoveEntiteit roleId
              let cleanedContext = deleteContext_rolInContext ctxt (EnumeratedRoleType socialEnvironmentMe)
              void $ saveEntiteit_ socialEnvId cleanedContext
              saveMarkedResources
              log ("removeSocialEnvironmentMeInstances: removed " <> show (length instances) <> " obsolete Me role instance(s)")

-- | Removes the obsolete IndexedRoles entry for sys:SocialMe from PerspectivesSystem.
-- | SocialEnvironment$Me was previously an indexed Enumerated role. Its definition has since been
-- | removed from the model, but an IndexedRoles instance whose Name property refers to it remains.
-- | This function finds and removes that specific IndexedRoles instance.
removeSocialMeIndexedRole :: Upgrade
removeSocialMeIndexedRole _ = do
  systemId <- getMySystem
  mctxt <- tryGetPerspectEntiteit (ContextInstance systemId)
  case mctxt of
    Nothing -> log "removeSocialMeIndexedRole: cannot retrieve PerspectivesSystem, skipping"
    Just ctxt@(PerspectContext { rolInContext }) ->
      case lookup indexedRole rolInContext of
        Nothing -> log "removeSocialMeIndexedRole: no IndexedRoles instances found, skipping"
        Just instances -> do
          mTargetId <- foldM
            ( \acc rid -> case acc of
                Just _ -> pure acc
                Nothing -> do
                  mrol <- tryGetPerspectRol rid
                  pure $ case mrol of
                    Nothing -> Nothing
                    Just rol -> case head $ rol_property rol (EnumeratedPropertyType indexedRoleName) of
                      Nothing -> Nothing
                      Just (Value name) ->
                        if name == socialMeStableId || name == socialMeReadableId then Just rid
                        else Nothing
            )
            Nothing
            instances
          case mTargetId of
            Nothing -> log "removeSocialMeIndexedRole: no IndexedRoles instance for sys:SocialMe found"
            Just targetId -> do
              tryRemoveEntiteit targetId
              let cleanedContext = removeContext_rolInContext ctxt (EnumeratedRoleType indexedRole) targetId
              void $ saveEntiteit_ (ContextInstance systemId) cleanedContext
              saveMarkedResources
              log "removeSocialMeIndexedRole: removed IndexedRoles instance for sys:SocialMe"

-- | Migrates a legacy system User role identifier from "$User" to "$auftu9ldl2".
-- | If no legacy resource exists, no migration is performed.
migrateLegacySystemUserIdentifier :: Upgrade
migrateLegacySystemUserIdentifier _ = do
  systemId <- getMySystem
  let
    legacyRoleId = systemId <> "$User"
    migratedRoleId = systemId <> "$auftu9ldl2"
    legacyRole = RoleInstance legacyRoleId
    migratedRole = RoleInstance migratedRoleId

  mlegacyUserRole <- tryGetPerspectRol legacyRole
  case mlegacyUserRole of
    Nothing -> pure unit
    Just (PerspectRol rec) -> do
      mMigratedUserRole <- tryGetPerspectRol migratedRole
      case mMigratedUserRole of
        -- New id already exists; remove legacy duplicate.
        Just _ -> tryRemoveEntiteit legacyRole
        Nothing -> do
          let migratedDoc = PerspectRol rec { _id = unwrap $ unschemeRoleInstance migratedRole, id = migratedRole, _rev = Nothing }
          entitiesDb <- entitiesDatabaseName
          void $ addDocument_ entitiesDb migratedDoc (unwrap $ unschemeRoleInstance migratedRole)
          void $ deleteDocument entitiesDb (unwrap $ unschemeRoleInstance legacyRole) Nothing
      migrateRoleInstanceBacklinks legacyRole migratedRole

migrateRoleInstanceBacklinks :: RoleInstance -> RoleInstance -> MonadPerspectives Unit
migrateRoleInstanceBacklinks oldRoleId newRoleId = do
  entitiesDb <- entitiesDatabaseName
  { rows: allEntities } <- documentsInDatabase entitiesDb includeDocs
  for_ allEntities \{ doc } ->
    unsafePartial case read <$> doc of
      Just (Right rol@(PerspectRol rec)) -> do
        let
          binding' = map (replaceRoleReference oldRoleId newRoleId) rec.binding
          filledRoles' = replaceRoleReferenceInFilledRoles oldRoleId newRoleId rec.filledRoles
        if binding' == rec.binding && filledRoles' == rec.filledRoles then pure unit
        else void $ saveEntiteit_ (identifier rol) (PerspectRol rec { binding = binding', filledRoles = filledRoles' })
      Just _ -> case read <$> doc of
        Just (Right ctxt@(PerspectContext rec)) -> do
          let
            buitenRol' = replaceRoleReference oldRoleId newRoleId rec.buitenRol
            me' = map (replaceRoleReference oldRoleId newRoleId) rec.me
            rolInContext' = replaceRoleReferenceInRoleMap oldRoleId newRoleId rec.rolInContext
          if buitenRol' == rec.buitenRol && me' == rec.me && rolInContext' == rec.rolInContext then pure unit
          else void $ saveEntiteit_ (identifier ctxt) (PerspectContext rec { buitenRol = buitenRol', me = me', rolInContext = rolInContext' })
        _ -> pure unit
  saveMarkedResources

replaceRoleReference :: RoleInstance -> RoleInstance -> RoleInstance -> RoleInstance
replaceRoleReference oldRoleId newRoleId roleId =
  if roleId == oldRoleId then newRoleId
  else roleId

replaceRoleReferenceInRoleMap :: RoleInstance -> RoleInstance -> Object (Array RoleInstance) -> Object (Array RoleInstance)
replaceRoleReferenceInRoleMap oldRoleId newRoleId roleMap =
  fromFoldable
    ( map
        ( \(Tuple key roleIds) ->
            Tuple key (map (replaceRoleReference oldRoleId newRoleId) roleIds)
        )
        (toUnfoldable roleMap :: Array (Tuple String (Array RoleInstance)))
    )

replaceRoleReferenceInFilledRoles :: RoleInstance -> RoleInstance -> Object (Object (Array RoleInstance)) -> Object (Object (Array RoleInstance))
replaceRoleReferenceInFilledRoles oldRoleId newRoleId filledRoles =
  fromFoldable
    ( map
        ( \(Tuple contextType roleMap) ->
            Tuple contextType (replaceRoleReferenceInRoleMap oldRoleId newRoleId roleMap)
        )
        (toUnfoldable filledRoles :: Array (Tuple String (Object (Array RoleInstance))))
    )

-- | Stable identifier for the (now obsolete) indexed role sys:SocialMe.
socialMeStableId :: String
socialMeStableId = "model://perspectives.domains#tiodn6tcyc$v39ynwzgqa$robf7hy8p0$f0yuqk3hg8"

-- | Readable identifier for the (now obsolete) indexed role sys:SocialMe.
socialMeReadableId :: String
socialMeReadableId = "model://perspectives.domains#System$SocialMe"

updateModels02611 :: Upgrade
updateModels02611 _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    updateModel_ [ "model://perspectives.domains#Couchdb@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Serialise@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Sensor@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Utilities@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Parsing@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#Files@1.0" ] [ "false" ] (RoleInstance "")
    updateModel_ [ "model://perspectives.domains#RabbitMQ@1.0" ] [ "false" ] (RoleInstance "")

data Entity = Ctxt PerspectContext | Rle PerspectRol | DoNotSaveRole RoleInstance | DoNotSaveContext ContextInstance | Unknown

normalizeTypes :: Upgrade
normalizeTypes _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    let
      (referredModels :: (Array (ModelUri Stable))) =
        [ ModelUri "model://perspectives.domains#tiodn6tcyc@5.0"
        , ModelUri "model://perspectives.domains#xyfxpg3lzq@11.0"
        , ModelUri "model://perspectives.domains#bxxptg50jp@4.0"
        , ModelUri "model://perspectives.domains#xjrfkxrzyt@3.0"
        , ModelUri "model://perspectives.domains#zjuzxbqpgc@5.0"
        , ModelUri "model://perspectives.domains#hkfgpmwt93@3.0"
        , ModelUri "model://perspectives.domains#l75w588kuk@2.0"
        , ModelUri "model://perspectives.domains#nip6odtx4r@3.0"
        , ModelUri "model://perspectives.domains#dcm0arlqnz@2.0"
        , ModelUri "model://perspectives.domains#s2gyoyohau@2.0"
        , ModelUri "model://perspectives.domains#salp36dvb9@2.0"
        , ModelUri "model://perspectives.domains#piln392sut@2.0"
        , ModelUri "model://perspectives.domains#m203lt2idk@2.0"
        ]
    -- no dependencies to install (false); don't add to the installation (false)
    for_ referredModels \modelUri -> updateModel' modelUri false false

    -- Normalize all contexts and roles. In this process, there is no reliance on the current type names.
    entitiesDb <- lift $ entitiesDatabaseName
    { rows: allEntities } <- lift $ documentsInDatabase entitiesDb includeDocs

    sidecars :: Map.Map (ModelUri Readable) StableIdMapping <- foldM
      ( \scs modelUri@(ModelUri domeinFileName) -> do
          mmapping <- lift $ loadStableMapping modelUri fromRepository
          case mmapping of
            Nothing -> pure scs
            Just submapping -> pure $ Map.insert (toReadable $ ModelUri $ unversionedModelUri domeinFileName) submapping scs
      )
      Map.empty
      referredModels

    -- run in WithSideCars.
    (entities :: Array Entity) <- pure $ unwrap $ runReaderT
      ( for
          allEntities
          ( \{ doc } ->
              unsafePartial case read <$> doc of
                Just (Right r@(PerspectRol rol)) -> do
                  r' <- normalize r
                  if r' == r then pure $ DoNotSaveRole (identifier r)
                  else pure $ Rle r'
                Just _ -> case read <$> doc of
                  Just (Right c@(PerspectContext ctxt)) -> do
                    c' <- normalize c
                    if c' == c then pure $ DoNotSaveContext (identifier c)
                    else pure $ Ctxt c'
                  _ -> pure $ Unknown
          )
      )
      { sidecars, perspMap: empty }
    lift $ for_ entities save
    lift $ saveMarkedResources

-- | puts the modified entity in cache when it needs to be saved, or removes it from cache when marked as DoNotSave.
save :: Entity -> MonadPerspectives Unit
save (Ctxt ctxt) = void $ saveEntiteit_ (identifier ctxt) ctxt
save (Rle rol) = void $ saveEntiteit_ (identifier rol) rol
save (DoNotSaveRole rle) = void $ removeInternally rle
save (DoNotSaveContext ctxt) = void $ removeInternally ctxt
save Unknown = pure unit

------------------------------------------------------------------------------------
-- MODEL CUIDS
------------------------------------------------------------------------------------
-- We moved from Readable identifiers to Stable ones in October 2025. In transitioning,
-- we have public resources in perspectives.domains that, under the new logic, should have their
-- names derived from model CUIDs. Instead, they are still derived from the Readable identifiers.
-- In the transition period, we need to be able to refer to these resources by their old names.

modelStableToReadable :: Object String
modelStableToReadable = fromFoldable
  [ (Tuple "model://perspectives.domains#tiodn6tcyc" "model://perspectives.domains#System")
  , (Tuple "model://perspectives.domains#xyfxpg3lzq" "model://perspectives.domains#CouchdbManagement")
  , (Tuple "model://perspectives.domains#bxxptg50jp" "model://perspectives.domains#BodiesWithAccounts")
  , (Tuple "model://perspectives.domains#xjrfkxrzyt" "model://perspectives.domains#SharedFileServices")
  , (Tuple "model://perspectives.domains#zjuzxbqpgc" "model://perspectives.domains#BrokerServices")
  , (Tuple "model://perspectives.domains#hkfgpmwt93" "model://perspectives.domains#HyperContext")
  , (Tuple "model://perspectives.domains#l75w588kuk" "model://perspectives.domains#Utilities")
  , (Tuple "model://perspectives.domains#nip6odtx4r" "model://perspectives.domains#Couchdb")
  , (Tuple "model://perspectives.domains#dcm0arlqnz" "model://perspectives.domains#Serialise")
  , (Tuple "model://perspectives.domains#s2gyoyohau" "model://perspectives.domains#Sensor")
  , (Tuple "model://perspectives.domains#salp36dvb9" "model://perspectives.domains#Parsing")
  , (Tuple "model://perspectives.domains#piln392sut" "model://perspectives.domains#Files")
  , (Tuple "model://perspectives.domains#m203lt2idk" "model://perspectives.domains#RabbitMQ")

  ]

toReadable :: ModelUri Stable -> ModelUri Readable
toReadable (ModelUri uri) = ModelUri $ unsafePartial fromJust $ lookup uri modelStableToReadable

getAllSideCars :: MonadPerspectives (Map.Map (ModelUri Readable) StableIdMapping)
getAllSideCars = do
  let
    (referredModels :: (Array (ModelUri Stable))) =
      [ ModelUri "model://perspectives.domains#tiodn6tcyc@5.0"
      , ModelUri "model://perspectives.domains#xyfxpg3lzq@11.0"
      , ModelUri "model://perspectives.domains#bxxptg50jp@4.0"
      , ModelUri "model://perspectives.domains#xjrfkxrzyt@3.0"
      , ModelUri "model://perspectives.domains#zjuzxbqpgc@5.0"
      , ModelUri "model://perspectives.domains#hkfgpmwt93@3.0"
      , ModelUri "model://perspectives.domains#l75w588kuk@2.0"
      , ModelUri "model://perspectives.domains#nip6odtx4r@3.0"
      , ModelUri "model://perspectives.domains#dcm0arlqnz@2.0"
      , ModelUri "model://perspectives.domains#s2gyoyohau@2.0"
      , ModelUri "model://perspectives.domains#salp36dvb9@2.0"
      , ModelUri "model://perspectives.domains#piln392sut@2.0"
      , ModelUri "model://perspectives.domains#m203lt2idk@2.0"
      ]

  foldM
    ( \scs modelUri@(ModelUri domeinFileName) -> do
        mmapping <- loadStableMapping modelUri fromRepository
        case mmapping of
          Nothing -> pure scs
          Just submapping -> pure $ Map.insert (toReadable (ModelUri $ unversionedModelUri domeinFileName)) submapping scs
    )
    Map.empty
    referredModels

normalizeIndexedNames :: Upgrade
normalizeIndexedNames _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  do
    sidecars <- lift getAllSideCars
    log ("Loaded sidecars for " <> show (Map.size sidecars) <> " models.")

    -- Repair the allTypes of all PerspectRol instances.
    entitiesDb <- lift $ entitiesDatabaseName
    { rows: allEntities } <- lift $ documentsInDatabase entitiesDb includeDocs

    -- run in WithSideCars. 
    (entities :: Array Entity) <- pure $ unwrap $ runReaderT
      ( for
          allEntities
          ( \{ doc } ->
              unsafePartial case read <$> doc of
                Just (Right r@(PerspectRol rol)) -> do
                  allTypes' <- traverse fqn2tid rol.allTypes
                  if allTypes' == rol.allTypes then pure $ DoNotSaveRole (identifier r)
                  else pure $ Rle $ PerspectRol rol { allTypes = allTypes' }
                Just _ -> case read <$> doc of
                  Just (Right c@(PerspectContext ctxt)) -> do
                    allTypes' <- traverse fqn2tid ctxt.allTypes
                    if allTypes' == ctxt.allTypes then pure $ DoNotSaveContext (identifier c)
                    else pure $ Ctxt $ PerspectContext ctxt { allTypes = allTypes' }
                  _ -> pure $ Unknown
          )
      )
      { sidecars, perspMap: empty }
    lift $ for_ entities save

    log ("Starting normalization of indexed names")
    -- Reset the view index for IndexedRoles and IndexedContexts.
    (lift entitiesDatabaseName) >>= \db -> lift $ void $ resetViewIndex db "defaultViews/roleView"
    contextInstances <- lift (fst <$> runWriterT (runArrayT (roleInstancesFromCouchdb [ indexedContext ] (ContextInstance ""))))
    log ("Loaded " <> show (length contextInstances) <> " indexed context instances.")

    -- Remember that the property values are still in 'readable' form. Hence we need to index the sidecars by Readable ModelUris.
    void $ for contextInstances \rid -> do
      mrol <- lift $ tryGetPerspectRol rid
      case mrol of
        Nothing -> pure unit
        Just rol -> case head $ rol_property rol (EnumeratedPropertyType indexedContextName) of
          Nothing -> pure unit
          Just (Value readableName) -> do
            stableName <- pure $ do
              case splitTypeUri readableName of
                -- Fall back to readableName when no stable mapping is found.
                Nothing -> readableName
                Just { modelUri } -> case Map.lookup (ModelUri modelUri) sidecars of
                  Nothing -> readableName
                  Just sim -> case lookupContextIndividualId sim readableName of
                    Nothing -> readableName
                    Just stableId -> stableId
            -- Set the property on the IndexedContexts role instance.
            setProperty [ rid ] (EnumeratedPropertyType indexedContextName) Nothing [ Value stableName ]

    (roleInstances :: Array RoleInstance) <- lift (fst <$> runWriterT (runArrayT (roleInstancesFromCouchdb [ indexedRole ] (ContextInstance ""))))
    log ("Loaded " <> show (length roleInstances) <> " indexed role instances.")
    void $ for roleInstances \rid -> do
      mrol <- lift $ tryGetPerspectRol rid
      case mrol of
        Nothing -> pure unit
        Just rol -> case head $ rol_property rol (EnumeratedPropertyType indexedRoleName) of
          Nothing -> pure unit
          Just (Value readableName) -> do
            stableName <- pure $ do
              case splitTypeUri readableName of
                -- Fall back to readableName when no stable mapping is found.
                Nothing -> readableName
                Just { modelUri } -> case Map.lookup (ModelUri modelUri) sidecars of
                  Nothing -> readableName
                  Just sim -> case lookupRoleIndividualId sim readableName of
                    Nothing -> readableName
                    Just stableId -> stableId
            -- Set the property on the IndexedRoles role instance.
            setProperty [ rid ] (EnumeratedPropertyType indexedRoleName) Nothing [ Value stableName ]
    lift $ saveMarkedResources

normalizeLocalDomeinFiles :: Upgrade
normalizeLocalDomeinFiles _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  ( do
      let
        (referredModels :: (Array (ModelUri Stable))) =
          [ ModelUri "model://perspectives.domains#tiodn6tcyc"
          , ModelUri "model://perspectives.domains#xyfxpg3lzq"
          , ModelUri "model://perspectives.domains#bxxptg50jp"
          , ModelUri "model://perspectives.domains#xjrfkxrzyt"
          , ModelUri "model://perspectives.domains#zjuzxbqpgc"
          , ModelUri "model://perspectives.domains#hkfgpmwt93"
          , ModelUri "model://perspectives.domains#l75w588kuk"
          , ModelUri "model://perspectives.domains#nip6odtx4r"
          , ModelUri "model://perspectives.domains#dcm0arlqnz"
          , ModelUri "model://perspectives.domains#s2gyoyohau"
          , ModelUri "model://perspectives.domains#salp36dvb9"
          , ModelUri "model://perspectives.domains#piln392sut"
          , ModelUri "model://perspectives.domains#m203lt2idk"
          ]
      sidecars <- lift getAllSideCars
      -- no dependencies to install (false); don't add to the installation (false)
      models :: Array (DomeinFile Stable) <- lift (catMaybes <$> (for referredModels tryGetPerspectEntiteit))
      (updatedModels :: Array (DomeinFile Readable)) <- pure $ unwrap $ runReaderT
        (for models \model -> normalizeTypeNames (toReadableDomeinFile model))
        { sidecars, perspMap: empty }
      lift $ for_ updatedModels \model -> do
        log ("Saving normalized local model: " <> show (identifier model))
        let stableModel = toStableDomeinFile model
        storeDomeinFileInCouchdbPreservingAttachments stableModel
  )

fixDatabaseInPerspectivesFiles :: Upgrade
fixDatabaseInPerspectivesFiles _ = runMonadPerspectivesTransaction'
  false
  (ENR $ EnumeratedRoleType sysUser)
  ( do
      fixArcFile
      fixTranslationFile
  )
  where

  fixArcFile :: MonadPerspectivesTransaction Unit
  fixArcFile = fixCase (EnumeratedRoleType "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External")
    (EnumeratedPropertyType "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ArcFile")

  fixTranslationFile :: MonadPerspectivesTransaction Unit
  fixTranslationFile = fixCase
    (EnumeratedRoleType "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$Translation")
    (EnumeratedPropertyType "model://perspectives.domains#CouchdbManagement$VersionedModelManifest$Translation$TranslationYaml")

  fixCase :: EnumeratedRoleType -> EnumeratedPropertyType -> MonadPerspectivesTransaction Unit
  fixCase roleTypeR filePropertyTypeR = do
    roleType <- lift $ toStable roleTypeR
    filePropertyType <- lift $ toStable filePropertyTypeR
    -- Get directly from the database all role instances of type model://perspectives.domains#CouchdbManagement$VersionedModelManifest$External$ArcFile
    instancesInCouchdb :: Array RoleInstance <- (lift entitiesDatabaseName) >>=
      \db -> lift $ getSafeViewOnDatabase db "defaultViews/roleView" (Key $ roleType)
    void $ for instancesInCouchdb \ri -> do
      -- Read the property "ArcFile"
      -- Parse it as a PerspectivesFile
      -- change the database component to the entities database name
      -- Serialize back to text
      -- Save back to the property
      mrol <- lift $ tryGetPerspectRol ri
      case mrol of
        Nothing -> pure unit
        Just rol -> case head $ rol_property rol filePropertyType of
          Nothing -> pure unit
          Just (Value fileText) -> do
            case parsePerspectivesFile fileText of
              (Right (pf :: PerspectivesFile)) -> do
                entitiesDb <- lift $ entitiesDatabaseName
                let pf' = pf { database = Just entitiesDb }
                let fileText' = writePerspectivesFile pf'
                setProperty [ ri ] filePropertyType Nothing [ Value fileText' ]
              (Left errs) -> lift $ logPerspectivesError (Custom ("Cannot parse ArcFile property as PerspectivesFile: " <> show errs))

addToStableIndexedRolesToModels :: Unit -> MonadPerspectives Unit
addToStableIndexedRolesToModels _ =
  do
    modelsDb <- modelsDatabaseName
    { rows: allModels } <- documentsInDatabase modelsDb includeDocs
    -- As doc is still uninterpreted, we can only rely on the rows.id member of the PouchdbAllDocs record. These, however, are DomeinFileIdentifiers.
    -- We do not have a useful test on the form of such identifiers.
    uninterpretedDomeinFiles <- for allModels \({ id, doc }) -> case JSON.read <$> doc of
      Just (Left errs) -> (logPerspectivesError (Custom ("Cannot interpret model document as UninterpretedDomeinFile: '" <> id <> "' " <> show errs))) *> pure Nothing
      Nothing -> logPerspectivesError (Custom ("No document retrieved for model '" <> id <> "'.")) *> pure Nothing
      Just (Right (df :: UninterpretedDomeinFile)) -> pure $ Just df
    for_ uninterpretedDomeinFiles \mdf -> case mdf of
      Nothing -> pure unit
      Just (UninterpretedDomeinFile r) -> do
        df :: DomeinFile Stable <- pure $ DomeinFile $ (unsafeCoerce r) { toStableRoleIndividuals = EM.empty }
        void $ storeDomeinFileInCache r.id df