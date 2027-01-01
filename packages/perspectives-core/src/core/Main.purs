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

module Main where

import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Cont (lift)
import Control.Promise (toAff)
import Data.Array (catMaybes, cons, filter, foldM, fromFoldable, head, null)
import Data.Date (Date)
import Data.DateTime (DateTime, date)
import Data.DateTime.Instant (Instant, instant, unInstant)
import Data.Either (Either(..), either, hush)
import Data.Foldable (for_)
import Data.Function.Uncurried (Fn3, runFn3)
import Data.Map (delete, insert, member, values)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.String (take) as String
import Data.Tuple (Tuple(..))
import Data.Traversable (for)
import Effect (Effect)
import Control.Monad.Rec.Class (forever)
import Effect.Aff (Aff, Error, Fiber, Milliseconds(..), catchError, delay, error, finally, forkAff, invincible, joinFiber, killFiber, launchAff_, message, never, runAff, throwError, try)
import Effect.Aff.AVar (AVar, empty, new, put, take, read)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Now (now, nowDate, nowDateTime)
import Effect.Ref (Ref)
import Effect.Ref (modify_, new, read, write) as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign (Foreign)
import Foreign.Object (fromFoldable) as Object
import IDBKeyVal (clear, idbDel, idbGet, idbSet)
import Main.RecompileBasicModels (addIndexedNames)
import Perspectives.AMQP.IncomingPost (retrieveBrokerService, incomingPost)
import Perspectives.AMQP.Stomp (deactivate)
import Perspectives.Api (resumeApi, setupApi) as API
import Perspectives.Assignment.Update (setProperty)
import Perspectives.Authenticate (getPrivateKey, getTransportPrivateKey)
import Perspectives.CoreTypes (IntegrityFix(..), IntegrityFixResult(..), JustInTimeModelLoad(..), LogLevel(..), LogTopic(..), MonadPerspectivesTransaction, PerspectivesState, RepeatingTransaction(..), RuntimeOptions, MonadPerspectives, (##=), (##>>))
import Perspectives.Cuid2 (cuid2)
import Perspectives.Couchdb (SecurityDocument(..))
import Perspectives.DataUpgrade (runDataUpgrades)
import Perspectives.DataUpgrade.RecompileLocalModels as RECOMPILE
import Perspectives.Error.Boundaries (handlePerspectRolError')
import Perspectives.ErrorLogging (logPerspectivesError)
import Perspectives.Extern.Couchdb (addModelToLocalStore, isInitialLoad)
import Perspectives.Extern.Utilities (pdrVersion)
import Perspectives.External.CoreModules (addAllExternalFunctions)
import Perspectives.Identifiers (buitenRol)
import Perspectives.Instances.ObjectGetters (context, externalRole)
import Perspectives.Logging (debugInstall, pdrLog)
import Perspectives.ModelDependencies (backupAutomatically, onStartUp, sysUser, userWithCredentialsAuthorizedDomain, userWithCredentialsPassword, userWithCredentialsUsername)
import Perspectives.ModelTranslation (getCurrentLanguageFromIDB)
import Perspectives.ModelUpgrade (runModelUpgrades)
import Perspectives.Names (getMySystem)
import Perspectives.Parsing.Messages (PerspectivesError(..))
import Perspectives.Persistence.API (DatabaseName, Keys(..), PouchdbUser, UserName, compactDatabase, createDatabase, databaseInfo, decodePouchdbUser', deleteDatabase, replicateDatabaseChecked)
import Perspectives.Persistence.API (recoverFromRecoveryPoint) as Persistence
import Perspectives.Persistence.CausalStore (causalDatabaseName)
import Perspectives.Persistence.CouchdbFunctions (setSecurityDocument)
import Perspectives.Persistence.DeltaStore (deltaStoreDatabaseName)
import Perspectives.Persistence.Durability (isReadOnly, isRecovering, makeDurable)
import Perspectives.Persistence.PeerDeliveryStore (peerDeliveryDatabaseName)
import Perspectives.Persistence.PendingTransactionStore (pendingTransactionDatabaseName)
import Perspectives.Persistence.QuarantineStore (quarantineDatabaseName)
import Perspectives.Persistence.ResourceVersionStore (resourceVersionDatabaseName)
import Perspectives.Persistence.State (getSystemIdentifier, withCouchdbUrl)
import Perspectives.Persistence.Types (Credential(..), withTransactionOwnership)
import Perspectives.Persistent (entitiesDatabaseName, invertedQueryDatabaseName, postDatabaseName, saveMarkedResources, saveMarkedResourcesStrict)
import Perspectives.Persistent.FromViews (getSafeViewOnDatabase)
import Perspectives.PerspectivesState (addBinding, defaultRuntimeOptions, disableAllLogging, disableTopicLogging, getCurrentLanguage, modelsDatabaseName, newPerspectivesState, pushFrame, pushMessage, pushSystemMessage, removeMessage, resetCaches, restoreFrame, setModelUris, setTopicLogLevel, stompClient, transactionFlag, withTransactionPriority)
import Perspectives.Proxy (handleClientRequest, receivePDRStatusMessageChannel, pdrStatusMessageChannel, registerPutUserIntegrityChoice) as Proxy
import Perspectives.Query.UnsafeCompiler (getPropertyFromTelescope, getPropertyFunction, getRoleFunction, getterFromPropertyType)
import Perspectives.ReferentialIntegrity (fixReferences)
import Perspectives.Repetition (Duration, fromDuration)
import Perspectives.Representation.Action (StartMoment(..))
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value(..))
import Perspectives.Representation.TypeIdentifiers (CalculatedPropertyType(..), EnumeratedPropertyType(..), EnumeratedRoleType(..), PropertyType(..), RoleType(..), StateIdentifier)
import Perspectives.ResourceIdentifiers (takeGuid)
import Perspectives.RunMonadPerspectivesTransaction (doNotShareWithPeers, runEmbeddedIfNecessary, runMonadPerspectivesTransaction, runMonadPerspectivesTransaction')
import Perspectives.RunPerspectives (runPerspectivesWithState)
import Perspectives.SetupCouchdb (createUserDatabases)
import Perspectives.SetupUser (reSetupUser, setupUser)
import Perspectives.Sidecar.NormalizeTypeNames (getinstalledModelCuids)
import Perspectives.Sidecar.StableIdMapping (fromLocalModels)
import Perspectives.Sync.Channel (endChannelReplication)
import Perspectives.Sync.DateTime (SerializableDateTime(..))
import Perspectives.Sync.Transaction (UninterpretedTransactionForPeer(..))
import Perspectives.TransactionQueue (TransactionPriority(..))
import Perspectives.SystemClocks (forkedSystemClocks)
import Perspectives.Sync.Recovery (beginRecovery, continueWithoutUnanswered, recoveryStatus, recoveryStep, reportReplaced, resumeRecovery, retryRecovered)
import Perspectives.Sync.PendingTransactions (DrainMode(..), drainPendingTransactions, showEscalationNotice)
import Prelude (Unit, bind, const, discard, identity, map, not, pure, show, unit, unless, void, when, ($), (&&), (*>), (+), (-), (<), (<$>), (<<<), (<>), (==), (>), (>=>), (>>=), (<*))
import Simple.JSON (read, write, writeJSON) as JSON
import Unsafe.Coerce (unsafeCoerce)

-- | A module-level reference to the active PerspectivesState AVar.
-- | It is set when runPDR creates the state so that the log-configuration
-- | helper functions (setLogLevelForTopic, disableLogTopic, disableLogging)
-- | can be called from JavaScript without needing access to the state AVar
-- | directly.
globalStateRef :: Ref (Maybe (AVar PerspectivesState))
globalStateRef = unsafePerformEffect (Ref.new Nothing)

-- | The background services of the running PDR, so that stopPDR can end them.
runningServicesRef :: Ref RuntimeServices
runningServicesRef = unsafePerformEffect (Ref.new { persistence: Nothing, others: [] })

-- | Don't do anything. runPDR will actually start the core.
main :: Effect Unit
main = pure unit

-- | For testing, uncomment this version of main.
-- | Runs the PDR with default credentials.
-- main :: Effect Unit
-- main = runPDR
--   "cor"
--   "geheim"
--   (encodePouchdbUser'
--     { _rev: Nothing
--       , systemIdentifier: "cor"
--       , password: "geheim"
--       , couchdbUrl: Just "http://127.0.0.1:6984/"
--       -- ,userName: CDBstate.UserName "cor"
--       })
-- "http://joopringelberg.nl/cbd/repository"
-- main = parseFromCommandLine

-- NOTE: For release v0.1.0, I've commented out the original main function because it requires the perspectivesproxy
-- While this is available, it is webpacked for usage in the browser and will not run from the command line
-- (The PDR is not meant for command line usage).

-- | To be called from the client.
-- | Execute the Perspectives Distributed Runtime by creating a listener to the internal channel.
-- | Implementation note: the PouchdbUser should have a couchdbUrl that terminates on a forward slash.
runPDR :: UserName -> Foreign -> RuntimeOptions -> (Boolean -> Effect Unit) -> Effect Unit
runPDR usr rawPouchdbUser options callback = void $ runAff handler (runPDR_ usr rawPouchdbUser options callback)
  where
  handler :: Either Error Unit -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in runPDR: " <> (show e)
    callback false
  handler (Right _) = do
    logPerspectivesError $ Custom $ "Started the PDR for: " <> usr
    callback true

runPDR_ :: UserName -> Foreign -> RuntimeOptions -> (Boolean -> Effect Unit) -> Aff Unit
runPDR_ usr rawPouchdbUser options callback = do
  case decodePouchdbUser' rawPouchdbUser of
    Left _ -> throwError (error "Wrong format for parameter 'rawPouchdbUser' in runPDR")
    Right (pouchdbUser :: PouchdbUser) -> do
      transactionFlag <- new true
      brokerService <- empty
      transactionWithTiming <- empty
      modelToLoad <- empty
      missingResource <- empty
      typeToBeFixed <- empty
      userIntegrityChoice <- empty
      -- Here we retrieve a Promise for a function in the SharedWorker that will send status messages to all clients.
      statusMessageChannel :: Fn3 String String String Unit <- toAff Proxy.pdrStatusMessageChannel

      state <- do
        lang <- getCurrentLanguageFromIDB
        let
          state' =
            ( newPerspectivesState
                pouchdbUser
                transactionFlag
                transactionWithTiming
                modelToLoad
                options
                brokerService
                missingResource
                typeToBeFixed
                userIntegrityChoice
                lang
            )
        -- The status message sending function is stored in PerspectivesState. It is accessed by pushMessage and removeMessage.
        new (state' { setPDRStatus = ((runFn3 statusMessageChannel) :: String -> String -> String -> Unit) })

      -- Store state globally so log-configuration helpers can be called from JavaScript.
      liftEffect $ Ref.write (Just state) globalStateRef
      -- Register the function that delivers user integrity choices from the frontend.
      liftEffect $ Proxy.registerPutUserIntegrityChoice \choice -> launchAff_ do
        s <- read state
        put choice s.userIntegrityChoice

      let
        forkService service = do
          fiber <- forkAff service
          liftEffect $ Ref.modify_ (\s -> s { others = cons fiber s.others }) runningServicesRef

      -- Fork aff to capture transactions to run.
      forkService $ forkTimedTransactions transactionWithTiming state

      -- Fork aff to load models just in time.
      forkService $ forkJustInTimeModelLoader modelToLoad

      -- Fork aff to restore referential integrity
      forkService $ forkReferentialIntegrityFixer missingResource

      -- Fork aff to save to the database
      persistence <- forkAff $ forkDatabasePersistence state
      liftEffect $ Ref.modify_ _ { persistence = Just persistence } runningServicesRef

      -- Start by running data upgrades. We need the private key now if we want to make changes to data!
      runPerspectivesWithState
        ( do
            addAllExternalFunctions
            addIndexedNames
            signingKey <- getPrivateKey
            transportKey <- getTransportPrivateKey
            modify \(s@{ runtimeOptions }) -> s { runtimeOptions = runtimeOptions { privateKey = unsafeCoerce signingKey, transportPrivateKey = unsafeCoerce transportKey } }
            getinstalledModelCuids fromLocalModels >>= setModelUris
            prepareRecovery
            runDataUpgrades
            retrieveAllCredentials
            retrieveBrokerService
        )
        state

      readOnly <- liftEffect isReadOnly
      recovering <- liftEffect isRecovering
      let forkWritingService service = unless readOnly $ forkService service

      remoteBackupUrl <- try $ runPerspectivesWithState getRemoteBackupUrl state
      case remoteBackupUrl of
        Left e -> logPerspectivesError $ Custom $ "Could not determine whether automatic remote backup is enabled: " <> show e
        Right Nothing -> pure unit
        Right (Just url) -> forkWritingService $ forkRemoteBackups url state

      -- Set up the API.
      forkService $ run state
      -- void $ forkAff $ forever do
      --   apiFiber <- forkAff $ do
      --     log "(Re)starting the API listener."
      --     runPerspectivesWithState setupApi state
      --   catchError (joinFiber apiFiber)
      --     \e -> do
      --       logPerspectivesError $ Custom $ "API stopped and restarted because of: " <> show e
      -- Trial and error shows us that if we apply the pattern used for setupApi to incomingPost,
      -- The application will not run well.
      unless (readOnly && not recovering) $ forkService
        $ catchError (runPerspectivesWithState incomingPost state)
            \e -> do
              logPerspectivesError $ Custom $ "Stopped handling incoming post because of: " <> show e

      -- Finish a recovery that has been started; this ends when there is nothing more to do.
      unless (readOnly && not recovering) $ forkService do
        retried <- try $ runPerspectivesWithState (retryRecovered <* makeDurable) state
        case retried of
          Left e -> logPerspectivesError $ Custom $ "Could not retry what was recovered: " <> show e
          Right _ -> pure unit
        continueRecovery state

      -- Periodically reconsider blocked transactions, so that history requests (§10.6 of
      -- docsources/delta-ordering.md) are sent even when no new post arrives.
      forkWritingService $ forever do
        delay (Milliseconds 600000.0)
        drained <- try $ runPerspectivesWithState (drainPendingTransactions AfterIncoming) state
        case drained of
          Left e -> logPerspectivesError $ Custom $ "Periodic drain of pending transactions failed: " <> show e
          Right _ -> pure unit

      -- Fork aff to run the system clocks. Should not be started before we have added the private key to state!
      forkWritingService $ forkedSystemClocks state

      -- Compact the entities database 5 seconds after the PDR has started.
      forkWritingService $ runPerspectivesWithState
        ( do
            mraw :: Maybe Foreign <- liftAff $ idbGet "minimizeDatabasesOnStartup"
            case mraw of
              Nothing -> compactDatabases
              Just raw -> case JSON.read raw of
                Left _ -> compactDatabases
                Right (SerializableDateTime lastCompactionDateTime) -> do
                  currentDate :: Date <- liftEffect nowDate
                  if currentDate > date lastCompactionDateTime then compactDatabases else pure unit
        )
        state

  where

  -- The host asks with this key to go on with a restored copy (docsources/recovery.md). Everything
  -- after this has to happen as another installation.
  prepareRecovery :: MonadPerspectives Unit
  prepareRecovery = do
    requested <- liftAff $ idbGet beginRecoveryKey
    for_ requested \raw -> do
      beginRecovery $ hush (JSON.read raw) >>= \(request :: { backupMade :: Maybe String }) -> request.backupMade
      liftAff $ idbDel beginRecoveryKey
      makeDurable
    reportReplaced
    resumeRecovery

  continueRecovery :: AVar PerspectivesState -> Aff Unit
  continueRecovery state = do
    more <- try $ runPerspectivesWithState (recoveryStep <* makeDurable) state
    case more of
      Left e -> logPerspectivesError $ Custom $ "Recovery failed for now: " <> show e
      Right _ -> pure unit
    when (either (const true) identity more) do
      delay (Milliseconds 3000.0)
      continueRecovery state

  getRemoteBackupUrl :: MonadPerspectives (Maybe String)
  getRemoteBackupUrl = do
    primaryCouchdbUrl <- gets _.couchdbUrl
    case primaryCouchdbUrl of
      Just _ -> pure Nothing
      Nothing -> do
        mysystem <- getMySystem
        getUser <- getRoleFunction sysUser
        users <- (ContextInstance mysystem) ##= getUser
        case head users of
          Nothing -> pure Nothing
          Just user -> do
            backupValues <- user ##= getPropertyFromTelescope (EnumeratedPropertyType backupAutomatically)
            case head backupValues of
              Just (Value "true") -> do
                authorizedDomains <- user ##= getPropertyFromTelescope (EnumeratedPropertyType userWithCredentialsAuthorizedDomain)
                pure $ case head authorizedDomains of
                  Just (Value "") -> Nothing
                  Just (Value url) -> Just url
                  Nothing -> Nothing
              _ -> pure Nothing

  compactDatabases :: MonadPerspectives Unit
  compactDatabases = do
    currentDateTime :: DateTime <- liftEffect nowDateTime
    liftAff $ idbSet "minimizeDatabasesOnStartup" (JSON.write (SerializableDateTime currentDateTime))
    liftAff $ delay (Milliseconds 5000.0)
    entities <- entitiesDatabaseName
    models <- modelsDatabaseName
    inverted <- invertedQueryDatabaseName
    post <- postDatabaseName
    pushMessage "Minimizing databases"
    for_ [ entities, models, inverted, post ]
      ( \dbName -> do
          log $ "Compacting the database " <> dbName
          compactDatabase dbName
      )
    void $ removeMessage "Minimizing databases"

  run :: AVar PerspectivesState -> Aff Unit
  run state = catchError
    ( do
        log "Starting the Perspectives API."
        -- The very first request will invoke detectPublicStateChanges.
        readOnly <- liftEffect isReadOnly
        if readOnly then runPerspectivesWithState API.setupApi state
        else runPerspectivesWithState
          ( do
              -- Set the OnStartup property to false, then to true. This is a hook to model running things on startup.
              void $ runMonadPerspectivesTransaction'
                false
                (ENR $ EnumeratedRoleType sysUser)
                ( do
                    mysystem <- lift getMySystem
                    setProperty [ RoleInstance $ buitenRol mysystem ] (EnumeratedPropertyType onStartUp) Nothing [ (Value "false") ]
                )
              void $ runMonadPerspectivesTransaction'
                false
                (ENR $ EnumeratedRoleType sysUser)
                ( do
                    mysystem <- lift getMySystem
                    setProperty [ RoleInstance $ buitenRol mysystem ] (EnumeratedPropertyType onStartUp) Nothing [ (Value "true") ]
                )
              runModelUpgrades
              API.setupApi
          )
          state
    )
    \e -> do
      logPerspectivesError $ Custom $ "API stopped because: " <> show e
      resumeRun state

  resumeRun :: AVar PerspectivesState -> Aff Unit
  resumeRun state = catchError
    ( do
        log "Resuming the Perspectives API."
        runPerspectivesWithState API.resumeApi state
    )
    \e -> do
      logPerspectivesError $ Custom $ "API stopped because: " <> show e
      resumeRun state

forkTimedTransactions :: AVar RepeatingTransaction -> AVar PerspectivesState -> Aff Unit
forkTimedTransactions repeatingTransactionAVar state = do
  repeatingTransaction <- take repeatingTransactionAVar
  case repeatingTransaction of
    (PostponedTransaction t@{ transaction, instanceId, stateId, authoringRole, startMoment }) -> do
      void $ forkTrackedTimedTransaction state false (Just $ Tuple instanceId stateId)
        ( do
            delay (fromDuration startMoment)
            unregisterTransactionFiber instanceId stateId state
            _ <- runPerspectivesWithState (runTimedTransaction authoringRole transaction) state
            pure unit
        )
      forkTimedTransactions repeatingTransactionAVar state
    (TransactionWithTiming t@{ instanceId, stateId, startMoment, endMoment }) -> do
      void $ forkTrackedTimedTransaction state false (Just $ Tuple instanceId stateId)
        ( do
            case startMoment of
              Immediately -> pure unit
              After d -> delay (fromDuration d)
              OnceSettled -> pure unit
            -- Calculate the end moment on the clock and pass on to repeatUnlimited
            mendMoment <- computeEndMoment endMoment
            repeatUnlimited t mendMoment
        )
      forkTimedTransactions repeatingTransactionAVar state
    RepeatNtimes t@{ instanceId, stateId, nrOfTimes, startMoment, endMoment } -> do
      void $ forkTrackedTimedTransaction state false (Just $ Tuple instanceId stateId)
        ( do
            case startMoment of
              Immediately -> pure unit
              After d -> delay (fromDuration d)
              OnceSettled -> pure unit
            -- Calculate the end moment on the clock and pass on to repeatN
            mendMoment <- computeEndMoment endMoment
            repeatN t nrOfTimes mendMoment
        )
      forkTimedTransactions repeatingTransactionAVar state
    (SettledTransaction { transaction, instanceId, stateId, authoringRole, capturedBindings }) -> do
      void $ forkTrackedTimedTransaction state true (map (Tuple instanceId) stateId)
        ( do
            case stateId of
              Nothing -> pure unit
              Just sid -> unregisterTransactionFiber instanceId sid state
            _ <- runPerspectivesWithState (runSettledTransaction authoringRole capturedBindings transaction) state
            pure unit
        )
      forkTimedTransactions repeatingTransactionAVar state
    ReportSettledTransactions reply -> do
      { timedTransactionChildren } <- read state
      put (map _.fiber $ filter _.settled $ fromFoldable $ values timedTransactionChildren) reply
      forkTimedTransactions repeatingTransactionAVar state
  where
  runTimedTransaction authoringRole transaction =
    withTransactionPriority BackgroundTransaction (runMonadPerspectivesTransaction authoringRole transaction)

  runSettledTransaction authoringRole capturedBindings transaction = do
    oldFrame <- pushFrame
    for_ capturedBindings \(Tuple name values) -> addBinding name values
    catchError
      ( do
          r <- runTimedTransaction authoringRole transaction
          restoreFrame oldFrame
          pure r
      )
      \e -> do
        restoreFrame oldFrame
        throwError e

  repeatUnlimited
    :: forall f
     . { transaction :: MonadPerspectivesTransaction Unit, authoringRole :: RoleType, interval :: Duration | f }
    -> Maybe Instant
    -> Aff Unit
  repeatUnlimited t@{ transaction, authoringRole, interval } mendMoment = do
    delay (fromDuration interval)
    case mendMoment of
      Nothing -> do
        _ <- runPerspectivesWithState (runTimedTransaction authoringRole transaction) state
        repeatUnlimited t mendMoment
      Just endMoment -> do
        n <- liftEffect $ now
        -- If not past the endMoment:
        if n < endMoment then do
          _ <- runPerspectivesWithState (runTimedTransaction authoringRole transaction) state
          repeatUnlimited t mendMoment
        else pure unit

  repeatN
    :: forall f
     . { transaction :: MonadPerspectivesTransaction Unit, authoringRole :: RoleType, interval :: Duration | f }
    -> Int
    -> Maybe Instant
    -> Aff Unit
  repeatN t@{ transaction, authoringRole, interval } counter mendMoment = do
    delay (fromDuration interval)
    case mendMoment of
      Nothing -> do
        if counter > 0 then do
          -- If not past the endMoment:
          _ <- runPerspectivesWithState (runTimedTransaction authoringRole transaction) state
          repeatN t (counter - 1) mendMoment
        else pure unit
      Just endMoment -> do
        n <- liftEffect $ now
        -- If not past the endMoment:
        if n < endMoment then do
          if counter > 0 then do
            -- If not past the endMoment:
            _ <- runPerspectivesWithState (runTimedTransaction authoringRole transaction) state
            repeatN t (counter - 1) mendMoment
          else pure unit
        else pure unit

  computeEndMoment :: Maybe Duration -> Aff (Maybe Instant)
  computeEndMoment Nothing = pure Nothing
  computeEndMoment (Just d) = do
    (Milliseconds start) <- liftEffect $ unInstant <$> now
    (Milliseconds interval) <- pure $ fromDuration d
    pure $ instant $ Milliseconds (start + interval)

-- Register before starting the child so shutdown cannot miss it.
forkTrackedTimedTransaction :: AVar PerspectivesState -> Boolean -> Maybe (Tuple String StateIdentifier) -> Aff Unit -> Aff (Fiber Unit)
forkTrackedTimedTransaction stateAVar settled stateKey action = invincible do
  identity <- liftEffect $ cuid2 "timed-transaction"
  registered <- empty
  fiber <- forkAff $ finally
    ( do
        accepted <- read registered
        when accepted do
          s@{ timedTransactionChildren } <- take stateAVar
          put s { timedTransactionChildren = delete identity timedTransactionChildren } stateAVar
    )
    ( do
        accepted <- read registered
        when accepted action
    )
  s@{ transactionFibers, timedTransactionChildren } <- take stateAVar
  if member identity timedTransactionChildren then do
    put s stateAVar
    put false registered
    killFiber (error "Duplicate timed transaction identifier") fiber
    throwError $ error "Duplicate timed transaction identifier"
  else do
    let
      stateFibers = case stateKey of
        Nothing -> transactionFibers
        Just key -> insert key fiber transactionFibers
    put
      s
        { transactionFibers = stateFibers
        , timedTransactionChildren = insert identity { fiber, settled } timedTransactionChildren
        }
      stateAVar
    put true registered
    pure fiber

-- Stop the dispatcher before calling this; other runtime writers must be stopped separately.
stopTrackedTimedTransactions :: AVar PerspectivesState -> Aff Unit
stopTrackedTimedTransactions stateAVar = do
  fibers <- _.timedTransactionChildren <$> read stateAVar
  for_ (values fibers) (killFiber (error "Stopping timed transaction") <<< _.fiber)

type RuntimeServices = { persistence :: Maybe (Fiber Unit), others :: Array (Fiber Unit) }

-- | Stop the running PDR. When the callback reports success, all accepted work has been finished and saved
-- | and this PDR writes nothing any more; its databases can then be closed. After a failure the PDR keeps
-- | running, so stopping can be tried again. The caller must no longer hand it requests.
-- | Work that is scheduled for later is not carried out.
stopPDR :: ({ success :: Boolean, reason :: Nullable String } -> Effect Unit) -> Effect Unit
stopPDR callback = void $ runAff handler do
  mstate <- liftEffect $ Ref.read globalStateRef
  for_ mstate \state -> stopRuntime state runningServicesRef
  liftEffect $ Ref.write Nothing globalStateRef
  where
  handler (Left e) = do
    logPerspectivesError $ Custom $ "Could not stop the PDR: " <> show e
    callback { success: false, reason: toNullable $ Just $ message e }
  handler (Right _) = callback { success: true, reason: toNullable Nothing }

-- | How far the recovery of this copy is, as JSON; null if it has nothing to do with recovery.
recoveryProgress :: ({ success :: Boolean, status :: Nullable String } -> Effect Unit) -> Effect Unit
recoveryProgress callback = void $ runAff handler do
  mstate <- liftEffect $ Ref.read globalStateRef
  case mstate of
    Just state -> runPerspectivesWithState recoveryStatus state
    Nothing -> throwError $ error "The PDR is not running"
  where
  handler (Left e) = do
    logPerspectivesError $ Custom $ "Could not tell how far recovery is: " <> show e
    callback { success: false, status: toNullable Nothing }
  handler (Right status) = callback { success: true, status: toNullable $ JSON.writeJSON <$> status }

-- | Go on without the contacts who have not answered. The host hears when it is done.
continueWithoutContacts :: Effect Unit
continueWithoutContacts = void $ runAff handler do
  mstate <- liftEffect $ Ref.read globalStateRef
  for_ mstate $ runPerspectivesWithState (continueWithoutUnanswered <* makeDurable)
  where
  handler (Left e) = logPerspectivesError $ Custom $ "Could not go on without the other contacts: " <> show e
  handler (Right _) = pure unit

beginRecoveryKey :: String
beginRecoveryKey = "beginRecovery"

stopRuntime :: AVar PerspectivesState -> Ref RuntimeServices -> Aff Unit
stopRuntime state servicesRef = do
  -- Requests of the user are carried out in order, so this waits for all of them.
  runPerspectivesWithState (withTransactionPriority UserTransaction $ pure unit) state
  held <- empty
  void $ forkAff do
    result <- try $ runPerspectivesWithState (withTransactionPriority BackgroundTransaction $ hold held) state
    case result of
      Left e -> put (Left e) held
      Right _ -> pure unit
  take held >>= case _ of
    Left e -> throwError e
    -- Work that was triggered by the last changes. It can trigger more.
    Right settled | not (null settled) -> do
      for_ settled (try <<< joinFiber)
      stopRuntime state servicesRef
    Right _ -> do
      { others } <- liftEffect $ Ref.read servicesRef
      for_ others (killFiber $ error "Stopping the PDR")
      stopTrackedTimedTransactions state
      client <- runPerspectivesWithState stompClient state
      liftEffect do
        for_ client deactivate
        Ref.write { persistence: Nothing, others: [] } servicesRef
  where
  -- Once everything is saved this never ends: it keeps the queue and the transaction flag, so that no
  -- transaction can start any more.
  hold :: AVar (Either Error (Array (Fiber Unit))) -> MonadPerspectives Unit
  hold held = do
    flag <- transactionFlag
    withTransactionOwnership flag do
      timing <- gets _.transactionWithTiming
      settled <- liftAff do
        reply <- empty
        put (ReportSettledTransactions reply) timing
        take reply
      when (null settled) do
        { persistence } <- liftEffect $ Ref.read servicesRef
        liftAff $ for_ persistence (killFiber $ error "Stopping the PDR")
        -- This transaction scope is the last one, so what it saves can be made permanent.
        catchError (saveMarkedResourcesStrict *> makeDurable) \e -> do
          liftAff do
            restarted <- forkAff $ forkDatabasePersistence state
            liftEffect $ Ref.modify_ _ { persistence = Just restarted } servicesRef
          throwError e
      liftAff $ put (Right settled) held
      when (null settled) $ liftAff never

unregisterTransactionFiber :: String -> StateIdentifier -> AVar PerspectivesState -> Aff Unit
unregisterTransactionFiber instanceId stateId stateAVar = do
  s@{ transactionFibers } <- take stateAVar
  put s { transactionFibers = delete (Tuple instanceId stateId) transactionFibers } stateAVar

forkDatabasePersistence :: AVar PerspectivesState -> Aff Unit
forkDatabasePersistence state = do
  -- TODO. Read this from state.
  persist false
  where
  persist :: Boolean -> Aff Unit
  persist failedBefore = do
    delay (Milliseconds 10000.0)
    -- A save that is cut off would leave its resource locked in the cache.
    failed <- invincible $ try (runPerspectivesWithState makeDurable state) >>= case _ of
      Left e -> do
        logPerspectivesError (Custom $ "Could not complete saving resources without an error: " <> show e)
        runPerspectivesWithState (getCurrentLanguage >>= pushSystemMessage <<< notSavedMessage) state
        pure true
      Right _ -> do
        when failedBefore $ runPerspectivesWithState showEscalationNotice state
        pure false
    persist failed

  notSavedMessage :: String -> String
  notSavedMessage language =
    if String.take 2 language == "nl" then "Uw laatste wijzigingen zijn nog niet opgeslagen"
    else "Your latest changes have not been saved yet"

remoteBackupInterval :: Milliseconds
remoteBackupInterval = Milliseconds 900000.0

forkRemoteBackups :: String -> AVar PerspectivesState -> Aff Unit
forkRemoteBackups url state = do
  result <- try $ runPerspectivesWithState (backupUserDatabases url) state
  case result of
    Left e -> logPerspectivesError $ Custom $ "Could not complete automatic remote backup: " <> show e
    Right _ -> pure unit
  delay remoteBackupInterval
  forkRemoteBackups url state

backupUserDatabases :: String -> MonadPerspectives Unit
backupUserDatabases url = do
  saveMarkedResourcesStrict
  entities <- entitiesDatabaseName
  models <- modelsDatabaseName
  invertedQueries <- invertedQueryDatabaseName
  post <- postDatabaseName
  resourceVersions <- resourceVersionDatabaseName
  deltaStore <- deltaStoreDatabaseName
  pendingTransactions <- pendingTransactionDatabaseName
  peerDelivery <- peerDeliveryDatabaseName
  causal <- causalDatabaseName
  quarantine <- quarantineDatabaseName
  results <- for [ models, entities, invertedQueries, post, resourceVersions, deltaStore, pendingTransactions, peerDelivery, causal, quarantine ] \source ->
    catchError
      ( do
          let target = url <> source
          createDatabase target
          replicateDatabaseChecked source target
          pure Nothing
      )
      \e -> do
        logPerspectivesError $ Custom $ "Could not back up database " <> source <> ": " <> show e
        pure $ Just source
  case catMaybes results of
    [] -> pure unit
    failed -> throwError $ error $ "Automatic backup incomplete; failed databases: " <> show failed

forkJustInTimeModelLoader :: AVar JustInTimeModelLoad -> Aff Unit
forkJustInTimeModelLoader modelToLoadAVar = run
  where
  run :: Aff Unit
  run = do
    modelLoad <- take modelToLoadAVar
    case modelLoad of
      LoadModel dfId reply -> do
        -- The requester executes this computation, retaining its ownership and cancellation.
        put
          ( catchError
              ( runEmbeddedIfNecessary doNotShareWithPeers (ENR $ EnumeratedRoleType sysUser) do
                  lift $ debugInstall $ "Will just-in-time load " <> show dfId
                  void $ addModelToLocalStore dfId isInitialLoad
              )
              \e -> do
                liftAff $ logPerspectivesError $ Custom $ "Just-in-time model load failed, because: " <> show e
                throwError e
          )
          reply
        run
      Stop -> pure unit

forkReferentialIntegrityFixer :: AVar IntegrityFix -> Aff Unit
forkReferentialIntegrityFixer missingResourceAVar = run
  where
  run :: Aff Unit
  run = do
    integrityFix <- take missingResourceAVar
    case integrityFix of
      Missing missingResource hotline -> do
        put
          ( do
              result <- try $ fixReferences missingResource
              case result of
                Left e -> do
                  liftAff $ logPerspectivesError $ Custom $ "Fixing referential integrity failed, because: " <> show e
                  pure $ FixFailed $ show e
                Right restored -> pure $ if restored then FixRestored else FixUnavailable
          )
          hotline
        run
      -- This we never send, currently.
      StopFixing -> pure unit

handleError :: forall a. (Either Error a -> Effect Unit)
handleError (Left e) = logPerspectivesError $ Custom $ "An error condition: " <> (show e)
handleError (Right _) = pure unit

createAccount :: UserName -> Foreign -> RuntimeOptions -> Nullable Foreign -> ({ success :: Boolean, reason :: Nullable String } -> Effect Unit) -> Effect Unit
createAccount perspectivesUser rawPouchdbUser runtimeOptions nullableIdentityDocument callback = void $ runAff handler
  case decodePouchdbUser' rawPouchdbUser of
    Left e -> throwError (error $ "Wrong format for parameter 'rawPouchdbUser' in createAccount: " <> (show e))
    Right (pouchdbUser :: PouchdbUser) -> createAccount_ pouchdbUser runtimeOptions (toMaybe nullableIdentityDocument)

  where
  handler :: Either Error Unit -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in createAccount: " <> (show e)
    callback { success: false, reason: toNullable $ Just $ show e }
  handler (Right _) = do
    logPerspectivesError $ Custom $ "Created an account " <> perspectivesUser
    callback { success: true, reason: toNullable Nothing }

createAccount_ :: PouchdbUser -> RuntimeOptions -> Maybe Foreign -> Aff Unit
createAccount_ pouchdbUser runtimeOptions maybeIdentityDocument = do
  -- Set the current PDR version.
  idbSet "CurrentPDRVersion" (unsafeCoerce pdrVersion)

  transactionFlag <- new true
  brokerService <- empty
  transactionWithTiming <- empty
  modelToLoad <- empty
  missingResource <- empty
  typeToBeFixed <- empty
  userIntegrityChoice <- empty
  state <- getCurrentLanguageFromIDB >>= new <<< newPerspectivesState
    pouchdbUser
    transactionFlag
    transactionWithTiming
    modelToLoad
    runtimeOptions
    brokerService
    missingResource
    typeToBeFixed
    userIntegrityChoice

  -- Register the function that delivers user integrity choices from the frontend.
  liftEffect $ Proxy.registerPutUserIntegrityChoice \choice -> launchAff_ do
    s <- read state
    put choice s.userIntegrityChoice

  -- Fork aff to load models just in time.
  void $ forkAff $ forkJustInTimeModelLoader modelToLoad
  -- Fork aff to restore referential integrity (captured so we can kill it when done).
  integrityFiber <- forkAff $ forkReferentialIntegrityFixer missingResource
  -- Fork aff to save to the database (captured so we can kill it when done).
  persistenceFiber <- forkAff $ forkDatabasePersistence state

  -- Set up.
  runPerspectivesWithState
    ( do
        addAllExternalFunctions
        signingKey <- getPrivateKey
        transportKey <- getTransportPrivateKey
        modify \(s@{ runtimeOptions: ro }) -> s { runtimeOptions = ro { privateKey = unsafeCoerce signingKey, transportPrivateKey = unsafeCoerce transportKey } }
        getSystemIdentifier >>= createUserDatabases
        setupUser (UninterpretedTransactionForPeer <$> maybeIdentityDocument)
        saveMarkedResources
    )
    state
  -- Stop the JIT model loader (it handles Stop gracefully).
  put Stop modelToLoad
  -- Kill the daemon fibers that have no stop signal of their own.
  let done = error "createAccount_ complete"
  killFiber done integrityFiber
  killFiber done persistenceFiber

reCreateInstances :: Foreign -> RuntimeOptions -> (Boolean -> Effect Unit) -> Effect Unit
reCreateInstances rawPouchdbUser options callback = void $ runAff handler
  do
    case decodePouchdbUser' rawPouchdbUser of
      Left _ -> throwError (error "Wrong format for parameter 'rawPouchdbUser' in reCreateInstances")
      Right (pouchdbUser :: PouchdbUser) -> do
        transactionFlag <- new true
        brokerService <- empty
        transactionWithTiming <- empty
        modelToLoad <- empty
        missingResource <- empty
        typeToBeFixed <- empty
        userIntegrityChoice <- empty
        state <- getCurrentLanguageFromIDB >>= new <<< newPerspectivesState
          pouchdbUser
          transactionFlag
          transactionWithTiming
          modelToLoad
          options
          brokerService
          missingResource
          typeToBeFixed
          userIntegrityChoice
        -- Fork aff to restore referential integrity
        void $ forkAff $ forkReferentialIntegrityFixer missingResource
        -- Register the function that delivers user integrity choices from the frontend.
        liftEffect $ Proxy.registerPutUserIntegrityChoice \choice -> launchAff_ do
          s <- read state
          put choice s.userIntegrityChoice
        runPerspectivesWithState
          ( do
              -- Clear the databases.
              clearUserDatabase
              clearPostDatabase
              -- clear the caches, otherwise nothing happens.
              resetCaches
              addAllExternalFunctions
              signingKey <- getPrivateKey
              transportKey <- getTransportPrivateKey
              modify \(s@{ runtimeOptions }) -> s { runtimeOptions = runtimeOptions { privateKey = unsafeCoerce signingKey, transportPrivateKey = unsafeCoerce transportKey } }
              getSystemIdentifier >>= createUserDatabases
              reSetupUser
              saveMarkedResources
          )
          state
  where
  handler :: Either Error Unit -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in reCreateInstances: " <> (show e)
    callback false
  handler (Right _) = do
    logPerspectivesError $ Custom $ "Succesfully re-created the instances of this installation."
    callback true

-- | This is for development only! Assumes the user identifier equals the user name.
resetAccount :: UserName -> Foreign -> RuntimeOptions -> (Boolean -> Effect Unit) -> Effect Unit
resetAccount usr rawPouchdbUser options callback = void $ runAff handler
  do
    case decodePouchdbUser' rawPouchdbUser of
      Left _ -> throwError (error "Wrong format for parameter 'rawPouchdbUser' in resetAccount")
      Right (pouchdbUser :: PouchdbUser) -> do
        transactionFlag <- new true
        brokerService <- empty
        transactionWithTiming <- empty
        modelToLoad <- empty
        missingResource <- empty
        typeToBeFixed <- empty
        userIntegrityChoice <- empty
        state <- getCurrentLanguageFromIDB >>= new <<< newPerspectivesState
          pouchdbUser
          transactionFlag
          transactionWithTiming
          modelToLoad
          options
          brokerService
          missingResource
          typeToBeFixed
          userIntegrityChoice
        runPerspectivesWithState
          ( do
              ( catchError
                  do
                    -- Get all Channels
                    getChannels <- getRoleFunction "sys:PerspectivesSystem$Channels"
                    system <- getMySystem
                    (channels :: Array ContextInstance) <- (ContextInstance system) ##= getChannels >=> context
                    -- End their replication
                    void $ withCouchdbUrl \url -> for_ channels (endChannelReplication url)
                    -- remove the databases
                    getChannelDbId <- getPropertyFunction "sys:Channel$External$ChannelDatabaseName"
                    for_ channels \c -> (c ##>> externalRole >=> getChannelDbId) >>= deleteDb <<< unwrap
                  \e -> logPerspectivesError $ Custom $ "Could not delete channel databases because: " <> show e
              )
              clearUserDatabase
              clearModelDatabase
              clearPostDatabase
              -- clear the caches, otherwise nothing happens.
              resetCaches
              addAllExternalFunctions
              signingKey <- getPrivateKey
              transportKey <- getTransportPrivateKey
              modify \(s@{ runtimeOptions }) -> s { runtimeOptions = runtimeOptions { privateKey = unsafeCoerce signingKey, transportPrivateKey = unsafeCoerce transportKey } }
              getSystemIdentifier >>= createUserDatabases
              setupUser Nothing
              saveMarkedResources
          )
          state
  where

  clearModelDatabase :: MonadPerspectives Unit
  clearModelDatabase = do
    dbname <- modelsDatabaseName
    catchError (deleteDatabase dbname)
      \_ -> pure unit
    -- If this is a remote (Couchdb) database, set a security policy:
    mcouchdbUrl <- gets _.couchdbUrl
    case mcouchdbUrl of
      Nothing -> pure unit
      _ -> do
        -- databaseInfo runs through withDatabase, which creates the connector, ensures authentication and ensure the remote DB exists.
        void $ databaseInfo dbname
        -- Now set the security document such that there is no role restriction for members.
        -- (only applies to Couchdb backends).
        void $ withCouchdbUrl \url -> setSecurityDocument url dbname
          (SecurityDocument { admins: { names: Just [], roles: [ "_admin" ] }, members: { names: Just [], roles: [] } })

  handler :: Either Error Unit -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in resetAccount: " <> (show e)
    callback false
  handler (Right _) = do
    logPerspectivesError $ Custom $ "Reset the account " <> usr
    callback true

clearPostDatabase :: MonadPerspectives Unit
clearPostDatabase = do
  dbname <- postDatabaseName
  catchError (deleteDatabase dbname)
    \_ -> pure unit
  void $ databaseInfo dbname

clearUserDatabase :: MonadPerspectives Unit
clearUserDatabase = do
  userDatabaseName <- entitiesDatabaseName
  catchError (deleteDatabase userDatabaseName)
    \_ -> pure unit
  void $ databaseInfo userDatabaseName

deleteDb :: DatabaseName -> MonadPerspectives Unit
deleteDb dbname = do
  r <- try (deleteDatabase dbname)
  case r of
    Left e -> logPerspectivesError $ Custom (show e)
    Right _ -> pure unit

-- NOTE: Only local databases are removed.
removeAccount :: UserName -> Foreign -> (Boolean -> Effect Unit) -> Effect Unit
removeAccount usr rawPouchdbUser callback = void $ runAff handler
  do
    case decodePouchdbUser' rawPouchdbUser of
      Left _ -> throwError (error "Wrong format for parameter 'rawPouchdbUser' in removeAccount")
      Right (pdbu :: PouchdbUser) -> do
        (pouchdbUser :: PouchdbUser) <- pure
          { systemIdentifier: pdbu.systemIdentifier
          , perspectivesUser: pdbu.perspectivesUser
          , userName: pdbu.userName
          , password: pdbu.password
          , couchdbUrl: pdbu.couchdbUrl
          }
        transactionFlag <- new true
        brokerService <- empty
        transactionWithTiming <- empty
        modelToLoad <- empty
        typeToBeFixed <- empty
        missingResource <- empty
        userIntegrityChoice <- empty
        state <- getCurrentLanguageFromIDB >>= new <<< newPerspectivesState
          pouchdbUser
          transactionFlag
          transactionWithTiming
          modelToLoad
          defaultRuntimeOptions
          brokerService
          missingResource
          typeToBeFixed
          userIntegrityChoice
        runPerspectivesWithState
          do
            -- remove the databases
            entitiesDatabaseName >>= deleteDb
            modelsDatabaseName >>= deleteDb
            postDatabaseName >>= deleteDb
            invertedQueryDatabaseName >>= deleteDb
            -- Remove recovery databases, too.
            entitiesDatabaseName >>= deleteDb <<< ((<>) "_recovery")
            modelsDatabaseName >>= deleteDb <<< ((<>) "_recovery")
            liftAff clear
          state
  where
  handler :: Either Error Unit -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in removeAccount: " <> (show e)
    callback false
  handler (Right _) = do
    logPerspectivesError $ Custom $ "removeAccount an account " <> usr
    callback true

-- | Recompiles all models in an installation. Use this function when the definition of the DomeinFile
-- | has changed. The local models directory of the user that is provided, will have the freshly compiled
-- | DomeinFiles, so this user can be booted. 
recompileLocalModels :: Foreign -> (Boolean -> Effect Unit) -> Effect Unit
recompileLocalModels rawPouchdbUser callback = void $ runAff handler
  do
    case decodePouchdbUser' rawPouchdbUser of
      Left e -> throwError (error "Wrong format for parameter 'rawPouchdbUser' in resetAccount")
      Right (pouchdbUser :: PouchdbUser) -> do
        transactionFlag <- new true
        brokerService <- empty
        transactionWithTiming <- empty
        modelToLoad <- empty
        missingResource <- empty
        typeToBeFixed <- empty
        userIntegrityChoice <- empty
        state <- getCurrentLanguageFromIDB >>= new <<< newPerspectivesState
          pouchdbUser
          transactionFlag
          transactionWithTiming
          modelToLoad
          defaultRuntimeOptions
          brokerService
          missingResource
          typeToBeFixed
          userIntegrityChoice
        runPerspectivesWithState
          do
            (getinstalledModelCuids fromLocalModels >>= setModelUris)
            addIndexedNames
            RECOMPILE.recompileLocalModels
          state
  where
  handler :: Either Error Boolean -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in recompileLocalModels: " <> (show e)
    callback false
  handler (Right e) = do
    logPerspectivesError $ Custom $ "Basic models recompiled!"
    callback e

retrieveAllCredentials :: MonadPerspectives Unit
retrieveAllCredentials = do
  -- All instances with type model://perspectives.domains#System$WithCredentials.
  (roleInstances :: Array RoleInstance) <- entitiesDatabaseName >>= \db -> getSafeViewOnDatabase db "defaultViews/credentialsView" (NoKey :: Keys String)
  userNameGetter <- getterFromPropertyType (CP $ CalculatedPropertyType userWithCredentialsUsername)
  rows :: Array (Tuple String Credential) <- foldM
    -- Password and AuthorizedDomain are optional properties: a role without them simply has no credentials (to be skipped silently).
    ( \rows' roleId -> (try (roleId ##= getPropertyFromTelescope (EnumeratedPropertyType userWithCredentialsPassword))) >>=
        handlePerspectRolError' "retrieveAllCredentials_Password" rows'
          \pws -> case head pws of
            Nothing -> pure rows'
            Just pw -> (try (roleId ##= getPropertyFromTelescope (EnumeratedPropertyType userWithCredentialsAuthorizedDomain))) >>=
              handlePerspectRolError' "retrieveAllCredentials_AuthorizedDomain" rows'
                ( \authorizedDomains -> case head authorizedDomains of
                    Nothing -> pure rows'
                    Just authorizedDomain -> (try (roleId ##>> userNameGetter)) >>=
                      handlePerspectRolError' "retrieveAllCredentials_Username" rows'
                        (\username -> pure $ cons (Tuple (unwrap authorizedDomain) (Credential (takeGuid (unwrap username)) (unwrap pw))) rows')
                )
    )
    []
    roleInstances
  modify \s@{ couchdbCredentials } -> s { couchdbCredentials = couchdbCredentials <> Object.fromFoldable rows }

-- We just pass on these two proxy functions so they becomes available to the SharedWorker.
handleClientRequest :: Foreign
handleClientRequest = Proxy.handleClientRequest

receivePDRStatusMessageChannel :: Foreign
receivePDRStatusMessageChannel = Proxy.receivePDRStatusMessageChannel

-----------------------------------------------------------
-- LOG CONFIGURATION HELPERS (callable from JavaScript)
-----------------------------------------------------------

-- | Run a MonadPerspectives action against the globally stored state AVar.
-- | Silently does nothing if the PDR has not yet started.
runWithGlobalState :: MonadPerspectives Unit -> Effect Unit
runWithGlobalState action = do
  mState <- Ref.read globalStateRef
  case mState of
    Nothing -> pure unit
    Just state -> void $ runAff (\_ -> pure unit) (runPerspectivesWithState action state)

-- | Set the log threshold for a topic.
-- | `topic` must match one of the `LogTopic` constructor names (e.g. `"SYNC"`, `"MODEL"`).
-- | `level` must match one of the `LogLevel` constructor names (e.g. `"DEBUG"`, `"WARN"`, `"SILENT"`).
-- | Unknown names are ignored silently.
setLogLevelForTopic :: String -> String -> Effect Unit
setLogLevelForTopic topicStr levelStr =
  runWithGlobalState $ case parseLogTopic topicStr, parseLogLevel levelStr of
    Just topic, Just level -> do
      setTopicLogLevel topic level
      pdrLog topic Debug ("Log threshold set to " <> show level)
    _, _ -> pure unit

-- | Suppress all log output for a specific topic.
-- | `topic` must match one of the `LogTopic` constructor names (e.g. `"SYNC"`).
disableLogTopic :: String -> Effect Unit
disableLogTopic topicStr =
  runWithGlobalState $ case parseLogTopic topicStr of
    Just topic -> disableTopicLogging topic
    Nothing -> pure unit

-- | Suppress all log output from every topic.
disableLogging :: Effect Unit
disableLogging = runWithGlobalState disableAllLogging

-- | Parse a String into a LogTopic.
parseLogTopic :: String -> Maybe LogTopic
parseLogTopic "SYNC" = Just SYNC
parseLogTopic "BROKER" = Just BROKER
parseLogTopic "QUERY" = Just QUERY
parseLogTopic "PERSISTENCE" = Just PERSISTENCE
parseLogTopic "STATE" = Just STATE
parseLogTopic "AUTH" = Just AUTH
parseLogTopic "MODEL" = Just MODEL
parseLogTopic "UPGRADE" = Just UPGRADE
parseLogTopic "PARSER" = Just PARSER
parseLogTopic "COMPILER" = Just COMPILER
parseLogTopic "INSTALL" = Just INSTALL
parseLogTopic "DELTA" = Just DELTA
parseLogTopic "TEST" = Just TEST
parseLogTopic "RESOURCE" = Just RESOURCE
parseLogTopic "STARTUP" = Just STARTUP
parseLogTopic "ACTION" = Just ACTION
parseLogTopic "OTHER" = Just OTHER
parseLogTopic _ = Nothing

-- | Parse a String into a LogLevel.
parseLogLevel :: String -> Maybe LogLevel
parseLogLevel "TRACE" = Just Trace
parseLogLevel "DEBUG" = Just Debug
parseLogLevel "INFO" = Just Info
parseLogLevel "WARN" = Just Warn
parseLogLevel "ERROR" = Just Error
parseLogLevel "SILENT" = Just Silent
parseLogLevel _ = Nothing

recoverFromRecoveryPoint :: Foreign -> (Boolean -> Effect Unit) -> Effect Unit
recoverFromRecoveryPoint rawPouchdbUser callback = void $ runAff handler
  do
    case decodePouchdbUser' rawPouchdbUser of
      Left e -> throwError (error "Wrong format for parameter 'rawPouchdbUser' in resetAccount")
      Right (pouchdbUser :: PouchdbUser) -> do
        transactionFlag <- new true
        brokerService <- empty
        transactionWithTiming <- empty
        modelToLoad <- empty
        missingResource <- empty
        typeToBeFixed <- empty
        userIntegrityChoice <- empty
        state <- getCurrentLanguageFromIDB >>= new <<< newPerspectivesState
          pouchdbUser
          transactionFlag
          transactionWithTiming
          modelToLoad
          defaultRuntimeOptions
          brokerService
          missingResource
          typeToBeFixed
          userIntegrityChoice
        runPerspectivesWithState
          ( do
              entities <- entitiesDatabaseName
              models <- modelsDatabaseName
              void $ Persistence.recoverFromRecoveryPoint entities
              void $ Persistence.recoverFromRecoveryPoint models
              pure true
          )
          state
  where
  handler :: Either Error Boolean -> Effect Unit
  handler (Left e) = do
    logPerspectivesError $ Custom $ "An error condition in recoverFromRecoveryPoint: " <> (show e)
    callback false
  handler (Right e) = do
    logPerspectivesError $ Custom $ "Recovered from recovery point!"
    callback e
