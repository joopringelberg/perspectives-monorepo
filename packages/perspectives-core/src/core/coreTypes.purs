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

module Perspectives.CoreTypes
  ( (###=)
  , (###>)
  , (###>>)
  , (##=)
  , (##>)
  , (##>>)
  , ArrayWithoutDoubles(..)
  , Assumption
  , AssumptionRegister
  , AssumptionTracking
  , BrokerService
  , ConversationCache
  , ContextInstances
  , ContextPropertyValueGetter
  , CapturedBindings
  , CryptoKey'
  , DbName
  , DeltaCache
  , DomeinCache
  , module IndexedResource
  , InformedAssumption(..)
  , IntegrityFix(..)
  , IntegrityFixResult(..)
  , JustInTimeModelLoad(..)
  , class MonadPerspectivesWithState
  , LibEffect2
  , LibEffect3
  , LibFunc1
  , LibFunc2
  , LibFunc3
  , LogConfig
  , LogLevel(..)
  , LogTopic(..)
  , MP
  , MPQ
  , MPT
  , MonadPerspectives
  , MonadPerspectivesQuery
  , MonadPerspectivesTransaction
  , ObjectsGetter
  , OrderedDelta(..)
  , PendingSettledStack
  , PendingDrainGuard(..)
  , PendingDrainState
  , PerspectivesExtraState
  , PerspectivesState
  , PropertyValueGetter
  , QueryInstances
  , RepeatingTransaction(..)
  , ResourceDeltasCache
  , ResourceToBeStored(..)
  , ResourceVersionCache
  , RolInstances
  , RoleGetter
  , RoleInstanceDeltasCache
  , RoleNormalisationCache
  , RuntimeOptions
  , StorageScheme(..)
  , TrackingObjectsGetter
  , TranslationTable(..)
  , Translations(..)
  , TypeFix(..)
  , TypeKind(..)
  , TypeLevelGetter
  , TypeLevelResults
  , TypeToBeMapped(..)
  , Updater
  , Url
  , Warning
  , WithAssumptions
  , addPublicResource
  , assumption
  , class Cacheable
  , class HasPerspectivesState
  , class MonadPerspectivesClass
  , class Persistent
  , dbLocalName
  , evalMonadPerspectivesQuery
  , evalMonadPerspectivesQueryToMaybeObject
  , execMonadPerspectivesQuery
  , forceArray
  , forceTypeArray
  , getPS
  , invalidateDerivedCaches
  , invalidateRoleNormalisationCache
  , liftToInstanceLevel
  , mkLibEffect1
  , mkLibEffect2
  , mkLibEffect3
  , mkLibEffect4
  , mkLibEffect5
  , mkLibFunc1
  , mkLibFunc2
  , mkLibFunc3
  , mkLibFunc4
  , mkLibFunc5
  , modifyPS
  , newPendingSettledStack
  , newPendingDrainGuard
  , pushPendingSettledFrame
  , appendPendingSettled
  , popPendingSettledFrame
  , perspectivesState
  , removeInternally
  , representInternally
  , resourceIdToBeStored
  , resourceToBeStored
  , retrieveInternally
  , runMonadPerspectives
  , runMonadPerspectivesQuery
  , runMonadPerspectivesQueryToObject
  , runTypeLevelToArray
  , runTypeLevelToMaybeObject
  , runTypeLevelToObject
  , theCache
  , type (##>)
  , type (~~>)
  , type (~~~>)
  , typeOfInstance
  ) where

import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Error.Class (class MonadError, class MonadThrow)
import Control.Monad.Except (ExceptT)
import Control.Monad.Reader (ReaderT, ask, lift)
import Control.Monad.Writer (WriterT, runWriterT)
import Data.Array (cons, foldMap, foldl, foldr, head, union)
import Data.Array (uncons) as Array
import Data.Eq.Generic (genericEq)
import Data.Foldable (class Foldable)
import Data.Generic.Rep (class Generic)
import Data.Map (Map)
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap)
import Data.Nullable (Nullable)
import Data.Ord.Generic (genericCompare)
import Data.Show.Generic (genericShow)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, Fiber, throwError)
import Effect.Aff.AVar (AVar, empty, put, read, take)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (Error, error)
import Effect.Ref (Ref)
import Effect.Ref (new, modify_, read, write) as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign (Foreign)
import Foreign.Object (Object)
import Foreign.Object as F
import LRUCache (Cache, defaultCreateOptions, defaultGetOptions, delete, get, newCache, set)
import Perspectives.AMQP.Stomp (ConnectAndSubscriptionParameters, StompClient)
import Perspectives.ApiTypes (CorrelationIdentifier)
import Perspectives.Couchdb.Revision (class Revision)
import Perspectives.DependencyTracking.Array.Trans (ArrayT(..), runArrayT)
import Perspectives.DomeinFile (DomeinFile)
import Perspectives.External.HiddenFunctionCache (HiddenFunctionDescription)
import Perspectives.InstanceRepresentation (PerspectContext, PerspectRol)
import Perspectives.InvertedQuery (InvertedQuery)
import Perspectives.Persistence.DeltaStoreTypes (DeltaStoreRecord)
import Perspectives.Persistence.State (getSystemIdentifier)
import Perspectives.Persistence.Types (PouchdbState, MonadPouchdb, runMonadPouchdbWithState)
import Perspectives.Persistent.ChangesFeed (EventSource)
import Perspectives.Query.QueryTypes (RoleInContext)
import Perspectives.Repetition (Duration)
import Perspectives.Representation.Action (StartMoment)
import Perspectives.Representation.Class.Identifiable (class Identifiable, identifier)
import Perspectives.Representation.CNF (CNF)
import Perspectives.Representation.InstanceIdentifiers (ContextInstance(..), RoleInstance(..), Value)
import Perspectives.Representation.ThreeValuedLogic (ThreeValuedLogic)
import Perspectives.Representation.TypeIdentifiers (ContextType, EnumeratedPropertyType, EnumeratedRoleType, ResourceType, RoleType, StateIdentifier)
import Perspectives.ResourceIdentifiers.Parser (pouchdbDatabaseName)
import Perspectives.SideCar.PhantomTypedNewtypes (ModelUri, Readable, Stable)
import Perspectives.Sync.Transaction (Transaction)
import Perspectives.IndexedResource (IndexedResource(..)) as IndexedResource
import Perspectives.TransactionQueue (TransactionQueue)
import Prelude (class Eq, class Monad, class Monoid, class Ord, class Semigroup, class Show, Unit, bind, compare, discard, eq, pure, show, unit, ($), (<$>), (<<<), (<>), (*>), (>>=))
import Simple.JSON (class ReadForeign, class WriteForeign)
import Unsafe.Coerce (unsafeCoerce)

-----------------------------------------------------------
-- PERSPECTIVESSTATE
-----------------------------------------------------------
type ContextInstances = Cache (AVar PerspectContext)
type RolInstances = Cache (AVar PerspectRol)
type DomeinCache = Cache (AVar (DomeinFile Stable))

type RoleNormalisationCache = Cache (CNF RoleInContext)

type QueryInstances = Cache (Array InvertedQuery)

-- | In-memory cache for individual DeltaStoreRecord values, keyed by document ID.
type DeltaCache = Cache DeltaStoreRecord

-- | In-memory cache for resource version numbers, keyed by safe resource key.
type ResourceVersionCache = Cache Int

-- | In-memory cache for getDeltasForResource results, keyed by safe resource key.
type ResourceDeltasCache = Cache (Array DeltaStoreRecord)

-- | In-memory cache for getDeltasForRoleInstance results, keyed by safe role instance ID.
type RoleInstanceDeltasCache = Cache (Array DeltaStoreRecord)

-- | Decoded conversations.json values, keyed by stable model URI.
type ConversationCache = Object Foreign

type BrokerService = ConnectAndSubscriptionParameters (url :: String)

type CapturedBindings = Array (Tuple String (Array String))

type PerspectivesState = PouchdbState PerspectivesExtraState

type PerspectivesExtraState =
  -- Caching instances
  ( rolInstances :: RolInstances

  , contextInstances :: ContextInstances

  -- Caching Domein files
  , domeinCache :: DomeinCache

  , roleNormalisationCache :: RoleNormalisationCache

  , queryCache :: QueryInstances

  -- Caching individual deltas by document ID
  , deltaCache :: DeltaCache

  -- Caching resource version numbers by safe resource key
  , resourceVersionCache :: ResourceVersionCache

  -- Caching getDeltasForResource results by safe resource key
  , resourceDeltasCache :: ResourceDeltasCache

  -- Caching getDeltasForRoleInstance results by safe role instance ID
  , roleInstanceDeltasCache :: RoleInstanceDeltasCache

  , queryAssumptionRegister :: AssumptionRegister

  , indexedRoles :: Object RoleInstance

  , indexedContexts :: Object ContextInstance

  , post :: Maybe EventSource

  , developmentRepository :: String

  -- Do not confuse with transactionFlag! This member is used for numbering transactions that are sent to peers.
  , transactionNumber :: Int

  , brokerService :: AVar BrokerService

  , stompClient :: Maybe StompClient

  -- | Factory used to create a Stomp client for the given broker URL.
  -- | Defaults to the real `createStompClient` implementation.
  -- | In tests this field can be replaced with a stub factory that creates an
  -- | in-process message-bus client, so no real RabbitMQ connection is required.
  , stompClientFactory :: String -> Effect StompClient

  , warnings :: Array Warning

  -- Do not confuse with transactionNumber! This member is used in runMonadPerspectivesTransaction.
  , transactionFlag :: AVar Boolean
  , transactionQueue :: TransactionQueue

  , transactionWithTiming :: AVar RepeatingTransaction

  , modelToLoad :: AVar JustInTimeModelLoad

  , transactionFibers :: Map (Tuple String StateIdentifier) (Fiber Unit)

  -- | `settled` marks follow-up work that is due now, as opposed to work that waits for its moment.
  , timedTransactionChildren :: Map String { fiber :: Fiber Unit, settled :: Boolean }

  , typeToStorage :: Map ResourceType StorageScheme

  -- We want to check on locally stored roles filled with these roles.
  , publicRolesJustLoaded :: Array RoleInstance

  , runtimeOptions :: RuntimeOptions

  -- We treat the entities as Foreign here and force them to be instances of i in Persistent when we store them into the database.
  , entitiesToBeStored :: Array ResourceToBeStored

  -- | See Perspectives.Persistence.Durability.
  , effectsAfterTransaction :: Array (Effect Unit)
  , acknowledgements :: Array (Effect Unit)

  , missingResource :: AVar IntegrityFix

  -- | An AVar used to deliver the end-user's choice when a missing resource is
  -- | detected.  The integrity-fixer fiber blocks on this AVar after it has sent
  -- | a "requestUserIntegrityChoice" status message to the frontend.  The
  -- | frontend puts `true` (restore) or `false` (remove) into this AVar via the
  -- | `resolveUserIntegrityChoice` API call.
  , userIntegrityChoice :: AVar Boolean

  , currentLanguage :: String

  , translations :: Object TranslationTable

  , conversations :: ConversationCache

  , setPDRStatus :: String -> String -> String -> Unit

  , typeToBeFixed :: AVar TypeFix

  , modelUnderCompilation :: Maybe (ModelUri Readable)

  , modelUris :: Map (ModelUri Readable) (ModelUri Stable)

  , logConfig :: LogConfig

  -- | Optional ANSI color escape prefix used to color full log messages for this PDR instance.
  -- | Use `Nothing` for uncolored output.
  , logColor :: Maybe String

  -- | A stack of frames, one per currently open (nested) runMonadPerspectivesTransaction' call.
  -- | `scheduleSettledTransaction` appends to the top frame instead of dispatching immediately, so that
  -- | a "once settled" continuation is only handed to `transactionWithTiming` after the transaction that
  -- | scheduled it (including everything it triggered) has actually finished. See transaction-execution.md.
  , pendingSettledTransactions :: PendingSettledStack

  -- | Re-entrancy guard for draining the PendingTransactionStore.
  -- | See Perspectives.Sync.PendingTransactions and docsources/delta-ordering.md §10.3.
  , pendingTransactionDrain :: PendingDrainGuard
  )

type Warning = { message :: String, error :: String, externalRoleId :: String, contextName :: String }

-----------------------------------------------------------
-- STRUCTURED LOGGING
-----------------------------------------------------------
data LogTopic = SYNC | BROKER | QUERY | PERSISTENCE | STATE | AUTH | MODEL | UPGRADE | PARSER | COMPILER | INSTALL | DELTA | TEST | RESOURCE | STARTUP | ACTION | OTHER

instance Show LogTopic where
  show SYNC = "SYNC"
  show BROKER = "BROKER"
  show QUERY = "QUERY"
  show PERSISTENCE = "PERSISTENCE"
  show STATE = "STATE"
  show AUTH = "AUTH"
  show MODEL = "MODEL"
  show UPGRADE = "UPGRADE"
  show PARSER = "PARSER"
  show COMPILER = "COMPILER"
  show INSTALL = "INSTALL"
  show DELTA = "DELTA"
  show TEST = "TEST"
  show RESOURCE = "RESOURCE"
  show STARTUP = "STARTUP"
  show ACTION = "ACTION"
  show OTHER = "OTHER"

instance Eq LogTopic where
  eq t1 t2 = show t1 `eq` show t2

instance Ord LogTopic where
  compare t1 t2 = compare (show t1) (show t2)

data LogLevel = Trace | Debug | Info | Warn | Error | Silent

derive instance eqLogLevel :: Eq LogLevel

-- Ord is derived from the order of the constructors, so Trace < Debug < Info < Warn < Error < Silent
derive instance ordLogLevel :: Ord LogLevel

instance showLogLevel :: Show LogLevel where
  show Trace = "TRACE"
  show Debug = "DEBUG"
  show Info = "INFO"
  show Warn = "WARN"
  show Error = "ERROR"
  show Silent = "SILENT"

type LogConfig =
  { defaultLevel :: LogLevel
  , topicLevels :: Map LogTopic LogLevel
  }

-- | These are options that can be provided to the PDR at startup.
type RuntimeOptions =
  -- Default: true. Should be false when someone installs MyContexts on a second device.
  { isFirstInstallation :: Boolean
  -- Default: null. Provide a value to test setup of an experimental new System version.
  , useSystemVersion :: Nullable String
  -- Default: the CryptoKey object that has been created on setting up the installation. This is not extractable.
  , privateKey :: Maybe CryptoKey'
  -- Default: the CryptoKey object that has been created on setting up the installation. This is extractable.
  , publicKey :: Maybe CryptoKey'
  -- Default: the RSA-OAEP CryptoKey object that has been created on setting up the installation. This is not extractable.
  , transportPrivateKey :: Maybe CryptoKey'
  -- Default: the RSA-OAEP CryptoKey object that has been created on setting up the installation. This is extractable.
  , transportPublicKey :: Maybe CryptoKey'
  -- Default: the package number taken from package.json
  , myContextsVersion :: String
  }

foreign import data CryptoKey' :: Type

instance ReadForeign CryptoKey' where
  readImpl = pure <<< unsafeCoerce

instance WriteForeign CryptoKey' where
  writeImpl = unsafeCoerce

data RepeatingTransaction
  = TransactionWithTiming
      { transaction :: MonadPerspectivesTransaction Unit
      , interval :: Duration
      , instanceId :: String
      , stateId :: StateIdentifier
      , authoringRole :: RoleType
      , startMoment :: StartMoment
      , endMoment :: Maybe Duration
      }
  | RepeatNtimes
      { transaction :: MonadPerspectivesTransaction Unit
      , interval :: Duration
      , nrOfTimes :: Int
      , instanceId :: String
      , stateId :: StateIdentifier
      , authoringRole :: RoleType
      , startMoment :: StartMoment
      , endMoment :: Maybe Duration
      }
  | PostponedTransaction
      { transaction :: MonadPerspectivesTransaction Unit
      , instanceId :: String
      , stateId :: StateIdentifier
      , authoringRole :: RoleType
      , startMoment :: Duration
      }
  | SettledTransaction
      { transaction :: MonadPerspectivesTransaction Unit
      , instanceId :: String
      , stateId :: Maybe StateIdentifier
      , authoringRole :: RoleType
      , capturedBindings :: CapturedBindings
      }
  -- | Not a transaction: asks for the settled transactions that have been dispatched and are not finished.
  | ReportSettledTransactions (AVar (Array (Fiber Unit)))

-----------------------------------------------------------
-- PENDINGSETTLEDSTACK
-----------------------------------------------------------
-- | A mutable stack of frames of not-yet-dispatched `SettledTransaction`s.
-- | Each `runMonadPerspectivesTransaction'` call (top-level or embedded) pushes a fresh, empty frame
-- | before running its action, and pops (and drains) its own frame right before it finally raises the
-- | transaction flag again. `scheduleSettledTransaction` appends to the top frame instead of dispatching
-- | to `transactionWithTiming` right away. This nests correctly because embedded transactions push and
-- | pop their own frame around their own execution, so an outer frame is only drained after every
-- | frame nested inside it (including cascading automatic-action sub-transactions) has been drained first.
newtype PendingSettledStack = PendingSettledStack (Ref (Array (Array RepeatingTransaction)))

-- | Creates a new, empty stack. Takes a dummy argument to prevent the CAF from being shared.
newPendingSettledStack :: Unit -> PendingSettledStack
newPendingSettledStack _ = unsafePerformEffect (PendingSettledStack <$> Ref.new [])

pushPendingSettledFrame :: PendingSettledStack -> Effect Unit
pushPendingSettledFrame (PendingSettledStack ref) = Ref.modify_ (\stack -> [] `cons` stack) ref

appendPendingSettled :: PendingSettledStack -> RepeatingTransaction -> Effect Unit
appendPendingSettled (PendingSettledStack ref) rt = Ref.modify_ appendToTop ref
  where
  appendToTop :: Array (Array RepeatingTransaction) -> Array (Array RepeatingTransaction)
  appendToTop stack = case Array.uncons stack of
    Nothing -> [ [ rt ] ]
    Just { head: frame, tail } -> (frame <> [ rt ]) `cons` tail

-- | Pops the top frame off the stack, returning its (possibly empty) contents.
popPendingSettledFrame :: PendingSettledStack -> Effect (Array RepeatingTransaction)
popPendingSettledFrame (PendingSettledStack ref) = do
  stack <- Ref.read ref
  case Array.uncons stack of
    Nothing -> pure []
    Just { head: frame, tail } -> Ref.write tail ref *> pure frame

-----------------------------------------------------------
-- PENDINGDRAINGUARD
-----------------------------------------------------------
-- | `draining` is true while a drain of the PendingTransactionStore is running; `dirty` is set
-- | when another drain is requested meanwhile, so that the running drain makes another pass.
-- | `escalated` and `escalatedPeers` count the pending transactions that have been escalated to
-- | the user (delta-ordering.md §10.7) and their distinct authors, as of the end of the last drain.
newtype PendingDrainGuard = PendingDrainGuard (Ref PendingDrainState)

type PendingDrainState = { draining :: Boolean, dirty :: Boolean, escalated :: Int, escalatedPeers :: Int }

-- | Creates a new guard. Takes a dummy argument to prevent the CAF from being shared.
newPendingDrainGuard :: Unit -> PendingDrainGuard
newPendingDrainGuard _ = unsafePerformEffect (PendingDrainGuard <$> Ref.new { draining: false, dirty: false, escalated: 0, escalatedPeers: 0 })

data JustInTimeModelLoad = LoadModel (ModelUri Stable) (AVar (MonadPerspectives Unit)) | Stop

instance Show JustInTimeModelLoad where
  show (LoadModel uri _) = "LoadModel " <> unwrap uri
  show Stop = "Stop"

-----------------------------------------------------------
-- ASSUMPTIONS
-----------------------------------------------------------
-- | An Assumption is a combination of a resource (ContextInstance or RoleInstance) and a type
-- | (EnumeratedRoleType, CalculatedRoleType, EnumeratedPropertyType or CalculatedPropertyType).
-- | However, in the assumption administration we omit these newtypes.
type Assumption = Tuple String String

assumption :: String -> String -> Assumption
assumption = Tuple

-- | The AssumptionRegister is indexed by the two elements of an Assumption, in order.
-- | An instance of the AssumptionRegister is stored in PerspectivesState, so all functions operating on it
-- | must be run in MonadPerspectives.
-- | The CorrelationIdentifiers identify an effect and a query that depends (partly) on the assumption that it is
-- | registered with.
type AssumptionRegister = F.Object (F.Object (Array CorrelationIdentifier))

-----------------------------------------------------------
-- INFORMED ASSUMPTIONS
-----------------------------------------------------------
data InformedAssumption
  = RoleAssumption ContextInstance EnumeratedRoleType
  | Me ContextInstance
  -- Filler = filler role
  | Filler RoleInstance -- RoleInstance is the role with a binding
  -- FilledRolesAssumption fillerId filledContextType filledType
  | FilledRolesAssumption RoleInstance ContextType EnumeratedRoleType
  | AllFilledRolesAssumption RoleInstance
  | Property RoleInstance EnumeratedPropertyType
  | Context RoleInstance
  | External ContextInstance
  | State ContextInstance
  | RoleState RoleInstance

derive instance genericInformedAssumption :: Generic InformedAssumption _

instance eqInformedAssumption :: Eq InformedAssumption where
  eq = genericEq

instance showInformedAssumption :: Show InformedAssumption where
  show = genericShow

instance Ord InformedAssumption where
  compare = genericCompare

-----------------------------------------------------------
-- MONADPERSPECTIVES
-----------------------------------------------------------
-- | MonadPerspectives is a type alias for MonadPouchdb PerspectivesExtraState.
-- | It inherits all instances (Functor, Apply, Applicative, Bind, Monad, MonadEffect,
-- | MonadAff, MonadAsk (AVar PerspectivesState), MonadReader (AVar PerspectivesState),
-- | MonadThrow Error, MonadError Error, MonadRec, Alt) from MonadPouchdb.
-- | Use runMonadPerspectives to run a MonadPerspectives computation given the state AVar.
type MonadPerspectives = MonadPouchdb PerspectivesExtraState

-- | Run a MonadPerspectives action given the state AVar.
-- | The action gets its own, fresh variable bindings (they are not shared with other fibers).
runMonadPerspectives :: forall a. MonadPerspectives a -> AVar PerspectivesState -> Aff a
runMonadPerspectives = runMonadPouchdbWithState

type MP = MonadPerspectives

-----------------------------------------------------------
-- OBJECTSGETTER
-----------------------------------------------------------
type ObjectsGetter s o = s -> MP (Array o)

infixl 0 type ObjectsGetter as ##>

-----------------------------------------------------------
-- TYPELEVELGETTER
-----------------------------------------------------------
type TypeLevelResults o = ArrayT MP o

type TypeLevelGetter s o = s -> TypeLevelResults o

infixl 0 type TypeLevelGetter as ~~~>

-- | Use to make a TypeLevelGetter accept an array of values:
-- | forceArray >=> <some TypeLevelGetter> :: Array s ~~~> o
forceTypeArray :: forall a. Array a ~~~> a
forceTypeArray = ArrayT <<< pure

-----------------------------------------------------------
-- RUN TYPELEVELGETTER TO GET AN ARRAY OF RESULTS
-----------------------------------------------------------
-- | Run a TypeLevelGetter on its argument to obtain the Array of results in MonadPerspectives.
runTypeLevelToArray
  :: forall s o
   . s
  -> (s ~~~> o)
  -> MonadPerspectives (Array o)
runTypeLevelToArray a f = runArrayT (f a)

infixl 1 runTypeLevelToArray as ###=

-----------------------------------------------------------
-- OBTAIN JUST A SINGLE RESULT OR NOTHING (###>) FROM A TYPELEVELGETTER
-----------------------------------------------------------
runTypeLevelToMaybeObject :: forall s o. s -> (s ~~~> o) -> (MonadPerspectives) (Maybe o)
runTypeLevelToMaybeObject id tog = runTypeLevelToArray id tog >>= pure <<< head

infix 1 runTypeLevelToMaybeObject as ###>

-----------------------------------------------------------
-- OBTAIN A SINGLE RESULT OR AN ERROR (###>>) FROM A TYPELEVELGETTER
-----------------------------------------------------------
runTypeLevelToObject :: forall s o. Show s => s -> (s ~~~> o) -> (MonadPerspectives) o
runTypeLevelToObject id tog = runTypeLevelToArray id tog >>= \objects ->
  case head objects of
    Nothing -> throwError $ error $ "TypeLevelGetter returns no values for '" <> (show id) <> "'."
    (Just obj) -> pure obj

infix 1 runTypeLevelToObject as ###>>

-----------------------------------------------------------
-- MONADPERSPECTIVESQUERY
-----------------------------------------------------------
-- | The QueryEnvironment accumulates Assumptions.

type AssumptionTracking = (WriterT (ArrayWithoutDoubles InformedAssumption) MonadPerspectives)

type MonadPerspectivesQuery = ArrayT AssumptionTracking

type MPQ = MonadPerspectivesQuery

newtype ArrayWithoutDoubles a = ArrayWithoutDoubles (Array a)

derive instance newtypeArrayWithoutDoubles :: Newtype (ArrayWithoutDoubles a) _

instance semigroupArrayWithoutDoubles :: Eq a => Semigroup (ArrayWithoutDoubles a) where
  append (ArrayWithoutDoubles a1) (ArrayWithoutDoubles a2) = ArrayWithoutDoubles (a1 `union` a2)

instance monoidArrayWithoutDoubles :: Eq a => Monoid (ArrayWithoutDoubles a) where
  mempty = ArrayWithoutDoubles []

instance foldableArrayWithoutDoubles :: Eq a => Foldable ArrayWithoutDoubles where
  foldl f b (ArrayWithoutDoubles fa) = foldl f b fa
  foldr f b (ArrayWithoutDoubles fa) = foldr f b fa
  foldMap f (ArrayWithoutDoubles fa) = foldMap f fa

-----------------------------------------------------------
-- TRACKINGOBJECTSGETTER
-----------------------------------------------------------
type TrackingObjectsGetter s o = s -> MPQ o

infixl 5 type TrackingObjectsGetter as ~~>

-- | Use to make a TypeLevelGetter accept an array of values:
-- | forceArray >=> <some TypeLevelGetter> :: Array s ~~~> o
forceArray :: forall a. Array a ~~> a
forceArray = ArrayT <<< pure

type RoleGetter = ContextInstance ~~> RoleInstance

type PropertyValueGetter = RoleInstance ~~> Value

type ContextPropertyValueGetter = ContextInstance ~~> Value

-----------------------------------------------------------
-- RUN TRACKINGOBJECTSGETTER TO GET ASSUMPTIONS AND AN ARRAY OF RESULTS
-----------------------------------------------------------
-- | Run a TrackingObjectsGetter on its argument to obtain both the underlying assumptions and the Array of results in MonadPerspectives.
runMonadPerspectivesQuery
  :: forall s o
   . s
  -> (s ~~> o)
  -> (MonadPerspectives (WithAssumptions o))
runMonadPerspectivesQuery a f = runWriterT (runArrayT (f a))

type WithAssumptions o = Tuple (Array o) (ArrayWithoutDoubles InformedAssumption)

-----------------------------------------------------------
-- EVAL TRACKINGOBJECTSGETTER TO GET AN ARRAY OF RESULTS
-----------------------------------------------------------
-- | Apply a TrackingObjectsGetter to an argument to obtain an Array of results in MonadPerspectives.
evalMonadPerspectivesQuery
  :: forall s o
   . s
  -> (s ~~> o)
  -> (MonadPerspectives (Array o))
evalMonadPerspectivesQuery a f = do
  (Tuple result _) <- runMonadPerspectivesQuery a f
  pure result

infix 0 evalMonadPerspectivesQuery as ##=

------------------------------------------------------------------------------------------------------------------------
-- OBTAIN JUST A SINGLE RESULT OR NOTHING (##>) FROM TRACKINGOBJECTSGETTER
------------------------------------------------------------------------------------------------------------------------
evalMonadPerspectivesQueryToMaybeObject :: forall s o. s -> (s ~~> o) -> (MonadPerspectives) (Maybe o)
evalMonadPerspectivesQueryToMaybeObject id tog = evalMonadPerspectivesQuery id tog >>= pure <<< head

infix 0 evalMonadPerspectivesQueryToMaybeObject as ##>

------------------------------------------------------------------------------------------------------------------------
-- OBTAIN A SINGLE RESULT OR AN ERROR (##>>) FROM TRACKINGOBJECTSGETTER
------------------------------------------------------------------------------------------------------------------------
runMonadPerspectivesQueryToObject :: forall s o. Show s => s -> (s ~~> o) -> (MonadPerspectives) o
runMonadPerspectivesQueryToObject id tog = evalMonadPerspectivesQuery id tog >>= \objects ->
  case head objects of
    Nothing -> throwError $ error $ "ObjectsGetter returns no values for '" <> (show id) <> "' (look for `##>>`)."
    (Just obj) -> pure obj

infix 0 runMonadPerspectivesQueryToObject as ##>>

-----------------------------------------------------------
-- EXEC TRACKINGOBJECTSGETTER TO GET AN ARRAY INFORMEDASSUMPTIONS
-----------------------------------------------------------
-- | Apply a TrackingObjectsGetter to an argument to obtain the informedAssumptions that underly it.
execMonadPerspectivesQuery
  :: forall s o
   . s
  -> (s ~~> o)
  -> (MonadPerspectives (Array InformedAssumption))
execMonadPerspectivesQuery a f = do
  (Tuple _ assumptions) <- runMonadPerspectivesQuery a f
  pure (unwrap assumptions)

-----------------------------------------------------------
-- COMPOSE INSTANCE LEVEL AND TYPE LEVEL GETTERS
-----------------------------------------------------------
liftToInstanceLevel :: forall s o. (s ~~~> o) -> (s ~~> o)
liftToInstanceLevel f = ArrayT <<< lift <<< runArrayT <<< f

-----------------------------------------------------------
-- MONADPERSPECTIVESTRANSACTION
-----------------------------------------------------------
-- | The Transaction accumulates Deltas.

type MonadPerspectivesTransaction = ReaderT (AVar Transaction) MonadPerspectives

type MPT = MonadPerspectivesTransaction

-----------------------------------------------------------
-- MONADPERSPECTIVESCLASS
-----------------------------------------------------------
-- | Capability class for all monads in the Perspectives monad stack.
-- | Restricts error boundary functions and other utilities to Perspectives-related monads
-- | (MonadPerspectives, MonadPerspectivesTransaction, AssumptionTracking, MonadPerspectivesQuery).
-- | State access is intentionally not a superclass here: the generic ReaderT instance
-- | for MonadPerspectivesTransaction changes the Reader environment, so a separate
-- | state capability should be introduced when functions are generalized.
-- | Because these capabilities are superclasses, any function that requires them
-- | can be called wherever a MonadPerspectivesClass constraint is satisfied.
class
  ( Monad m
  , MonadEffect m
  , MonadAff m
  , MonadThrow Error m
  , MonadError Error m
  ) <=
  MonadPerspectivesClass m

class (MonadPerspectivesClass m, HasPerspectivesState s m) <= MonadPerspectivesWithState s m | m -> s

instance monadPerspectivesWithStateMP :: MonadPerspectivesWithState f (MonadPouchdb f)

instance monadPerspectivesWithStateMPT :: MonadPerspectivesWithState s m => MonadPerspectivesWithState s (ReaderT e m)

instance monadPerspectivesWithStateAssumptionTracking :: (Monoid w, MonadPerspectivesWithState s m) => MonadPerspectivesWithState s (WriterT w m)

instance monadPerspectivesWithStateMPQ :: MonadPerspectivesWithState s m => MonadPerspectivesWithState s (ArrayT m)

instance monadPerspectivesWithStateExceptT :: MonadPerspectivesWithState s m => MonadPerspectivesWithState s (ExceptT Error m)

instance monadPerspectivesClassMP :: MonadPerspectivesClass (MonadPouchdb f)

instance monadPerspectivesClassMPT :: MonadPerspectivesClass m => MonadPerspectivesClass (ReaderT e m)

instance monadPerspectivesClassAssumptionTracking :: (Monoid w, MonadPerspectivesClass m) => MonadPerspectivesClass (WriterT w m)

instance monadPerspectivesClassMPQ :: MonadPerspectivesClass m => MonadPerspectivesClass (ArrayT m)

instance monadPerspectivesClassExceptT :: MonadPerspectivesClass m => MonadPerspectivesClass (ExceptT Error m)

-----------------------------------------------------------
-- HASPERSPECTIVESSTATE
-----------------------------------------------------------
-- | Capability class for monads that can access a Pouchdb-backed Perspectives state.
-- | The row parameter allows this to work for MonadPouchdb directly while still
-- | supporting the concrete PerspectivesExtraState row used by MonadPerspectives.
class MonadAff m <= HasPerspectivesState (s :: Row Type) m | m -> s where
  perspectivesState :: m (AVar (PouchdbState s))

instance hasPerspectivesStateMP :: HasPerspectivesState f (MonadPouchdb f) where
  perspectivesState = ask

instance hasPerspectivesStateMPT :: HasPerspectivesState s m => HasPerspectivesState s (ReaderT e m) where
  perspectivesState = lift perspectivesState

instance hasPerspectivesStateAssumptionTracking :: (Monoid w, HasPerspectivesState s m) => HasPerspectivesState s (WriterT w m) where
  perspectivesState = lift perspectivesState

instance hasPerspectivesStateMPQ :: HasPerspectivesState s m => HasPerspectivesState s (ArrayT m) where
  perspectivesState = ArrayT (perspectivesState >>= pure <<< pure)

instance hasPerspectivesStateExceptT :: HasPerspectivesState s m => HasPerspectivesState s (ExceptT e m) where
  perspectivesState = lift perspectivesState

getPS
  :: forall m a
   . HasPerspectivesState PerspectivesExtraState m
  => (PerspectivesState -> a)
  -> m a
getPS f = do
  st <- perspectivesState
  s <- liftAff $ read st
  pure (f s)

modifyPS
  :: forall m
   . HasPerspectivesState PerspectivesExtraState m
  => (PerspectivesState -> PerspectivesState)
  -> m Unit
modifyPS f = do
  st <- perspectivesState
  s <- liftAff $ take st
  liftAff $ put (f s) st

-----------------------------------------------------------
-- UPDATER
-----------------------------------------------------------
type Updater s = s -> MonadPerspectivesTransaction Unit

-----------------------------------------------------------
-- ORDEREDDELTA
-----------------------------------------------------------
data OrderedDelta = OrderedDelta (Unit -> MonadPerspectivesTransaction Unit) Int

instance eqOrderedDelta :: Eq OrderedDelta where
  eq (OrderedDelta _ i) (OrderedDelta _ j) = eq i j

instance ordOrderedDelta :: Ord OrderedDelta where
  compare (OrderedDelta _ i) (OrderedDelta _ j) = compare i j

-----------------------------------------------------------
-- CLASS CACHEABLE
-----------------------------------------------------------
class (Identifiable v i, Revision v, Newtype i String) <= Cacheable v i | v -> i, i -> v where
  theCache :: MonadPerspectives (Cache (AVar v))
  -- | Create an empty AVar that will be filled by the PerspectEntiteit.
  representInternally :: i -> MonadPerspectives (AVar v)
  retrieveInternally :: i -> MonadPerspectives (Maybe (AVar v))
  removeInternally :: i -> MonadPerspectives (Maybe (AVar v))
  invalidateDerivedCaches :: i -> MonadPerspectives Unit

-- Replace rather than clear: in-flight normalisations may still hold the old cache.
invalidateRoleNormalisationCache :: MonadPerspectives Unit
invalidateRoleNormalisationCache = modify \s -> case s.modelUnderCompilation of
  Just _ -> s
  Nothing -> s { roleNormalisationCache = newCache defaultCreateOptions }

-----------------------------------------------------------
-- CLASS PERSISTENT
-----------------------------------------------------------
class (Cacheable v i, WriteForeign v, ReadForeign v) <= Persistent v i | i -> v, v -> i where
  -- | Either a local database name, or a URL that identifies a database to read from, in some Couchdb installation on the internet.
  dbLocalName :: i -> MP String
  addPublicResource :: i -> MonadPerspectives Unit
  resourceToBeStored :: v -> ResourceToBeStored
  resourceIdToBeStored :: i -> ResourceToBeStored
  typeOfInstance :: i -> ResourceToBeStored

data IntegrityFix = Missing ResourceToBeStored (AVar (MonadPerspectives IntegrityFixResult)) | StopFixing

data IntegrityFixResult = FixRestored | FixUnavailable | FixFailed String

data ResourceToBeStored
  = Ctxt ContextInstance
  | Rle RoleInstance
  | Dfile (ModelUri Stable)

instance Eq ResourceToBeStored where
  eq (Ctxt c1) (Ctxt c2) = eq c1 c2
  eq (Rle c1) (Rle c2) = eq c1 c2
  eq (Dfile c1) (Dfile c2) = eq c1 c2
  eq _ _ = false

instance Show ResourceToBeStored where
  show (Ctxt c) = show c
  show (Rle r) = show r
  show (Dfile d) = show d

data TypeToBeMapped = TypeToBeMapped { kind :: TypeKind, fqn :: String }

data TypeKind = KContext | KEnumeratedRole | KCalculatedRole | KEnumeratedProperty | KCalculatedProperty | KView | KState

data TypeFix
  = Fix TypeToBeMapped
  | Fixed TypeToBeMapped
  | TypeFixingHotline (AVar TypeFix)
  | TypeFixingError String

instance cacheableDomeinFile :: Cacheable (DomeinFile Stable) (ModelUri Stable) where
  theCache = gets _.domeinCache
  invalidateDerivedCaches _ = invalidateRoleNormalisationCache
  representInternally c = do
    invalidateRoleNormalisationCache
    av <- liftAff empty
    _ <- theCache >>= (liftEffect <<< (set (unwrap c) av Nothing))
    pure av
  retrieveInternally i = lookup theCache (unwrap i)
  removeInternally i = do
    invalidateRoleNormalisationCache
    removed <- remove theCache (unwrap i)
    invalidateRoleNormalisationCache
    pure removed

instance cacheablePerspectContext :: Cacheable PerspectContext ContextInstance where
  theCache = gets _.contextInstances
  invalidateDerivedCaches _ = pure unit
  representInternally c = do
    av <- liftAff empty
    _ <- theCache >>= (liftEffect <<< (set (unwrap c) av Nothing))
    pure av
  retrieveInternally i = lookup theCache (unwrap i)
  removeInternally i = remove theCache (unwrap i)

instance cacheablePerspectRol :: Cacheable PerspectRol RoleInstance where
  theCache = gets _.rolInstances
  invalidateDerivedCaches _ = pure unit
  representInternally c = do
    av <- liftAff empty
    _ <- theCache >>= (liftEffect <<< (set (unwrap c) av Nothing))
    pure av
  retrieveInternally i = lookup theCache (unwrap i)
  removeInternally i = remove theCache (unwrap i)

lookup
  :: forall a
   . MonadPerspectives (Cache a)
  -> String
  -> MonadPerspectives (Maybe a)
lookup g k = do
  dc <- g
  -- pure $ peek dc k
  liftEffect $ get k defaultGetOptions dc

remove
  :: forall a
   . MonadPerspectives (Cache a)
  -> String
  -> MonadPerspectives (Maybe a)
remove g k = do
  (dc :: (Cache a)) <- g
  -- ma <- pure $ peek dc k
  ma <- liftEffect $ get k defaultGetOptions dc
  -- _ <- pure $ (delete dc k)
  _ <- liftEffect $ delete k dc
  pure ma

instance persistentInstanceDomeinFile :: Persistent (DomeinFile Stable) (ModelUri Stable) where
  dbLocalName _ = do
    sysId <- getSystemIdentifier
    pure $ (sysId <> "_models")
  addPublicResource _ = pure unit
  resourceToBeStored df = Dfile $ identifier df
  resourceIdToBeStored id = Dfile id
  typeOfInstance dfid = Dfile dfid

instance persistentInstancePerspectContext :: Persistent PerspectContext ContextInstance where
  dbLocalName (ContextInstance id) = pouchdbDatabaseName id
  addPublicResource _ = pure unit
  resourceToBeStored ct = Ctxt $ identifier ct
  resourceIdToBeStored id = Ctxt id
  typeOfInstance cid = Ctxt cid

instance persistentInstancePerspectRol :: Persistent PerspectRol RoleInstance where
  dbLocalName (RoleInstance id) = pouchdbDatabaseName id
  addPublicResource rid = modify \s -> s { publicRolesJustLoaded = cons rid s.publicRolesJustLoaded }
  resourceToBeStored rl = Rle $ identifier rl
  resourceIdToBeStored id = Rle id
  typeOfInstance rid = Rle rid

-----------------------------------------------------------
-- STORAGE SCHEME
-----------------------------------------------------------
-- | Resources (Context- or role instances) are stored under one of several 'schemes'.
-- | All storage options should be understood in terms of Pouchdb databases.
-- | A resource identified by the Default scheme is stored locally, in a database whose 
-- | identifier derives from the identifier sys:Me.
-- | A resource identified by the Local scheme is stored in another private, local database.
-- | Finally, a resource identified by the Remote scheme is stored in a database 
-- | through a REST interface. Because Pouchdb doesn't support the notion of a read-only 
-- | database, we separate a writing endpoint from a reading endpoint.
data StorageScheme = Default DbName | Local DbName | Remote Url

derive instance Generic StorageScheme _
instance Show StorageScheme where
  show = genericShow

type DbName = String
type Url = String

-------------------------------------------------------------------------------
---- MODEL TRANSLATION REPRESENTATION
-------------------------------------------------------------------------------

-- The keys are the languages; the values are the translations of the local type name.
-- They can be translations of any type.
newtype Translations = Translations (Object String)

derive newtype instance WriteForeign Translations
derive newtype instance ReadForeign Translations

instance Semigroup Translations where
  append (Translations t1) (Translations t2) = Translations (t1 <> t2)

newtype TranslationTable = TranslationTable (Object Translations)

derive newtype instance ReadForeign TranslationTable
derive newtype instance WriteForeign TranslationTable

-------------------------------------------------------------------------------
---- LIBRARY FUNCTION TYPES
-------------------------------------------------------------------------------

type LibEffect1 = Array String -> RoleInstance -> MonadPerspectivesTransaction Unit

mkLibEffect1 :: String -> ThreeValuedLogic -> LibEffect1 -> Tuple String HiddenFunctionDescription
mkLibEffect1 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 1, isFunctional, isEffect: true }

type LibFunc1 = Array String -> (RoleInstance ~~> Value)

mkLibFunc1 :: String -> ThreeValuedLogic -> LibFunc1 -> Tuple String HiddenFunctionDescription
mkLibFunc1 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 1, isFunctional, isEffect: false }

type LibEffect2 = Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit

mkLibEffect2 :: String -> ThreeValuedLogic -> LibEffect2 -> Tuple String HiddenFunctionDescription
mkLibEffect2 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 2, isFunctional, isEffect: true }

type LibFunc2 = Array String -> Array String -> (RoleInstance ~~> Value)

mkLibFunc2 :: String -> ThreeValuedLogic -> LibFunc2 -> Tuple String HiddenFunctionDescription
mkLibFunc2 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 2, isFunctional, isEffect: false }

type LibEffect3 = Array String -> Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit

mkLibEffect3 :: String -> ThreeValuedLogic -> LibEffect3 -> Tuple String HiddenFunctionDescription
mkLibEffect3 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 3, isFunctional, isEffect: true }

type LibFunc3 = Array String -> Array String -> Array String -> (RoleInstance ~~> Value)

mkLibFunc3 :: String -> ThreeValuedLogic -> LibFunc3 -> Tuple String HiddenFunctionDescription
mkLibFunc3 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 3, isFunctional, isEffect: false }

type LibEffect4 = Array String -> Array String -> Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit

mkLibEffect4 :: String -> ThreeValuedLogic -> LibEffect4 -> Tuple String HiddenFunctionDescription
mkLibEffect4 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 4, isFunctional, isEffect: true }

type LibFunc4 = Array String -> Array String -> Array String -> Array String -> (RoleInstance ~~> Value)

mkLibFunc4 :: String -> ThreeValuedLogic -> LibFunc4 -> Tuple String HiddenFunctionDescription
mkLibFunc4 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 4, isFunctional, isEffect: false }

type LibEffect5 = Array String -> Array String -> Array String -> Array String -> Array String -> RoleInstance -> MonadPerspectivesTransaction Unit

mkLibEffect5 :: String -> ThreeValuedLogic -> LibEffect5 -> Tuple String HiddenFunctionDescription
mkLibEffect5 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 5, isFunctional, isEffect: true }

type LibFunc5 = Array String -> Array String -> Array String -> Array String -> Array String -> (RoleInstance ~~> Value)

mkLibFunc5 :: String -> ThreeValuedLogic -> LibFunc5 -> Tuple String HiddenFunctionDescription
mkLibFunc5 name isFunctional f = Tuple name { func: unsafeCoerce f, nArgs: 5, isFunctional, isEffect: false }