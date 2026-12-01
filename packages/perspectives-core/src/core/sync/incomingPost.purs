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

module Perspectives.Sync.IncomingPost where

import Control.Coroutine (Consumer, await, runProcess, ($$))
import Control.Monad.AvarMonadAsk (modify)
import Control.Monad.Error.Class (throwError, try)
import Control.Monad.Rec.Class (forever)
import Control.Monad.Trans.Class (lift)
import Data.Array.NonEmpty (index, length)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromJust)
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple (Tuple(..))
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (error)
import Foreign (MultipleErrors)
import Partial.Unsafe (unsafePartial)
import Perspectives.CoreTypes (MonadPerspectives, PerspectivesExtraState)
import Perspectives.Persistence.API (MonadPouchdb, deleteDocument)
import Perspectives.Persistence.State (getCouchdbCredentials)
import Perspectives.Persistence.Types (Credential(..))
import Perspectives.Persistent.ChangesFeed (DocProducer, EventSource, createEventSource, docProducer)
import Perspectives.Logging (warnSync)
import Perspectives.PerspectivesState (transactionLevel)
import Perspectives.Sync.Channel (postDbName)
import Perspectives.Sync.PendingTransactions (DrainMode(..), drainPendingTransactions, runIncomingTransaction)
import Perspectives.Sync.TransactionForPeer (TransactionForPeer)
import Prelude (Unit, bind, discard, pure, show, unit, void, ($), (<>), (<))

type URL = String

incomingPost :: URL -> MonadPerspectives Unit
incomingPost url = do
  -- get host and port
  base <- getCouchdbBaseURLWithCredentials url
  -- get the post database
  post <- postDbName
  -- Create an EventSource
  (es :: EventSource) <- liftEffect $ createEventSource (base <> post) Nothing true
  -- Save in state, so we can close it.
  void $ modify \s -> s { post = Just es }
  -- Produce new Transaction documents
  (transactionProducer :: DocProducer (PerspectivesExtraState) TransactionForPeer) <- pure $ docProducer es
  -- Retry transactions that were stored as pending in an earlier session.
  drainPendingTransactions AtStartup
  -- Handle them.
  void $ runProcess $ transactionProducer $$ transactionConsumer post
  where
  transactionConsumer :: String -> Consumer (Either MultipleErrors (Tuple String (Maybe TransactionForPeer))) MonadPerspectives Unit
  transactionConsumer database = forever do
    change <- await
    case change of
      -- TODO: iets met deze errors doen? Loggen, naar support sturen...
      Left me -> pure unit
      Right (Tuple _ Nothing) -> pure unit
      Right (Tuple id (Just t)) -> do
        padding <- lift transactionLevel
        log $ padding <> "Executing incoming post transaction"
        -- runIncomingTransaction stores the transaction for a retry if it fails or is blocked,
        -- so it is then safe to delete it from the post database. If even storing it fails,
        -- keep the document (it is fed again on restart) and keep this consumer running.
        stored <- lift $ try $ runIncomingTransaction t
        case stored of
          Left e -> lift $ warnSync $ "Could not store an incoming transaction; it stays in the post database: " <> show e
          Right _ -> void $ lift $ deleteDocument database id Nothing
        lift $ drainPendingTransactions AfterIncoming

-----------------------------------------------------------
-- GETCOUCHDBBASEURLWITHCREDENTIALS
-----------------------------------------------------------
-- | Returns a Url in the format http://user:password@{domain}:{port}/
getCouchdbBaseURLWithCredentials :: forall f. String -> MonadPouchdb f String
getCouchdbBaseURLWithCredentials url = do
  mcredential :: Maybe Credential <- getCouchdbCredentials
  case mcredential of
    Just (Credential username password) -> do
      case match domainRegex url of
        Nothing -> throwError (error $ "getCouchdbBaseURLWithCredentials: couchdbHost not well-formed: " <> url)
        Just matches | length matches < 3 -> throwError (error $ "getCouchdbBaseURLWithCredentials: couchdbHost not well-formed: " <> url)
        Just matches -> case (unsafePartial (fromJust (index matches 1))), (unsafePartial (fromJust (index matches 2))) of
          Just scheme, Just domain -> pure $ scheme <> username <> ":" <> password <> "@" <> url <> "/"
          _, _ -> throwError (error $ "getCouchdbBaseURLWithCredentials: couchdbHost not well-formed: " <> url)
    Nothing -> throwError (error $ "getCouchdbBaseURLWithCredentials: no password for " <> url)
  where
  domainRegex :: Regex
  domainRegex = unsafeRegex "^(https?\\:\\/\\/)(.*)$" noFlags
