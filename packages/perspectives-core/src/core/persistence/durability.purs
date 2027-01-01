-- SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
-- SPDX-License-Identifier: GPL-3.0-or-later

-- | When changes are safe on disk, and what has to wait for that.
-- |
-- | A transaction writes to several databases: it records which deltas it applied, puts messages for peers
-- | in the outgoing post and, some time later, saves the changed contexts and roles. If the PDR is cut off
-- | halfway, it has recorded a delta as applied whose result was never saved.
-- |
-- | A host can supply storage that groups writes (see `configureGroupedStorage` in durability.js). Then
-- | everything that a transaction writes becomes permanent as one whole at its end, so that such a half
-- | state cannot exist. The databases of a browser cannot do that. There, contexts and roles are saved
-- | every ten seconds, and before incoming messages are acknowledged.
module Perspectives.Persistence.Durability
  ( acknowledgeWhenDurable
  , afterTransaction
  , concludeTransaction
  , isReadOnly
  , isRecovering
  , makeDurable
  , outsideTransactions
  ) where

import Prelude

import Control.Monad.AvarMonadAsk (gets, modify)
import Control.Monad.Error.Class (catchError, throwError)
import Data.Array (snoc)
import Data.Foldable (sequence_)
import Data.Maybe (isJust)
import Effect (Effect)
import Effect.Class (liftEffect)
import Perspectives.CoreTypes (MonadPerspectives)
import Perspectives.Persistence.Types (transactionScope, withTransactionOwnership)
import Perspectives.Persistent (saveMarkedResourcesOrFail)
import Perspectives.PerspectivesState (transactionFlag)

-- | Whether the storage groups writes.
foreign import groupsWrites :: Effect Boolean

-- | Makes everything that was written permanent. Does nothing if the storage does not group writes.
foreign import commit :: Effect Unit

-- | Whether this is an old copy of an installation that may only be consulted. Its user goes on elsewhere or
-- | will do so after recovery, so a change made here would compete with the changes made there. In this case
-- | the PDR has no connection with the broker, and refuses requests and transactions that change something
-- | for others. What it writes for itself, for example an index, is up to the host to discard.
foreign import isReadOnly :: Effect Boolean

-- | Whether this copy is being prepared to go on after its computer was lost (docsources/recovery.md). It is
-- | read-only for the user, but it is connected with the broker and what it learns is saved.
foreign import isRecovering :: Effect Boolean

-- | Perform an effect that the outside world can see, such as sending a message, when the changes of the
-- | current transaction are permanent. Outside a transaction it is performed immediately.
afterTransaction :: Effect Unit -> MonadPerspectives Unit
afterTransaction effect = do
  inTransaction <- isJust <$> transactionScope
  if inTransaction then modify \s -> s { effectsAfterTransaction = snoc s.effectsAfterTransaction effect }
  else liftEffect effect

-- | To be called at the end of an outer transaction, also of one that failed: it has changed the caches.
-- | If something cannot be saved, nothing is made permanent and the effects wait for the next occasion. Then
-- | this fails, so that nobody is told that the transaction has succeeded.
concludeTransaction :: MonadPerspectives Unit
concludeTransaction = do
  grouped <- liftEffect groupsWrites
  when grouped do
    saveMarkedResourcesOrFail
    liftEffect commit
  performEffects

performEffects :: MonadPerspectives Unit
performEffects = do
  effects <- gets _.effectsAfterTransaction
  modify _ { effectsAfterTransaction = [] }
  liftEffect $ sequence_ effects

-- | Acknowledge a message after its result has been saved; see makeDurable.
acknowledgeWhenDurable :: Effect Unit -> MonadPerspectives Unit
acknowledgeWhenDurable acknowledge = modify \s -> s { acknowledgements = snoc s.acknowledgements acknowledge }

-- | Save what is waiting to be saved, make that permanent and acknowledge the messages that led to it.
-- | Fails if something could not be saved. Must not be called in a transaction.
makeDurable :: MonadPerspectives Unit
makeDurable = outsideTransactions do
  -- Messages that are handled from now on have to wait for the next time.
  acknowledgements <- gets _.acknowledgements
  modify _ { acknowledgements = [] }
  catchError
    (saveMarkedResourcesOrFail *> liftEffect commit)
    \e -> do
      modify \s -> s { acknowledgements = acknowledgements <> s.acknowledgements }
      throwError e
  performEffects
  liftEffect $ sequence_ acknowledgements

-- | With storage that groups writes, waits until no transaction is running and keeps others from starting,
-- | so that unfinished work is neither read nor made permanent.
outsideTransactions :: forall a. MonadPerspectives a -> MonadPerspectives a
outsideTransactions action = do
  grouped <- liftEffect groupsWrites
  if grouped then transactionFlag >>= \flag -> withTransactionOwnership flag action
  else action
