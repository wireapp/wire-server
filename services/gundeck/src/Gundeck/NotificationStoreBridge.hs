-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option) any
-- later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
-- FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
-- details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.
{-# LANGUAGE ScopedTypeVariables #-}

-- | Bridge that runs the 'NotificationStore' effect inside the 'Gundeck'
-- monad (the first polysemy island in gundeck).
module Gundeck.NotificationStoreBridge
  ( runNotificationStore,
  )
where

import Control.Lens (view, (^.))
import Control.Monad.Catch (throwM)
import Gundeck.Env
import Gundeck.Options (internalPageSize, maxPayloadLoadSize, notificationStoreLocation, settings)
import Hasql.Pool (UsageError)
import Imports
import Polysemy
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import System.IO.Error (userError)
import Wire.NotificationStore
import Wire.NotificationStore.Cassandra (interpretNotificationStoreToCassandra)
import Wire.NotificationStore.Postgres (interpretNotificationStoreToPostgres)
import Wire.PostgresMigrationOpts (StorageLocation (..))

-- | Interprets the notification store effect according to
-- @options.postgresMigration.notifications@ (Cassandra when the block is
-- absent). 'UsageError' from the Postgres paths is rethrown as an exception,
-- which the top-level error handler in "Gundeck.Run" turns into a logged 500.
-- The PostgreSQL store needs gundeck's PostgreSQL pool; a configuration
-- selecting it without @postgresql@ is rejected at startup
-- ('Gundeck.Options.validateNotificationStore').
runNotificationStore :: forall m a. (MonadReader Env m, MonadIO m) => Sem '[NotificationStore, Embed IO] a -> m a
runNotificationStore sem = do
  env <- ask
  let cfg =
        NotificationStoreConfig
          (env ^. options . settings . internalPageSize)
          (env ^. options . settings . maxPayloadLoadSize)
      -- reads and writes from Cassandra only
      cassStore =
        runM
          . runInputConst (view cstate env)
          . runInputConst cfg
          . interpretNotificationStoreToCassandra
          . raiseUnder
          . raiseUnder
          $ sem
  liftIO $ case notificationStoreLocation (env ^. options) of
    CassandraStorage -> cassStore
    -- The dual-write machinery is gone; the legacy @migration-to-postgresql@
    -- value falls back to Cassandra-only storage.
    MigrationToPostgresql -> cassStore
    PostgresqlStorage -> case env ^. hasqlPool of
      Nothing -> throwM (userError "notification store: postgresMigration.notifications is postgresql, but PostgreSQL is not configured")
      Just pool -> do
        -- reads and writes from Postgres only
        result <-
          runM
            . runInputConst pool
            . runInputConst cfg
            . runError @UsageError
            . interpretNotificationStoreToPostgres
            . raiseUnder
            . raiseUnder
            . raiseUnder
            $ sem
        either (throwM . userError . ("notification store: " <>) . show) pure result
