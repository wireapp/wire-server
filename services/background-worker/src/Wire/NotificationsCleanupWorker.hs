-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option)
-- any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.NotificationsCleanupWorker
  ( runCleanupExpiredNotifications,
  )
where

import Control.Exception (throwIO)
import Hasql.Pool (UsageError)
import Imports
import Polysemy
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import System.IO.Error (userError)
import System.Logger qualified as Log
import Wire.BackgroundWorker.Env (AppT, Env (..))
import Wire.NotificationStore
import Wire.NotificationStore.Postgres (interpretNotificationStoreToPostgres)

-- | Delete expired rows from the PostgreSQL notification tables in batches.
-- Failures are rethrown so that Arbiter retries the job.
runCleanupExpiredNotifications :: Int32 -> AppT IO ()
runCleanupExpiredNotifications batchSize = do
  env <- ask
  Log.info env.logger $
    Log.msg (Log.val "Starting cleanup of expired notifications")
      . Log.field "batch_size" batchSize
  result <-
    liftIO
      . runM
      . runError @UsageError
      . runInputConst env.hasqlPool
      . runInputConst storeConfig
      . interpretNotificationStoreToPostgres
      $ cleanupExpiredNotifications batchSize
  case result of
    Left err -> do
      Log.err env.logger $
        Log.msg (Log.val "Failed to clean up expired notifications")
          . Log.field "error" (show err)
      liftIO . throwIO . userError $ "notifications cleanup failed"
    Right total ->
      Log.info env.logger $
        Log.msg (Log.val "Completed cleanup of expired notifications")
          . Log.field "total_deleted" total
  where
    storeConfig :: NotificationStoreConfig
    storeConfig =
      NotificationStoreConfig
        { nscPageSize = Nothing,
          nscMaxPayloadLoadSize = Nothing
        }
