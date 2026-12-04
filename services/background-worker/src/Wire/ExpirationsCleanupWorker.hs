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

module Wire.ExpirationsCleanupWorker
  ( expirationsCleanupBatchSize,
    expirationsJobName,
    expirationsJobSchedule,
    deleteInBatches,
    runCleanupWith,
    runExpirationsCleanup,
  )
where

import Arbiter.Core.Exceptions (throwRetryable)
import Hasql.Pool qualified as Pool
import Imports
import Polysemy
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import System.Logger qualified as Log
import Wire.API.Jobs (ExpirationsJobPayload (..))
import Wire.BackgroundWorker.Env (AppT, Env (..))
import Wire.OAuthAuthCodeStore.Postgres (deleteExpiredOAuthAuthCodes)
import Wire.SessionStore.Postgres (deleteExpiredCookies)
import Wire.UsageErrorRedaction (classifyUsageError, cleanupFailedMessage, renderCleanupFailure)

-- | Maximum number of rows deleted per statement, so that a single
-- transaction never holds many row locks.
expirationsCleanupBatchSize :: Int32
expirationsCleanupBatchSize = 10000

-- | Name of the Arbiter cron job (and job group) for a cleanup.
expirationsJobName :: ExpirationsJobPayload -> Text
expirationsJobName = \case
  ExpireOAuthAuthCode -> "expire-oauth-auth-code"
  ExpireUserCookies -> "expire-user-cookies"

-- | Cron schedule of a cleanup. Runs with nothing to delete are a cheap index
-- lookup. OAuth authorization codes and session cookies keep the schedules of
-- the pg_cron jobs they replace: daily at 04:00 (codes are only valid for
-- minutes and every read filters on @expires_at@) and hourly at minute 5
-- (sessions are auth-relevant).
expirationsJobSchedule :: ExpirationsJobPayload -> Text
expirationsJobSchedule = \case
  ExpireOAuthAuthCode -> "0 4 * * *"
  ExpireUserCookies -> "5 * * * *"

-- | Run a batched delete until a batch deletes fewer rows than the batch size
-- (i.e. nothing expired is left) and return the total number of deleted rows.
-- A non-positive batch size deletes nothing.
deleteInBatches :: (Monad m) => Int32 -> (Int32 -> m Int64) -> m Int64
deleteInBatches batchSize deleteBatch
  | batchSize <= 0 = pure 0
  | otherwise = go 0
  where
    go !total = do
      deleted <- deleteBatch batchSize
      let total' = total + deleted
      if deleted >= fromIntegral batchSize
        then go total'
        else pure total'

-- | Run the delete action of a cleanup and log its outcome. A database error
-- is logged and rethrown as a retryable job failure carrying only its
-- detail-free category, so that Arbiter records the failure and retries it.
runCleanupWith :: Log.Logger -> ExpirationsJobPayload -> IO (Either Pool.UsageError Int64) -> IO ()
runCleanupWith logger payload deleteExpired =
  deleteExpired >>= \case
    Left err -> do
      let failure = classifyUsageError err
      Log.err logger $
        Log.msg (Log.val "Failed to delete expired rows")
          . Log.field "job" (expirationsJobName payload)
          . Log.field "error" (renderCleanupFailure failure)
      throwRetryable $ cleanupFailedMessage failure
    Right total ->
      Log.info logger $
        Log.msg (Log.val "Deleted expired rows")
          . Log.field "job" (expirationsJobName payload)
          . Log.field "total_deleted" total

-- | Delete all expired rows of the table the payload refers to.
runExpirationsCleanup :: ExpirationsJobPayload -> AppT IO ()
runExpirationsCleanup payload = do
  env <- ask
  liftIO . runCleanupWith env.logger payload $
    runM . runError @Pool.UsageError . runInputConst env.hasqlPool $
      deleteInBatches expirationsCleanupBatchSize $ case payload of
        ExpireOAuthAuthCode -> deleteExpiredOAuthAuthCodes
        ExpireUserCookies -> deleteExpiredCookies
