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
    runExpirationsCleanup,
  )
where

import Control.Exception (throwIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Text qualified as T
import Hasql.Pool (UsageError)
import Imports
import Polysemy
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import System.IO.Error (userError)
import System.Logger qualified as Log
import Wire.API.Jobs (ExpirationsJobPayload (..))
import Wire.BackgroundWorker.Env (AppT, Env (..))
import Wire.InvitationStore.Postgres (deleteExpiredTeamInvitations)

-- | Maximum number of rows deleted per statement, so that a single
-- transaction never holds many row locks.
expirationsCleanupBatchSize :: Int32
expirationsCleanupBatchSize = 10000

-- | Name of the Arbiter cron job (and job group) for a cleanup.
expirationsJobName :: ExpirationsJobPayload -> Text
expirationsJobName = \case
  ExpireTeamInvitations -> "expire-team-invitations"

-- | Cron schedule of a cleanup. Expired invitations are already invisible to
-- reads, so deleting them is garbage collection only and runs daily; each run
-- loops over batches until nothing expired is left.
expirationsJobSchedule :: ExpirationsJobPayload -> Text
expirationsJobSchedule = \case
  ExpireTeamInvitations -> "0 4 * * *"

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

-- | Delete all expired rows of the table the payload refers to.
runExpirationsCleanup :: ExpirationsJobPayload -> AppT IO ()
runExpirationsCleanup payload = do
  env <- ask
  let deleteBatch :: Int32 -> IO (Either UsageError Int64)
      deleteBatch n =
        runM . runError . runInputConst env.hasqlPool $ case payload of
          ExpireTeamInvitations -> deleteExpiredTeamInvitations n
  result <-
    liftIO . runExceptT $
      deleteInBatches expirationsCleanupBatchSize (ExceptT . deleteBatch)
  case result of
    Left err -> do
      Log.err env.logger $
        Log.msg (Log.val "Failed to delete expired rows")
          . Log.field "job" (expirationsJobName payload)
          . Log.field "error" (T.pack (show err))
      -- Rethrow so that Arbiter records the failure and retries the job.
      liftIO . throwIO . userError $ "Failed to delete expired rows: " <> show err
    Right total ->
      Log.info env.logger $
        Log.msg (Log.val "Deleted expired rows")
          . Log.field "job" (expirationsJobName payload)
          . Log.field "total_deleted" total
