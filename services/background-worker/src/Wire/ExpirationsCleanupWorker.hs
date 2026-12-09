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
  ( expireUserCookiesJobName,
    expireUserCookiesSchedule,
    runExpirationsCleanup,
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
import Wire.SessionStore.Postgres (deleteExpiredCookies)

-- | Rows deleted per job run. One run is one statement, hence one short
-- transaction that never holds many row locks.
expirationsCleanupBatchSize :: Word32
expirationsCleanupBatchSize = 10000

-- | Name of the Arbiter cron job (and job group).
expireUserCookiesJobName :: Text
expireUserCookiesJobName = "expire-user-cookies"

-- | Cron schedule of the job (5-field, UTC). One run deletes one batch and
-- returns, so a backlog is drained by the following runs; runs with nothing to
-- delete are a cheap index lookup.
expireUserCookiesSchedule :: Text
expireUserCookiesSchedule = "*/5 * * * *"

-- | Delete one batch of expired @user_cookies@ rows. The next batch is left to
-- the next run of the cron schedule.
runExpirationsCleanup :: AppT IO ()
runExpirationsCleanup = do
  env <- ask
  result <-
    liftIO . runM . runError @UsageError . runInputConst env.hasqlPool $
      deleteExpiredCookies expirationsCleanupBatchSize
  case result of
    Left err -> do
      Log.err env.logger $
        Log.msg (Log.val "Failed to delete expired rows")
          . Log.field "job" expireUserCookiesJobName
          . Log.field "error" (show err)
      -- Rethrow so that Arbiter records the failure and retries the job.
      liftIO . throwIO . userError $ "Failed to delete expired rows: " <> show err
    Right deleted ->
      Log.info env.logger $
        Log.msg (Log.val "Deleted expired rows")
          . Log.field "job" expireUserCookiesJobName
          . Log.field "deleted" deleted
