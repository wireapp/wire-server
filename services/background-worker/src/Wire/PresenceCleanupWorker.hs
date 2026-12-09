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

module Wire.PresenceCleanupWorker
  ( runExpirePresences,
    presenceExpireSchedule,
    presenceExpireCronSchedule,
  )
where

import Control.Monad.Catch
import Data.Text qualified as T
import Hasql.Pool (UsageError)
import Imports
import Polysemy
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import System.Cron (CronSchedule, parseCronSchedule)
import System.Logger qualified as Log
import Wire.BackgroundWorker.Env (AppT, Env (..))
import Wire.PresenceStore.Postgres (deleteExpiredPresences)

-- | Hourly at minute 5. Presences expire 7 days after their user's latest
-- registration, so an hourly single-statement delete keeps the table small.
presenceExpireSchedule :: Text
presenceExpireSchedule = "5 * * * *"

-- | 'presenceExpireSchedule' parsed, to validate it.
presenceExpireCronSchedule :: Either String CronSchedule
presenceExpireCronSchedule = parseCronSchedule presenceExpireSchedule

-- | Delete every expired row of gundeck's @presence@ table in one statement,
-- using the background-worker's PostgreSQL pool (gundeck must use the same
-- database). Throws on failure so that Arbiter retries the job.
runExpirePresences :: AppT IO ()
runExpirePresences = do
  env <- ask
  result <-
    liftIO
      . runM
      . runError @UsageError
      . runInputConst env.hasqlPool
      $ deleteExpiredPresences
  case result of
    Left err ->
      liftIO . throwM . WorkerException $
        "failed to delete expired presences: " <> T.pack (show err)
    Right deleted ->
      Log.info env.logger $
        Log.msg (Log.val "Deleted expired presences")
          . Log.field "deleted" deleted

newtype WorkerException = WorkerException Text
  deriving stock (Show)

instance Exception WorkerException
