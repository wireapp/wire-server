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
  ( ExpirationsJob (..),
    expirationsJobName,
    expirationsJobBatchSize,
    expirationsJobForGroupKey,
    expirationsCronJob,
    runExpirationsCleanup,
  )
where

import Arbiter.Core qualified as ArbiterCore
import Arbiter.Worker.Cron qualified as ArbiterWorkerCron
import Control.Exception (throwIO)
import Data.Text qualified as T
import Hasql.Pool (UsageError)
import Imports
import Polysemy
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import System.IO.Error (userError)
import System.Logger qualified as Log
import Wire.BackgroundWorker.Env (AppT, Env (..))
import Wire.NotificationStore.Postgres (deleteExpiredNotificationPayloads, deleteExpiredNotifications)
import Wire.OAuthAuthCodeStore.Postgres (deleteExpiredOAuthAuthCodes)
import Wire.SessionStore.Postgres (deleteExpiredCookies)

-- | The recurring cleanups of the expirations queue, one cron job each. The
-- queue's payload is unit, so a job is told apart by its group key, which is
-- the name of the cron job that enqueued it.
data ExpirationsJob
  = ExpireUserCookies
  | ExpireOAuthAuthCode
  | ExpireNotifications
  | ExpireNotificationPayloads
  deriving stock (Eq, Ord, Bounded, Enum, Show)

-- | Rows deleted per job run, unless a job needs more. One run is one
-- statement, hence one short transaction that never holds many row locks.
expirationsDefaultBatchSize :: Word32
expirationsDefaultBatchSize = 10000

-- | Rows deleted per run of a job.
expirationsJobBatchSize :: ExpirationsJob -> Word32
expirationsJobBatchSize = \case
  -- Every push writes one row per recipient, so these tables see by far the
  -- highest insert rate; a larger batch every minute keeps up with it.
  ExpireNotifications -> 50000
  ExpireNotificationPayloads -> 50000
  _ -> expirationsDefaultBatchSize

-- | Name of the Arbiter cron job (and job group) of a cleanup.
expirationsJobName :: ExpirationsJob -> Text
expirationsJobName = \case
  ExpireUserCookies -> "expire-user-cookies"
  ExpireOAuthAuthCode -> "expire-oauth-auth-code"
  ExpireNotifications -> "expire-notifications"
  ExpireNotificationPayloads -> "expire-notification-payloads"

-- | Cron schedule of a cleanup (5-field, UTC). One run deletes one batch and
-- returns, so a backlog is drained by the following runs; runs with nothing to
-- delete are a cheap index lookup.
expirationsJobSchedule :: ExpirationsJob -> Text
expirationsJobSchedule = \case
  ExpireUserCookies -> "*/5 * * * *"
  -- Only codes that are never exchanged expire (exchanged ones are deleted on
  -- read), so normal volume is tiny. Every 5 minutes still keeps the drain
  -- (120000 rows per hour) above what a single user can insert at the default
  -- nginz per-user rate limit, and an idle run is a single index lookup.
  ExpireOAuthAuthCode -> "*/5 * * * *"
  -- 50000 rows every minute drains up to 3 million rows per hour per table.
  -- A payload expires together with the notifications referencing it, so
  -- both jobs delete rows that no read returns any more.
  ExpireNotifications -> "* * * * *"
  ExpireNotificationPayloads -> "* * * * *"

-- | The Arbiter cron job enqueueing a cleanup. Overlapping runs are skipped
-- and a failing run is attempted at most three times, like the meetings
-- cleanup. Fails only on an invalid schedule.
expirationsCronJob :: ExpirationsJob -> Either String (ArbiterWorkerCron.CronJob ())
expirationsCronJob job =
  ArbiterWorkerCron.cronJob
    (expirationsJobName job)
    (expirationsJobSchedule job)
    ArbiterWorkerCron.SkipOverlap
    ( \_ scheduledFor ->
        ArbiterCore.defaultGroupedJob (expirationsJobName job) ()
          & ArbiterCore.setNotVisibleUntil (Just scheduledFor)
          & ArbiterCore.setMaxAttempts (Just 3)
    )

-- | The cleanup a job of the expirations queue refers to: the one whose cron
-- job name equals the job's group key.
expirationsJobForGroupKey :: Text -> Maybe ExpirationsJob
expirationsJobForGroupKey groupKey =
  find ((== groupKey) . expirationsJobName) [minBound .. maxBound]

-- | Delete one batch of expired rows of the table the job refers to. The next
-- batch is left to the next run of the cron schedule. An unknown group key and
-- a database error are logged and rethrown, so that Arbiter records the
-- failure instead of the job being dropped silently.
runExpirationsCleanup :: Text -> AppT IO ()
runExpirationsCleanup groupKey = case expirationsJobForGroupKey groupKey of
  Nothing -> do
    env <- ask
    Log.err env.logger $
      Log.msg (Log.val "Unknown expirations job")
        . Log.field "group_key" groupKey
    liftIO . throwIO . userError $ "Unknown expirations job: " <> T.unpack groupKey
  Just job -> do
    env <- ask
    let batchSize = expirationsJobBatchSize job
    result <-
      liftIO . runM . runError @UsageError . runInputConst env.hasqlPool $
        case job of
          ExpireUserCookies -> deleteExpiredCookies batchSize
          ExpireOAuthAuthCode -> deleteExpiredOAuthAuthCodes batchSize
          ExpireNotifications -> deleteExpiredNotifications batchSize
          ExpireNotificationPayloads -> deleteExpiredNotificationPayloads batchSize
    case result of
      Left err -> do
        Log.err env.logger $
          Log.msg (Log.val "Failed to delete expired rows")
            . Log.field "job" (expirationsJobName job)
            . Log.field "error" (show err)
        -- Rethrow so that Arbiter records the failure and retries the job.
        liftIO . throwIO . userError $ "Failed to delete expired rows: " <> show err
      Right deleted ->
        Log.info env.logger $
          Log.msg (Log.val "Deleted expired rows")
            . Log.field "job" (expirationsJobName job)
            . Log.field "deleted" deleted
