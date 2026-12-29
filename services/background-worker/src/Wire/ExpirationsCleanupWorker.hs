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
import Wire.OAuthAuthCodeStore.Postgres (deleteExpiredOAuthAuthCodes)
import Wire.ProposalStore.Postgres (deleteExpiredProposalRefs)
import Wire.SessionStore.Postgres (deleteExpiredCookies)
import Wire.VerificationCodeStore.Postgres (deleteExpiredVerificationCodes, deleteExpiredVerificationCodesThrottle)

-- | The recurring cleanups of the expirations queue, one cron job each. The
-- queue's payload is unit, so a job is told apart by its group key, which is
-- the name of the cron job that enqueued it.
data ExpirationsJob
  = ExpireUserCookies
  | ExpireOAuthAuthCode
  | ExpireMlsProposalRefs
  | ExpireVerificationCodes
  | ExpireVerificationCodesThrottle
  deriving stock (Eq, Ord, Bounded, Enum, Show)

-- | Rows deleted per job run. One run is one statement, hence one short
-- transaction that never holds many row locks.
expirationsCleanupBatchSize :: Word32
expirationsCleanupBatchSize = 10000

-- | Name of the Arbiter cron job (and job group) of a cleanup.
expirationsJobName :: ExpirationsJob -> Text
expirationsJobName = \case
  ExpireUserCookies -> "expire-user-cookies"
  ExpireOAuthAuthCode -> "expire-oauth-auth-code"
  ExpireMlsProposalRefs -> "expire-mls-proposal-refs"
  ExpireVerificationCodes -> "expire-vcodes"
  ExpireVerificationCodesThrottle -> "expire-vcodes-throttle"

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
  -- Pending proposal refs expire 28 days after they are stored; reads already
  -- ignore expired rows, so the job only reclaims space.
  ExpireMlsProposalRefs -> "*/5 * * * *"
  ExpireVerificationCodes -> "*/5 * * * *"
  ExpireVerificationCodesThrottle -> "*/5 * * * *"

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
    result <-
      liftIO . runM . runError @UsageError . runInputConst env.hasqlPool $
        case job of
          ExpireUserCookies -> deleteExpiredCookies expirationsCleanupBatchSize
          ExpireOAuthAuthCode -> deleteExpiredOAuthAuthCodes expirationsCleanupBatchSize
          ExpireMlsProposalRefs -> deleteExpiredProposalRefs expirationsCleanupBatchSize
          ExpireVerificationCodes -> deleteExpiredVerificationCodes expirationsCleanupBatchSize
          ExpireVerificationCodesThrottle -> deleteExpiredVerificationCodesThrottle expirationsCleanupBatchSize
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
