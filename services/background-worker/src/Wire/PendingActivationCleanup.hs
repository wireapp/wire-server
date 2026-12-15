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

-- | Deletes users whose SCIM invitation has expired, one at a time, via brig's
-- internal API (@DELETE /i/users/{uid}@).  Brig deletes synchronously
-- (including the galley call), so this also throttles the load on galley.
--
-- Only SCIM invitations need this: SCIM creates the account right away (status
-- 'PendingInvitation', plus a row in @users_pending_activation@, see brig's
-- @createUserInviteViaScim@), so it must be deleted when the invitation
-- expires.  Invitations from the team management app only create
-- @team_invitation*@ rows with a cassandra TTL; the account is created when the
-- invitation is accepted, so nothing is left to clean up.
--
-- See also: 'PendingActivationCleanupConfig'.
module Wire.PendingActivationCleanup
  ( startWorker,
    CleanupOutcome (..),
    cleanupEntry,
  )
where

import Cassandra (Client, runClient)
import Data.Id
import Data.Misc (durationToMicros)
import Data.Text qualified as T
import Data.Time.Clock
import Imports
import Polysemy
import Polysemy.Embed (runEmbedded)
import Polysemy.Error
import Polysemy.TinyLog (TinyLog)
import Prometheus
import System.IO.Error (userError)
import System.Logger qualified as Log
import System.Random (randomRIO)
import UnliftIO (async, cancel, throwIO, tryAny)
import Wire.API.User (AccountStatus (PendingInvitation))
import Wire.BackgroundWorker.Env
import Wire.BackgroundWorker.Options
import Wire.BackgroundWorker.Util
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.BrigAPIAccess qualified as BrigAPIAccess
import Wire.BrigAPIAccess.Rpc (interpretBrigAccess)
import Wire.ParseException
import Wire.Rpc
import Wire.RpcException
import Wire.Sem.Logger.TinyLog (loggerToTinyLogReqId)
import Wire.Sem.Paging qualified as P
import Wire.Sem.Paging.Cassandra (InternalPaging)
import Wire.UserPendingActivationStore (UserPendingActivation (..), UserPendingActivationStore)
import Wire.UserPendingActivationStore qualified as UserPendingActivationStore
import Wire.UserPendingActivationStore.Cassandra (userPendingActivationStoreToCassandra)
import Wire.UserStore (UserStore)
import Wire.UserStore qualified as UserStore
import Wire.UserStore.Cassandra (interpretUserStoreCassandra)

data CleanupOutcome
  = NotExpired
  | -- | User was deleted, row removed.
    UserDeleted
  | -- | User was not 'PendingInvitation' (accepted, already deleted, unknown,
    -- ...), only the row was removed.
    NotPending
  deriving (Eq, Show)

-- | Handle one row of @users_pending_activation@.  If this throws, the row is
-- kept and retried in the next pass.
--
-- Known race (unchanged from brig's former cleanup): a user who accepts the
-- invitation between 'UserStore.lookupStatus' and 'BrigAPIAccess.deleteUser' is
-- deleted.
cleanupEntry ::
  ( Member (UserPendingActivationStore InternalPaging) r,
    Member UserStore r,
    Member BrigAPIAccess r
  ) =>
  UTCTime ->
  UserPendingActivation ->
  Sem r CleanupOutcome
cleanupEntry now (UserPendingActivation uid expiresAt)
  | expiresAt >= now = pure NotExpired
  | otherwise = do
      status <- UserStore.lookupStatus uid
      outcome <-
        -- Never delete without this check: users who accepted the invitation
        -- keep their row.
        if status == Just PendingInvitation
          then BrigAPIAccess.deleteUser uid $> UserDeleted
          else pure NotPending
      UserPendingActivationStore.remove @InternalPaging uid
      pure outcome

data CleanupMetrics = CleanupMetrics
  { deletedCounter :: Counter,
    skippedCounter :: Counter,
    failedCounter :: Counter
  }

startWorker :: PendingActivationCleanupConfig -> AppT IO CleanupAction
startWorker cfg = do
  metrics <-
    CleanupMetrics
      <$> register (counter $ Prometheus.Info "wire_pending_activation_cleanup_deleted" "Number of users with expired invitation deleted")
      <*> register (counter $ Prometheus.Info "wire_pending_activation_cleanup_skipped" "Number of expired pending activations removed without deleting the user (not pending any more)")
      <*> register (counter $ Prometheus.Info "wire_pending_activation_cleanup_failed" "Number of expired pending activations that failed and will be retried in the next pass")
  markAsWorking PendingActivationCleanup
  loop <- async $ cleanupLoop cfg metrics
  pure $ cancel loop

-- | Like brig's former @safeForever@, but without its back-off: a failing pass is
-- logged and the next one starts after the regular interval.  Async exceptions
-- (i.e., 'cancel') are not caught.
cleanupLoop :: PendingActivationCleanupConfig -> CleanupMetrics -> AppT IO ()
cleanupLoop cfg metrics = do
  env <- ask
  -- Random initial delay, so restarts don't line up with invitation cohorts.
  randomDelay 0 (interval `div` 2)
  forever $ do
    tryAny (liftIO $ runPass env cfg metrics) >>= \case
      Left e -> do
        markAsNotWorking PendingActivationCleanup
        Log.err env.logger $
          Log.msg (Log.val "pending activation cleanup pass failed")
            . Log.field "error" (displayException e)
      Right () -> markAsWorking PendingActivationCleanup
    randomDelay (interval `div` 2) interval
  where
    interval :: Int
    -- At least 1s, so 0 doesn't make the worker spin.
    interval = max 1_000_000 (durationToMicros cfg.passInterval)

    randomDelay :: Int -> Int -> AppT IO ()
    randomDelay lo hi = threadDelay =<< randomRIO (lo, hi)

runPass :: Env -> PendingActivationCleanupConfig -> CleanupMetrics -> IO ()
runPass env cfg metrics = do
  now <- getCurrentTime
  go now =<< runCleanupEffects env (UserPendingActivationStore.list @InternalPaging Nothing)
  where
    go :: UTCTime -> P.Page InternalPaging UserPendingActivation -> IO ()
    go now page = do
      for_ (P.pageItems page) $ cleanupOne env cfg metrics now
      when (P.pageHasMore page) $
        go now =<< runCleanupEffects env (UserPendingActivationStore.list @InternalPaging (Just (P.pageState page)))

-- | Errors are counted and logged, the row is kept, the pass continues: a
-- poisoned entry must not block the pass.
cleanupOne :: Env -> PendingActivationCleanupConfig -> CleanupMetrics -> UTCTime -> UserPendingActivation -> IO ()
cleanupOne env cfg metrics now entry =
  tryAny (runCleanupEffects env (cleanupEntry now entry)) >>= \case
    Right NotExpired -> pure ()
    Right NotPending -> incCounter metrics.skippedCounter
    Right UserDeleted -> do
      incCounter metrics.deletedCounter
      pause
    Left e -> do
      incCounter metrics.failedCounter
      Log.warn env.logger $
        Log.msg (Log.val "pending activation cleanup failed for user, will retry in next pass")
          . Log.field "user" (idToText entry.upaUserId)
          . Log.field "error" (displayException e)
      pause
  where
    pause = threadDelay (durationToMicros cfg.delay)

type CleanupEffects =
  '[ UserPendingActivationStore InternalPaging,
     UserStore,
     BrigAPIAccess,
     Rpc,
     Error ParseException,
     Error RpcException,
     Error Text,
     TinyLog,
     Embed Client,
     Embed IO
   ]

-- | Errors are thrown as exceptions.
runCleanupEffects :: Env -> Sem CleanupEffects a -> IO a
runCleanupEffects env action = do
  result <-
    runM
      . runEmbedded @Client @IO (runClient env.cassandraBrig)
      . loggerToTinyLogReqId reqId env.logger
      . runError @Text
      . mapError @RpcException (T.pack . displayException)
      . mapError @ParseException (T.pack . displayException)
      . runRpcWithHttp env.httpManager reqId
      . interpretBrigAccess env.brigEndpoint
      . interpretUserStoreCassandra env.cassandraBrig
      . userPendingActivationStoreToCassandra
      $ action
  either (throwIO . userError . T.unpack) pure result
  where
    reqId = RequestId "pending-activation-cleanup"
