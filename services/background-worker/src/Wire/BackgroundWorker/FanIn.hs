-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.BackgroundWorker.FanIn (runFanInWorker) where

import Arbiter.Core.Job.Types.Internal qualified as Arbiter
import Arbiter.Worker qualified as Arbiter
import Bilge qualified as HTTP
import Control.Exception (throwIO)
import Data.ByteString.Conversion (toByteString')
import Data.Id
import Data.List.Extra (chunksOf)
import Data.Map.Strict qualified as Map
import Data.Metrics.Servant qualified as Metrics
import Data.Proxy (Proxy (..))
import Data.Range (fromRange, unsafeRange)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTime)
import Hasql.Pool.Extended qualified as PG
import Hasql.Session qualified as Session
import Imports
import Network.HTTP.Client (Manager, defaultManagerSettings, newManager)
import Network.Wai.Utilities.Server
import Prometheus qualified as Prom
import Servant (AsApi, NoContent (..), ToServant, toUrlPiece)
import Servant.Server.Generic (genericServe)
import System.IO.Error (userError)
import System.Logger qualified as Log
import System.Logger.Extended qualified as Log
import UnliftIO (tryAny)
import UnliftIO.Async qualified as Async
import Util.Options
import Wire.API.Notification.FanIn
import Wire.API.Presence qualified as Presence
import Wire.API.Routes.MultiTablePaging
import Wire.API.Team.Member (TeamMemberIdsPage, TeamMembersPagingState)
import Wire.BackgroundWorker.Health (HealthAPI (..))
import Wire.BackgroundWorker.Options
import Wire.BackgroundWorker.Workers (configureWorker)
import Wire.FanInEpochMembershipStore (FanInEpochMember (..))
import Wire.FanInEpochMembershipStore.Postgres.Queries (selectMembers)
import Wire.FanInWakeupQueue
import Wire.JobSubsystem.ArbiterAdapter
import Wire.JobSubsystem.Migrations (mkArbiterConnectionString)
import Wire.Postgres (useWithResetAndRetry)

runFanInWorker :: FanInOpts -> IO ()
runFanInWorker opts = do
  logger <- Log.mkLogger opts.logLevel Nothing opts.logFormat
  pool <- PG.initPostgresPool opts.postgresqlPool opts.connection opts.password
  migrateFanInWakeupQueue =<< mkArbiterConnectionString opts.connection opts.password
  manager <- newManager defaultManagerSettings
  queueWait <- metric "queue_wait" "Time from enqueue to a fan-in wake-up job attempt"
  execution <- metric "execution" "Time to resolve presence and send Cannon wake-ups"
  let handler job callbacks = do
        now <- liftIO getCurrentTime
        liftIO $ Prom.observe queueWait (realToFrac (diffUTCTime now job.insertedAt))
        started <- liftIO getMonotonicTime
        outcome <- liftIO $ tryAny (wakeRecipients opts pool manager job.payload)
        finished <- liftIO getMonotonicTime
        liftIO $ Prom.observe execution (finished - started)
        case outcome of
          Right () -> callbacks.ack job
          Left _ -> do
            liftIO $ Log.warn logger $ Log.msg (Log.val "Fan-in wake-up attempt failed") . Log.field "attempt" job.attempts
            callbacks.failRetry job "Fan-in wake-up attempt failed"
  config <-
    configureWorker opts.jobs
      <$> ( Arbiter.manualWorkerConfig (fromRange opts.jobs.workerThreads) handler ::
              IO (Arbiter.WorkerConfig (WireArbiter FanInWakeupRegistry) FanInWakeupJob)
          )
  let env = fanInWakeupEnv pool
      settings = newSettings $ defaultServer (Text.unpack opts.listen.host) opts.listen.port logger
      health =
        Metrics.servantPrometheusMiddleware (Proxy @(ToServant HealthAPI AsApi)) $
          genericServe HealthAPI {status = pure NoContent, statusWorkers = pure NoContent}
  Async.withAsync (runWireArbiter env (Arbiter.runWorkerPool config)) $ \worker -> do
    Async.link worker
    runSettingsWithCleanup
      (Arbiter.shutdownWorker config >> Async.wait worker)
      settings
      health
      Nothing
  where
    metric name description =
      Prom.register $ Prom.histogram (Prom.Info ("wire_fan_in_wakeup_" <> name <> "_seconds") description) Prom.defaultBuckets

type SessionsByCannon = Map Presence.URI (Set ConnId)

type Recipients = Map UserId (Maybe (Set ClientId))

wakeRecipients :: FanInOpts -> PG.Pool -> Manager -> FanInWakeupJob -> IO ()
wakeRecipients opts pool manager job = do
  sessions <- Map.unionsWith Set.union . toList <$> traverse collect job.targets
  -- Bound the HTTP concurrency per job. A slow Cannon may occupy one slot,
  -- but other pods can proceed. Retries can repeat successful wake-ups.
  outcomes <- Async.pooledForConcurrentlyN 4 (Map.toList sessions) $ \(uri, connIds) -> tryAny $ do
    request <- HTTP.parseRequest (show (Presence.fromURI uri))
    for_ (chunksOf 1000 (Set.toList connIds)) $ \batch ->
      void $
        HTTP.runHttpT manager $
          HTTP.post' request $
            HTTP.path "/i/fan-in/wake"
              . HTTP.noRedirect
              . HTTP.timeout 5_000_000
              . HTTP.expect2xx
              . HTTP.json (FanInWakeRequest (unsafeRange batch))
  for_ (lefts outcomes) throwIO
  where
    collect (FanInTargetUser uid) = findSessions (Map.singleton uid Nothing)
    collect (FanInTargetUserClients uid clients) =
      findSessions (Map.singleton uid (Just (Set.fromList (toList clients))))
    collect (FanInTargetTeam tid) = collectTeam tid Nothing Map.empty
    collect (FanInTargetEpoch gid epoch) = do
      result <- useWithResetAndRetry pool (Session.statement (gid, epoch) selectMembers)
      case result of
        Left _ -> throwIO $ userError "Could not read fan-in epoch members"
        Right members ->
          findSessions $
            Map.map Just $
              Map.fromListWith Set.union [(m.fanInEpochMemberUserId, Set.singleton m.fanInEpochMemberClientId) | m <- toList members]
    collect FanInTargetConnections {} = pure Map.empty

    collectTeam tid state sessions = do
      page <- getMembers tid state
      batch <- findSessions (Map.fromList [(uid, Nothing) | uid <- mtpResults page])
      let updated = Map.unionWith Set.union sessions batch
      if mtpHasMore page
        then collectTeam tid (Just (mtpPagingState page)) updated
        else pure updated

    getMembers :: TeamId -> Maybe TeamMembersPagingState -> IO TeamMemberIdsPage
    getMembers tid state =
      HTTP.runHttpT manager $
        HTTP.get'
          (endpointRequest opts.galley)
          ( HTTP.paths ["/i/teams", toByteString' tid, "members/ids"]
              . maybe id (HTTP.queryItem "paging_state" . encodeUtf8 . toUrlPiece) state
          )
          >>= HTTP.responseJsonError

    findSessions :: Recipients -> IO SessionsByCannon
    findSessions recipients = do
      presences <- fmap concat $ for (chunksOf 500 (Map.keys recipients)) $ \users ->
        HTTP.runHttpT manager $
          HTTP.post' (endpointRequest opts.gundeck) (HTTP.path "/i/fan-in/presences" . HTTP.json users)
            >>= HTTP.responseJsonError @_ @[Presence.Presence]
      pure $
        Map.fromListWith
          Set.union
          [ (presence.resource, Set.singleton presence.connId)
          | presence <- presences,
            Just clients <- [Map.lookup presence.userId recipients],
            maybe True (\ids -> maybe True (`Set.member` ids) presence.clientId) clients
          ]

endpointRequest :: Endpoint -> HTTP.Request
endpointRequest endpoint =
  HTTP.host (encodeUtf8 endpoint.host)
    . HTTP.port endpoint.port
    . HTTP.noRedirect
    . HTTP.timeout 5_000_000
    . HTTP.expect2xx
    $ HTTP.empty
