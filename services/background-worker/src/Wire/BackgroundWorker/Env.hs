{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RecordWildCards #-}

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

module Wire.BackgroundWorker.Env where

import Cassandra (ClientState)
import Cassandra.Util (defInitCassandra)
import Control.Monad.Base
import Control.Monad.Catch
import Control.Monad.Trans.Control
import Data.Domain (Domain)
import Data.Id (TeamId)
import Data.Map.Strict qualified as Map
import Data.Misc (HttpsUrl)
import Data.Secret (SecretText)
import HTTP2.Client.Manager
import Hasql.Pool.Extended
import Hasql.Pool.Extended qualified as Hasql
import Imports
import Network.AMQP qualified as Q
import Network.AMQP.Extended
import Network.HTTP.Client
import Network.RabbitMqAdmin qualified as RabbitMqAdmin
import OpenSSL.Session (SSLOption (..))
import OpenSSL.Session qualified as SSL
import Prometheus
import Servant.Client qualified as Servant
import System.Logger qualified as Log
import System.Logger.Class (Logger, MonadLogger (..))
import System.Logger.Extended qualified as Log
import Util.Options
import Wire.API.Conversation.Config (ConversationSubsystemConfig (..))
import Wire.API.Conversation.Protocol (ProtocolTag)
import Wire.API.Federation.Version qualified as Federation
import Wire.API.Team.Feature (LegalholdConfig, npProject)
import Wire.API.Team.FeatureFlags (FanoutLimit, FeatureFlags)
import Wire.BackgroundWorker.Options
import Wire.JobSubsystem.Migrations (mkArbiterConnectionString)
import Wire.MLSCommitLockStore.CassandraAndPostgres (CommitLockSlots, newCommitLockSlots)
import Wire.Options.Galley (GuestLinkTTLSeconds, conversationCodeURISettings)
import Wire.Options.Galley qualified as Galley
import Wire.Options.Keys (loadAllMLSKeys)
import Wire.PostgresMigrationOpts
import Wire.RateLimit.Interpreter (RateLimitEnv, newRateLimitEnv)

type IsWorking = Bool

-- | Eventually this will be a sum type of all the types of workers
data Worker
  = BackendNotificationPusher
  | DeadUserNotificationWatcher
  | BackgroundJobConsumer
  deriving (Eq, Ord)

workerName :: Worker -> Text
workerName = \case
  BackendNotificationPusher -> "backend-notification-pusher"
  DeadUserNotificationWatcher -> "dead-user-notification-watcher"
  BackgroundJobConsumer -> "background-job-consumer"

data Env = Env
  { http2Manager :: Http2Manager,
    rabbitmqAdminClient :: Maybe (RabbitMqAdmin.AdminAPI (Servant.AsClientT IO)),
    rabbitmqVHost :: Text,
    logger :: Logger,
    federatorInternal :: Endpoint,
    httpManager :: Manager,
    defederationTimeout :: ResponseTimeout,
    backendNotificationMetrics :: BackendNotificationMetrics,
    meetingsCleanupMetrics :: MeetingsCleanupMetrics,
    backendNotificationsConfig :: BackendNotificationsConfig,
    backgroundJobsConfig :: BackgroundJobsConfig,
    workerRunningGauge :: Vector Text Gauge,
    statuses :: IORef (Map Worker IsWorking),
    cassandra :: ClientState,
    cassandraGalley :: ClientState,
    cassandraBrig :: ClientState,
    hasqlPool :: Hasql.Pool,
    -- | Caps the commit locks held by this process (see 'interpretMLSCommitLockStoreToCassandraAndPostgres').
    mlsCommitLockGuard :: CommitLockSlots,
    -- May contain the PostgreSQL password. Do not unwrap outside the Arbiter boundary.
    arbiterConnStr :: SecretText,
    -- Dedicated AMQP channels per concern
    amqpJobsPublisherChannel :: MVar Q.Channel,
    amqpBackendNotificationsChannel :: MVar Q.Channel,
    federationDomain :: Domain,
    federationVersions :: Set Federation.Version,
    postgresMigration :: PostgresMigrationOpts,
    gundeckEndpoint :: Endpoint,
    sparEndpoint :: Endpoint,
    galleyEndpoint :: Endpoint,
    brigEndpoint :: Endpoint,
    maxTeamSize :: !Word32,
    maxFanoutSize :: !(Maybe FanoutLimit),
    exposeInvitationURLsTeamAllowlist :: !(Maybe [TeamId]),
    intraListing :: !Bool,
    featureFlags :: !FeatureFlags,
    conversationSubsystemConfig :: !ConversationSubsystemConfig,
    federationProtocols :: !(Maybe [ProtocolTag]),
    guestLinkTTLSeconds :: !(Maybe GuestLinkTTLSeconds),
    passwordHashingOptions :: !PasswordHashingOptions,
    checkGroupInfo :: !(Maybe Bool),
    convCodeURI :: Either HttpsUrl (Map Domain HttpsUrl),
    passwordHashingRateLimitEnv :: RateLimitEnv,
    license :: Maybe Text
  }

data BackendNotificationMetrics = BackendNotificationMetrics
  { pushedCounter :: Vector Text Counter,
    droppedUnsupportedVersionCounter :: Vector Text Counter,
    errorCounter :: Vector Text Counter,
    stuckQueuesGauge :: Vector Text Gauge
  }

data MeetingsCleanupMetrics = MeetingsCleanupMetrics
  { runsCounter :: Counter
  }

mkBackendNotificationMetrics :: IO BackendNotificationMetrics
mkBackendNotificationMetrics =
  BackendNotificationMetrics
    <$> register (vector "targetDomain" $ counter $ Prometheus.Info "wire_backend_notifications_pushed" "Number of notifications pushed")
    <*> register (vector "targetDomain" $ counter $ Prometheus.Info "wire_backend_notifications_dropped_unsupported_version" "Number of notifications dropped because the target backend supports no compatible federation API version")
    <*> register (vector "targetDomain" $ counter $ Prometheus.Info "wire_backend_notifications_errors" "Number of errors that occurred while pushing notifications")
    <*> register (vector "targetDomain" $ gauge $ Prometheus.Info "wire_backend_notifications_stuck_queues" "Set to 1 when pushing notifications is stuck")

mkMeetingsCleanupMetrics :: IO MeetingsCleanupMetrics
mkMeetingsCleanupMetrics =
  MeetingsCleanupMetrics
    <$> register (counter $ Prometheus.Info "wire_meetings_cleanup_runs_total" "Number of times the meetings cleanup job has run")

mkWorkerRunningGauge :: IO (Vector Text Gauge)
mkWorkerRunningGauge =
  register (vector "worker" $ gauge $ Prometheus.Info "wire_background_worker_running_workers" "Set to 1 when a worker is running")

mkEnv :: Opts -> Galley.Opts -> IO Env
mkEnv opts galleyOpts = do
  logger <- Log.mkLogger opts.logLevel Nothing opts.logFormat
  -- The integration harness captures stdout/stderr and includes them in the
  -- "Timed out waiting for service ... to come up" failure message. Emitting
  -- the blocking startup steps makes a hung startup name its culprit (e.g. a
  -- RabbitMQ TLS handshake) instead of failing with empty stdout/stderr.
  Log.info logger $ Log.msg @Text "Starting background-worker environment initialization"
  Log.info logger $ Log.msg @Text "Connecting to Cassandra (gundeck)..."
  cassandra <- defInitCassandra opts.cassandra =<< setLoggerName "cassandra-gundeck" logger
  Log.info logger $ Log.msg @Text "Connecting to Cassandra (galley)..."
  cassandraGalley <- defInitCassandra galleyOpts._cassandra =<< setLoggerName "cassandra-galley" logger
  Log.info logger $ Log.msg @Text "Connecting to Cassandra (brig)..."
  cassandraBrig <- defInitCassandra opts.cassandraBrig =<< setLoggerName "cassandra-brig" logger
  Log.info logger $ Log.msg @Text "Cassandra connections established"
  http2Manager <- initHttp2Manager
  httpManager <- newManager defaultManagerSettings
  let federatorInternal = opts.federatorInternal
      defederationTimeout =
        maybe
          responseTimeoutNone
          (\t -> responseTimeoutMicro $ 1000000 * t) -- seconds to microseconds
          opts.defederationTimeout
      rabbitmqVHost = either (.vHost) (.vHost) opts.rabbitmq.unRabbitMqOpts
  rabbitmqAdminClient <- for (rightToMaybe opts.rabbitmq.unRabbitMqOpts) mkRabbitMqAdminClientEnv
  statuses <-
    newIORef $
      Map.fromList
        [ (BackendNotificationPusher, False),
          (BackgroundJobConsumer, False)
        ]
  backendNotificationMetrics <- mkBackendNotificationMetrics
  meetingsCleanupMetrics <- mkMeetingsCleanupMetrics
  let backendNotificationsConfig = opts.backendNotificationPusher
      backgroundJobsConfig = opts.backgroundJobs
      federationDomain = galleyOpts._settings._federationDomain
      federationVersions =
        Federation.enabledFederationVersions galleyOpts._settings._disabledFederationAPIVersions
      postgresMigration = opts.postgresMigration
      brigEndpoint = opts.brig
      galleyEndpoint = opts.galley
      gundeckEndpoint = opts.gundeck
      sparEndpoint = opts.spar
      maxTeamSize = galleyOpts._settings._maxTeamSize
      maxFanoutSize = galleyOpts._settings._maxFanoutSize
      exposeInvitationURLsTeamAllowlist = galleyOpts._settings._exposeInvitationURLsTeamAllowlist
      intraListing = galleyOpts._settings._intraListing
      featureFlags = galleyOpts._settings._featureFlags
      federationProtocols = galleyOpts._settings._federationProtocols
      guestLinkTTLSeconds = galleyOpts._settings._guestLinkTTLSeconds
      passwordHashingOptions = galleyOpts._settings._passwordHashingOptions
      checkGroupInfo = galleyOpts._settings._checkGroupInfo
      license = opts.license
  workerRunningGauge <- mkWorkerRunningGauge
  either error pure $
    sequenceA_
      [ migrationToPostgresqlUnsupported "background-worker.yaml: postgresMigration.teamStore" opts.postgresMigration.teamStore,
        migrationToPostgresqlUnsupported "background-worker.yaml: postgresMigration.clients" opts.postgresMigration.clients,
        migrationToPostgresqlUnsupported "background-worker.yaml: postgresMigration.proposals" opts.postgresMigration.proposals
      ]
  hasqlPool <- initPostgresPool opts.postgresqlPool galleyOpts._postgresql galleyOpts._postgresqlPassword
  mlsCommitLockGuard <- newCommitLockSlots (max 1 (opts.postgresqlPool.size `div` 2))
  arbiterConnStr <- mkArbiterConnectionString galleyOpts._postgresql galleyOpts._postgresqlPassword
  Log.info logger $ Log.msg @Text "Opening RabbitMQ channel: background-worker-jobs-publisher..."
  amqpJobsPublisherChannel <-
    mkRabbitMqChannelMVar logger (Just "background-worker-jobs-publisher") $
      either id demoteOpts opts.rabbitmq.unRabbitMqOpts
  Log.info logger $ Log.msg @Text "Opening RabbitMQ channel: background-worker-backend-notifications..."
  amqpBackendNotificationsChannel <-
    mkRabbitMqChannelMVar logger (Just "background-worker-backend-notifications") $
      either id demoteOpts opts.rabbitmq.unRabbitMqOpts
  convCodeURI <- conversationCodeURISettings galleyOpts
  loadedMlsKeys <-
    case galleyOpts._settings._mlsPrivateKeyPaths of
      Nothing -> pure Nothing
      Just keyPaths -> Just <$> loadAllMLSKeys keyPaths
  let conversationSubsystemConfig =
        ConversationSubsystemConfig
          { mlsKeys = loadedMlsKeys,
            federationProtocols = galleyOpts._settings._federationProtocols,
            legalholdDefaults = npProject @LegalholdConfig featureFlags,
            maxConvSize = galleyOpts._settings._maxConvSize,
            listClientsUsingBrig = galleyOpts._settings._intraListing
          }
  passwordHashingRateLimitEnv <- newRateLimitEnv galleyOpts._settings._passwordHashingRateLimit
  Log.info logger $ Log.msg @Text "Environment initialized"
  pure Env {..}

initHttp2Manager :: IO Http2Manager
initHttp2Manager = do
  ctx <- SSL.context
  SSL.contextAddOption ctx SSL_OP_NO_SSLv2
  SSL.contextAddOption ctx SSL_OP_NO_SSLv3
  SSL.contextAddOption ctx SSL_OP_NO_TLSv1
  SSL.contextSetCiphers ctx "HIGH"
  SSL.contextSetVerificationMode ctx $
    SSL.VerifyPeer True True Nothing
  SSL.contextSetDefaultVerifyPaths ctx
  http2ManagerWithSSLCtx ctx

newtype AppT m a = AppT {unAppT :: ReaderT Env m a}
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadIO,
      MonadCatch,
      MonadThrow,
      MonadMask,
      MonadReader Env,
      MonadTrans,
      MonadMonitor
    )

deriving newtype instance (MonadBase b m) => MonadBase b (AppT m)

deriving newtype instance (MonadBaseControl b m) => MonadBaseControl b (AppT m)

-- Coppied from Federator.
instance (MonadUnliftIO m) => MonadUnliftIO (AppT m) where
  withRunInIO inner =
    AppT . ReaderT $ \r ->
      withRunInIO $ \runner ->
        inner (runner . flip runReaderT r . unAppT)

instance (MonadIO m) => MonadLogger (AppT m) where
  log lvl m = do
    l <- asks logger
    Log.log l lvl m

runAppT :: Env -> AppT m a -> m a
runAppT env app = runReaderT (unAppT app) env

markAsWorking :: (MonadIO m, MonadMonitor m) => Worker -> AppT m ()
markAsWorking = updateWorkingStatus True

markAsNotWorking :: (MonadIO m, MonadMonitor m) => Worker -> AppT m ()
markAsNotWorking = updateWorkingStatus False

updateWorkingStatus :: (MonadIO m, MonadMonitor m) => Bool -> Worker -> AppT m ()
updateWorkingStatus isWorking worker = do
  env <- ask
  modifyIORef env.statuses (Map.insert worker isWorking)
  withLabel env.workerRunningGauge (workerName worker) (flip setGauge (if isWorking then 1 else 0))

withNamedLogger :: (MonadIO m) => Text -> AppT m a -> AppT m a
withNamedLogger name action = do
  env <- ask
  namedLogger <- setLoggerName name env.logger
  lift $ runAppT (env {logger = namedLogger}) action

setLoggerName :: (MonadIO m) => Text -> Log.Logger -> m Log.Logger
setLoggerName name logger =
  Log.new $ Log.setName (Just name) $ Log.settings logger
