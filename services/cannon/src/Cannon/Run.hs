-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

module Cannon.Run
  ( run,
    CombinedAPI,
  )
where

import Bilge (ManagerSettings (..), defaultManagerSettings, newManager)
import Cannon.API.Internal
import Cannon.API.Public
import Cannon.Dict qualified as D
import Cannon.NotificationFanIn (FanInRuntime, drainFanIn)
import Cannon.Options
import Cannon.RabbitMq
import Cannon.Types hiding (Env)
import Cannon.Types qualified as CannonTypes
import Cannon.WS hiding (drainOpts, env)
import Cassandra.Util (defInitCassandra)
import Control.Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as E
import Control.Exception.Safe (catchAny)
import Control.Lens ((^.))
import Control.Monad.Catch (MonadCatch)
import Control.Monad.Codensity
import Data.ByteString.Char8 qualified as BS
import Data.Metrics.Servant
import Data.Proxy
import Data.Text (pack, strip)
import Data.Text.Encoding (encodeUtf8)
import Data.Typeable
import GHC.Stats qualified as RTS
import Imports hiding (head, threadDelay)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp hiding (run)
import Network.Wai.Middleware.Gzip qualified as Gzip
import Network.Wai.Utilities (getRequestId)
import Network.Wai.Utilities.Server
import OpenTelemetry.Instrumentation.Wai
import OpenTelemetry.Trace hiding (Server)
import OpenTelemetry.Trace qualified as Otel
import Prometheus qualified as Prom
import Servant
import System.IO.Strict qualified as Strict
import System.Logger.Class qualified as LC
import System.Logger.Extended qualified as L
import System.Posix.Signals
import System.Posix.Signals qualified as Signals
import System.Random.MWC (createSystemRandom)
import Wire.API.Routes.Internal.Cannon qualified as Internal
import Wire.API.Routes.Public.Cannon
import Wire.API.Routes.Version
import Wire.API.Routes.Version.Wai
import Wire.OpenTelemetry (withTracer)

type CombinedAPI = CannonAPI :<|> Internal.API

run :: Opts -> IO ()
run o = lowerCodensity $ do
  lift $ validateOpts o
  tracer <- Codensity withTracer
  when (o ^. drainOpts . millisecondsBetweenBatches == 0) $
    error "drainOpts.millisecondsBetweenBatches must not be set to 0."
  when (o ^. drainOpts . gracePeriodSeconds == 0) $
    error "drainOpts.gracePeriodSeconds must not be set to 0."
  ext <- lift loadExternal
  g <-
    Codensity $
      E.bracket
        (L.mkLogger (o ^. logLevel) (o ^. logNetStrings) (o ^. logFormat))
        L.close
  cassandra <- lift $ defInitCassandra (o ^. cassandraOpts) g

  e <- do
    d1 <- D.empty numDictSlices
    d2 <- D.empty numDictSlices
    man <- lift $ newManager defaultManagerSettings {managerConnCount = 128}
    rnd <- lift createSystemRandom
    clk <- lift mkClock
    mkEnv ext o cassandra g d1 d2 man rnd clk (o ^. Cannon.Options.rabbitmq)

  void $ Codensity $ Async.withAsync $ runCannon e refreshMetrics
  lift registerRTSMetrics
  let s = newSettings $ Server (o ^. cannon . host) (o ^. cannon . port) (applog e) Nothing

  otelMiddleWare <- lift newOpenTelemetryWaiMiddleware
  let middleware :: Wai.Middleware
      middleware =
        versionMiddleware (foldMap expandVersionExp (o ^. disabledAPIVersions))
          . requestIdMiddleware g defaultRequestIdHeaderName
          . servantPrometheusMiddleware (Proxy @CombinedAPI)
          . otelMiddleWare
          . Gzip.gzip Gzip.defaultGzipSettings
          . catchErrors g defaultRequestIdHeaderName
      app :: Application
      app = middleware serverApp
      serverApp :: Application
      serverApp req cont = do
        let envWithReqId = e {CannonTypes.reqId = getRequestId defaultRequestIdHeaderName req}
            server :: Servant.Server CombinedAPI
            server =
              hoistServer (Proxy @CannonAPI) (runCannonToServant envWithReqId) publicAPIServer
                :<|> hoistServer (Proxy @Internal.API) (runCannonToServant envWithReqId) internalServer
        serve (Proxy @CombinedAPI) server req cont
  tid <- lift myThreadId

  Codensity $ \k ->
    inSpan tracer "cannon" defaultSpanArguments {kind = Otel.Server} (k ())
  lift $
    E.handle uncaughtExceptionHandler $ do
      let handler = signalHandler e.fanInRuntime (env e) (o ^. drainOpts) tid
      void $ installHandler sigTERM handler Nothing
      void $ installHandler sigINT handler Nothing
      -- FUTUREWORK(@akshaymankar, @fisx): we may want to call `runSettingsWithShutdown` here,
      -- but it's a sensitive change, and it looks like this is closing all the websockets at
      -- the same time and then calling the drain script. I suspect this might be due to some
      -- cleanup in wai.  this needs to be tested very carefully when touched.
      runSettings s app `E.finally` drainFanIn e.fanInRuntime
  where
    -- Each cannon instance advertises its own location (ip or dns name) to gundeck.
    -- Either externalHost or externalHostFile must be set (externalHost takes precedence if both are defined)
    loadExternal :: IO ByteString
    loadExternal = do
      let extFile = fromMaybe (error "One of externalHost or externalHostFile must be defined") (o ^. cannon . externalHostFile)
      maybe (readExternal extFile) (pure . encodeUtf8) (o ^. cannon . externalHost)
    readExternal :: FilePath -> IO ByteString
    readExternal f = encodeUtf8 . strip . pack <$> Strict.readFile f

signalHandler :: FanInRuntime -> Env -> DrainOpts -> ThreadId -> Signals.Handler
signalHandler runtime e opts mainThread = CatchOnce $ do
  drainFanIn runtime
  runWS e drain
  drainRabbitMqPool e.pool opts
  throwTo mainThread SignalledToExit

-- | This is called when the main thread receives the exception generated by
-- SIGTERM or SIGINT. When that happens, we can simply exit without doing
-- anything. If we leave this exception uncaught, the default runtime behaviour
-- is to print it to stdout, which contaminates the test output.
uncaughtExceptionHandler :: SignalledToExit -> IO ()
uncaughtExceptionHandler _ = pure ()

data SignalledToExit = SignalledToExit
  deriving (Typeable, Show)

instance Exception SignalledToExit

refreshMetrics :: Cannon ()
refreshMetrics = do
  c <- clients
  safeForever $ do
    s <- D.size c
    Prom.setGauge websocketClientsGauge (fromIntegral s)
    -- gaugeSet (fromIntegral s) (path "") m
    liftIO $ threadDelay 1000000
  where
    safeForever :: (MonadIO m, LC.MonadLogger m, MonadCatch m) => m () -> m ()
    safeForever action =
      forever $
        action `catchAny` \exc -> do
          LC.err $ "error" LC..= show exc LC.~~ LC.msg (LC.val "refreshMetrics failed")
          liftIO $ threadDelay 60000000 -- pause to keep worst-case noise in logs manageable

{-# NOINLINE websocketClientsGauge #-}
websocketClientsGauge :: Prom.Gauge
websocketClientsGauge =
  Prom.unsafeRegister $
    Prom.gauge
      Prom.Info
        { Prom.metricName = "net_websocket_clients",
          Prom.metricHelp = "Number of connected websocket clients"
        }

-- Collect one RTS snapshot on each scrape so all counters use the same window.
registerRTSMetrics :: IO ()
registerRTSMetrics =
  whenM RTS.getRTSStatsEnabled $
    Prom.register (Prom.Metric (pure ((), collect)))
  where
    collect = do
      stats <- RTS.getRTSStats
      capabilities <- getNumCapabilities
      pure
        [ counter "wire_cannon_rts_gc_cpu_seconds_total" "CPU time spent in garbage collection" (seconds (RTS.gc_cpu_ns stats)),
          counter "wire_cannon_rts_mutator_cpu_seconds_total" "CPU time spent outside garbage collection by the Haskell runtime" (seconds (RTS.mutator_cpu_ns stats)),
          counter "wire_cannon_rts_elapsed_seconds_total" "Elapsed wall time since runtime startup" (seconds (RTS.elapsed_ns stats)),
          counter "wire_cannon_rts_gc_elapsed_seconds_total" "Elapsed wall time spent in garbage collection" (seconds (RTS.gc_elapsed_ns stats)),
          counter "wire_cannon_rts_allocated_bytes_total" "Bytes allocated on the Haskell heap" (RTS.allocated_bytes stats),
          counter "wire_cannon_rts_gc_collections_total" "Number of garbage collections" (RTS.gcs stats),
          sample Prom.GaugeType "wire_cannon_rts_capabilities" "Active GHC runtime capabilities" capabilities
        ]
    seconds :: RTS.RtsTime -> Double
    seconds ns = fromIntegral ns / 1e9
    counter :: (Show a) => Text -> Text -> a -> Prom.SampleGroup
    counter = sample Prom.CounterType
    sample :: (Show a) => Prom.SampleType -> Text -> Text -> a -> Prom.SampleGroup
    sample kind name help value = Prom.SampleGroup (Prom.Info name help) kind [Prom.Sample name [] (BS.pack (show value))]
