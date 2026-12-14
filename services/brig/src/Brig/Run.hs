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

module Brig.Run (run, mkApp, migratePostgres) where

import AWS.Util (readAuthExpiration)
import Brig.API.Federation
import Brig.API.Handler
import Brig.API.Internal qualified as IAPI
import Brig.API.Public
import Brig.AWS qualified as AWS
import Brig.AWS.SesNotification qualified as SesNotification
import Brig.App
import Brig.Calling qualified as Calling
import Brig.CanonicalInterpreter
import Brig.InternalEvent.Process qualified as Internal
import Brig.Options hiding (internalEvents, sesQueue)
import Brig.Queue qualified as Queue
import Brig.Version
import Control.Concurrent.Async qualified as Async
import Control.Lens ((.~))
import Control.Monad.Catch (finally)
import Data.Aeson qualified as Aeson
import Data.ByteString.UTF8 qualified as UTF8
import Data.Metrics.AWS (gaugeTokenRemaing)
import Data.Metrics.Servant qualified as Metrics
import Data.Proxy (Proxy (Proxy))
import Data.Text (unpack)
import Imports hiding (head)
import Network.HTTP.Media qualified as HTTPMedia
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Middleware.Gunzip qualified as GZip
import Network.Wai.Middleware.Gzip qualified as GZip
import Network.Wai.Utilities.Request
import Network.Wai.Utilities.Server
import Network.Wai.Utilities.Server qualified as Server
import OpenTelemetry.Instrumentation.Wai qualified as Otel
import OpenTelemetry.Trace as Otel
import Servant (Context ((:.)), (:<|>) (..))
import Servant qualified
import System.Logger (flush)
import Util.Options
import Wire.API.Routes.API
import Wire.API.Routes.Internal.Brig qualified as IAPI
import Wire.API.Routes.Public.Brig
import Wire.API.Routes.Version
import Wire.API.Routes.Version.Wai
import Wire.OpenTelemetry (withTracer)
import Wire.PostgresMigrations

-- FUTUREWORK: If any of these async threads die, we will have no clue about it
-- and brig could start misbehaving. We should ensure that brig dies whenever a
-- thread terminates for any reason.
-- https://github.com/zinfra/backend-issues/issues/1647
run :: Opts -> IO ()
run opts = withTracer \tracer -> do
  (app, e) <- mkApp opts
  runAllMigrations e.hasqlPool e.appLogger
  let s = Server.newSettings (server e)
  internalEventListener <-
    Async.async $
      runBrigToIO e $
        wrapHttpClient $
          Queue.listen e.internalEvents $
            liftIO . runBrigToIO e . liftSem . Internal.onEvent
  let throttleMillis = fromMaybe defSqsThrottleMillis opts.settings.sqsThrottleMillis
  emailListener <- for e.awsEnv._sesQueue $ \q ->
    Async.async $
      AWS.execute e.awsEnv $
        AWS.listen throttleMillis q (runBrigToIO e . SesNotification.onEvent)
  sftDiscovery <- forM e.sftEnv $ Async.async . Calling.startSFTServiceDiscovery e.appLogger
  turnDiscovery <- Calling.startTurnDiscovery e.appLogger e.fsWatcher e.turnEnv
  authMetrics <- Async.async (runBrigToIO e collectAuthMetrics)

  inSpan tracer "brig" defaultSpanArguments {kind = Otel.Server} (runSettingsWithShutdown s app Nothing) `finally` do
    Async.cancelMany $
      [internalEventListener, authMetrics]
        <> catMaybes [emailListener, sftDiscovery]
        <> turnDiscovery
    closeEnv e
  where
    brig = opts.brig
    server e = defaultServer (unpack $ brig.host) brig.port e.appLogger

migratePostgres :: Opts -> Bool -> IO ()
migratePostgres opts resetFirst = do
  logger <- initLogger opts
  pool <- initPostgresPool opts.postgresqlPool opts.postgresql opts.postgresqlPassword
  when resetFirst $ resetSchema pool logger
  runAllMigrations pool logger
  flush logger

mkApp :: Opts -> IO (Wai.Application, Env)
mkApp opts = do
  e <- newEnv opts
  otelMiddleware <- Otel.newOpenTelemetryWaiMiddleware
  pure (otelMiddleware . middleware e $ servantApp e, e)
  where
    middleware :: Env -> Wai.Middleware
    middleware e =
      -- these rewrite the request, so they must be at the top (i.e. applied last)
      versionMiddleware e.disabledVersions
        . internalHandleCompatibilityMiddleware
        -- this also rewrites the request
        . requestIdMiddleware e.appLogger defaultRequestIdHeaderName
        . Metrics.servantPrometheusMiddleware (Proxy @ServantCombinedAPI)
        . GZip.gunzip
        . GZip.gzip GZip.defaultGzipSettings
        . catchErrors e.appLogger defaultRequestIdHeaderName

    servantApp :: Env -> Wai.Application
    servantApp e req cont = do
      let rid = getRequestId defaultRequestIdHeaderName req
      let env = requestIdLens .~ rid $ e
      let localDomain = env.settings.federationDomain
      Servant.serveWithContext
        (Proxy @ServantCombinedAPI)
        (customFormatters :. localDomain :. Servant.EmptyContext)
        ( docsAPI
            :<|> hoistServerWithDomain @BrigAPI (toServantHandler env) servantSitemap
            :<|> hoistServerWithDomain @IAPI.API (toServantHandler env) IAPI.servantSitemap
            :<|> hoistServerWithDomain @FederationAPI (toServantHandler env) federationSitemap
            :<|> hoistServerWithDomain @VersionAPI (toServantHandler env) versionAPI
        )
        req
        cont

-- FUTUREWORK: this rewrites /i/users/handles to /i/handles, for backward
-- compatibility with the old endpoint path during deployment. Once the new
-- endpoint has been deployed, this middleware can be removed.
internalHandleCompatibilityMiddleware :: Wai.Middleware
internalHandleCompatibilityMiddleware app req k =
  app
    ( case Wai.pathInfo req of
        ("i" : "users" : "handles" : rest) ->
          req
            { Wai.pathInfo = ("i" : "handles" : rest)
            }
        _ -> req
    )
    k

type ServantCombinedAPI =
  ( DocsAPI
      :<|> BrigAPI
      :<|> IAPI.API
      :<|> FederationAPI
      :<|> VersionAPI
  )

customFormatters :: Servant.ErrorFormatters
customFormatters =
  Servant.defaultErrorFormatters
    { Servant.bodyParserErrorFormatter = bodyParserErrorFormatter
    }

bodyParserErrorFormatter :: Servant.ErrorFormatter
bodyParserErrorFormatter _ _ errMsg =
  Servant.ServerError
    { Servant.errHTTPCode = HTTP.statusCode HTTP.status400,
      Servant.errReasonPhrase = UTF8.toString $ HTTP.statusMessage HTTP.status400,
      Servant.errBody =
        Aeson.encode $
          Aeson.object
            [ "code" Aeson..= Aeson.Number 400,
              "message" Aeson..= errMsg,
              "label" Aeson..= ("bad-request" :: Text)
            ],
      Servant.errHeaders = [(HTTP.hContentType, HTTPMedia.renderHeader (Servant.contentType (Proxy @Servant.JSON)))]
    }

collectAuthMetrics :: forall r. AppT r ()
collectAuthMetrics = do
  env <- asks (.awsEnv._amazonkaEnv)
  liftIO $
    forever $ do
      mbRemaining <- readAuthExpiration env
      gaugeTokenRemaing mbRemaining
      threadDelay 1_000_000
