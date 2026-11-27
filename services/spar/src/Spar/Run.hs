{-# LANGUAGE RecordWildCards #-}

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

-- | The entry point for Spar.
--
-- (Well, as close to the entry point as we can get. The executable is produced by
-- @exec/Main.hs@, but it's just a wrapper over 'runServer'.)
module Spar.Run
  ( initCassandra,
    initPostgresPoolFromOpts,
    runServer,
    mkApp,
    rejectScimStoreMigration,
  )
where

import qualified Bilge
import Cassandra as Cas
import Cassandra.Util (initCassandraForService)
import Control.Exception (ErrorCall (ErrorCall), throwIO)
import Control.Lens (to, (^.))
import qualified Data.ByteString.UTF8 as UTF8
import Data.Id
import Data.Metrics.Servant (servantPrometheusMiddleware)
import Data.Proxy (Proxy (Proxy))
import Data.Text.Encoding
import qualified Hasql.Pool.Extended as HasqlPoolExt
import Imports
import Network.URI
import Network.Wai (Application)
import qualified Network.Wai as Wai
import qualified Network.Wai.Middleware.Gunzip as GZip
import Network.Wai.Utilities.Server
import qualified Network.Wai.Utilities.Server as WU
import qualified SAML2.WebSSO as SAML
import Spar.API (SparAPI, app)
import Spar.App
import qualified Spar.Data as Data
import Spar.Options as Opt
import Spar.Orphans ()
import System.Logger (Logger)
import qualified System.Logger.Extended as Log
import qualified URI.ByteString as URI
import Util.Options
import qualified Web.Scim.Schema.Common as Scim
import Wire.API.Routes.Version (expandVersionExp)
import Wire.API.Routes.Version.Wai
import Wire.PostgresMigrationOpts (PostgresMigrationOpts (..), StorageLocation (..))
import Wire.PostgresMigrations (runAllMigrations)
import Wire.ScimSubsystem.Interpreter

----------------------------------------------------------------------
-- cassandra

initCassandra :: Opts -> Logger -> IO ClientState
initCassandra opts lgr =
  initCassandraForService
    (Opt.cassandra opts)
    "spar"
    (Opt.discoUrl opts)
    (Just Data.schemaVersion)
    lgr

----------------------------------------------------------------------
-- servant / wai / warp

runServer :: Opts -> IO ()
runServer sparCtxOpts = do
  let shost :: String = sparCtxOpts ^. to saml . SAML.cfgSPHost
      sport :: Int = sparCtxOpts ^. to saml . SAML.cfgSPPort
  (wrappedApp, ctxOpts) <- mkApp sparCtxOpts
  let logger = sparCtxLogger ctxOpts
  for_ ctxOpts.sparCtxHasqlPool \pool -> runAllMigrations pool.rawPool logger
  let settings = newSettings $ defaultServer shost (fromIntegral sport) logger
  WU.runSettingsWithShutdown settings wrappedApp Nothing

-- | Postgres is optional: no pool is created when 'postgresql' is absent.
-- A 'postgresql' block without 'postgresqlPool' is rejected at startup.
initPostgresPoolFromOpts :: Opts -> IO (Maybe HasqlPoolExt.Pool)
initPostgresPoolFromOpts opts = case (Opt.postgresql opts, Opt.postgresqlPool opts) of
  (Nothing, _) -> pure Nothing
  (Just pgConfig, Just poolConfig) -> Just <$> HasqlPoolExt.initPostgresPool poolConfig pgConfig (Opt.postgresqlPassword opts)
  (Just _, Nothing) -> throwIO (ErrorCall "spar.yaml: postgresqlPool is required when postgresql is set")

-- | There is no Cassandra -> Postgres data migration for the SCIM token and
-- external-id stores, so @migration-to-postgresql@ would silently hide all
-- existing tokens and mappings. Refuse to start instead; operators must pick
-- @cassandra@ or @postgresql@ explicitly.
rejectScimStoreMigration :: PostgresMigrationOpts -> IO ()
rejectScimStoreMigration opts =
  for_ [("scimTokens", opts.scimTokens), ("scimExternalIds", opts.scimExternalIds)] $ \case
    (key, MigrationToPostgresql) ->
      throwIO . ErrorCall $
        "spar.yaml: postgresMigration."
          <> key
          <> ": migration-to-postgresql is not supported (no data migration exists); use cassandra or postgresql"
    _ -> pure ()

mkApp :: Opts -> IO (Application, Env)
mkApp sparCtxOpts = do
  rejectScimStoreMigration sparCtxOpts.postgresMigration
  let logLevel = saml sparCtxOpts ^. SAML.cfgLogLevel
  sparCtxLogger <- Log.mkLogger logLevel (logNetStrings sparCtxOpts) (logFormat sparCtxOpts)
  sparCtxCas <- initCassandra sparCtxOpts sparCtxLogger
  sparCtxHasqlPool <- initPostgresPoolFromOpts sparCtxOpts
  sparCtxHttpManager <- Bilge.newManager Bilge.defaultManagerSettings
  let sparCtxHttpBrig =
        Bilge.host (sparCtxOpts ^. to brig . to host . to encodeUtf8)
          . Bilge.port (sparCtxOpts ^. to brig . to port)
          $ Bilge.empty
  let sparCtxHttpGalley =
        Bilge.host (sparCtxOpts ^. to galley . to host . to encodeUtf8)
          . Bilge.port (sparCtxOpts ^. to galley . to port)
          $ Bilge.empty
  let sparCtxRequestId = RequestId defRequestId
  sparCtxScimSubsystemConfig <- do
    let bsUri :: URI.URI
        bsUri = sparCtxOpts.scimBaseUri

        crash :: String -> IO a
        crash msg = throwIO (ErrorCall $ "spar.yaml: scimBaseUri must be absolute URI (with server domain): " <> show (bsUri, msg))

    scimUri :: Scim.URI <- do
      maybe (crash "no parse") (pure . Scim.URI)
        . parseURI
        . UTF8.toString
        . URI.normalizeURIRef' URI.noNormalization
        $ bsUri

    pure (ScimSubsystemConfig scimUri)

  let ctx0 = Env {..}
  let heavyLogOnly :: (Wai.Request, LByteString) -> Maybe (Wai.Request, LByteString)
      heavyLogOnly out@(req, _) =
        if Wai.requestMethod req == "POST" && Wai.pathInfo req == ["sso", "finalize-login"]
          then Just out
          else Nothing
  let middleware =
        versionMiddleware (foldMap expandVersionExp (disabledAPIVersions sparCtxOpts))
          . requestIdMiddleware (ctx0.sparCtxLogger) defaultRequestIdHeaderName
          . WU.heavyDebugLogging heavyLogOnly logLevel sparCtxLogger defaultRequestIdHeaderName
          . servantPrometheusMiddleware (Proxy @SparAPI)
          . GZip.gunzip
          . WU.catchErrors sparCtxLogger defaultRequestIdHeaderName
          -- Error 'Response's are usually not thrown as exceptions, but logged in
          -- 'renderSparErrorWithLogging' before the 'Application' can construct a 'Response'
          -- value, when there is still all the type information around.  'WU.catchErrors' is
          -- still here for errors outside the power of the 'Application', like network
          -- outages.
          . SAML.setHttpCachePolicy
  pure (middleware $ app ctx0, ctx0)
