{-# LANGUAGE OverloadedStrings #-}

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

module Testlib.Env where

import Control.Concurrent.MVar
import qualified Control.Exception as E
import Control.Monad.Codensity
import Control.Monad.IO.Class
import Control.Monad.Reader
import Data.Foldable
import Data.Function ((&))
import Data.Functor
import Data.IORef
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Traversable (for)
import qualified Data.Yaml as Yaml
import qualified Database.CQL.IO as Cassandra
import GHC.Stack
import qualified Network.HTTP.Client as HTTP
import qualified OpenSSL.Session as OpenSSL
import System.Directory
import System.Environment (lookupEnv)
import System.Exit
import System.FilePath
import System.IO
import System.IO.Temp
import Testlib.ResourcePool
import Testlib.Types
import Text.Read (readMaybe)
import Prelude

serviceHostPort :: ServiceMap -> Service -> HostPort
serviceHostPort m Brig = m.brig
serviceHostPort m Galley = m.galley
serviceHostPort m Cannon = m.cannon
serviceHostPort m Gundeck = m.gundeck
serviceHostPort m Cargohold = m.cargohold
serviceHostPort m Nginz = m.nginz
serviceHostPort m WireProxy = m.proxy
serviceHostPort m Spar = m.spar
serviceHostPort m BackgroundWorker = m.backgroundWorker
serviceHostPort m Stern = m.stern
serviceHostPort m FederatorInternal = m.federatorInternal
serviceHostPort m WireServerEnterprise = m.wireServerEnterprise

mkGlobalEnv :: FilePath -> Codensity IO GlobalEnv
mkGlobalEnv cfgFile = do
  absCfgFile <- liftIO $ makeAbsolute cfgFile
  eith <- liftIO $ Yaml.decodeFileEither absCfgFile
  intConfig <- liftIO $ case eith of
    Left err -> do
      hPutStrLn stderr $ "Could not parse " <> absCfgFile <> ": " <> Yaml.prettyPrintParseException err
      exitFailure
    Right (intConfig :: IntegrationConfig) -> pure intConfig

  let devEnvProjectRoot = case splitPath (takeDirectory absCfgFile) of
        [] -> Nothing
        ps ->
          if last ps == "services"
            then Just (joinPath (init ps))
            else Nothing
      getCassCertFilePath :: IO (Maybe FilePath) =
        maybe
          (pure Nothing)
          ( \certFilePath ->
              if isAbsolute certFilePath
                then pure $ Just certFilePath
                else for devEnvProjectRoot $ \projectRoot -> makeAbsolute $ combine projectRoot certFilePath
          )
          intConfig.cassandra.cassTlsCa

  mbCassCertFilePath <- liftIO $ getCassCertFilePath
  mbSSLContext <- liftIO $ createSSLContext mbCassCertFilePath
  let basicCassSettings =
        Cassandra.defSettings
          & Cassandra.setContacts intConfig.cassandra.cassHost []
          & Cassandra.setPortNumber (fromIntegral intConfig.cassandra.cassPort)
      cassSettings = maybe basicCassSettings (\sslCtx -> Cassandra.setSSLContext sslCtx basicCassSettings) mbSSLContext
  gCassClient <- Cassandra.init cassSettings
  let resources = backendResources (Map.elems intConfig.dynamicBackends)
  resourcePool <-
    liftIO $
      createBackendResourcePool
        resources
        intConfig.rabbitmq
        gCassClient
  let sm =
        Map.fromList $
          [ (intConfig.backendOne.originDomain, intConfig.backendOne.beServiceMap),
            (intConfig.backendTwo.originDomain, intConfig.backendTwo.beServiceMap),
            (intConfig.federationV0.originDomain, intConfig.federationV0.beServiceMap),
            (intConfig.federationV1.originDomain, intConfig.federationV1.beServiceMap),
            (intConfig.federationV2.originDomain, intConfig.federationV2.beServiceMap),
            (intConfig.federationV3.originDomain, intConfig.federationV3.beServiceMap),
            (intConfig.federationV4.originDomain, intConfig.federationV4.beServiceMap)
          ]
            <> [(berDomain resource, resourceServiceMap resource) | resource <- resources]
  tempDir <- Codensity $ withSystemTempDirectory "test"
  timeOutSeconds <-
    liftIO $
      fromMaybe 10 . (readMaybe @Int =<<) <$> lookupEnv "TEST_TIMEOUT_SECONDS"
  gCellsEventWatchersLock <- liftIO newEmptyMVar
  gCellsEventWatchers <- liftIO $ newIORef mempty
  Codensity $ \k -> do
    E.finally (k ()) $ do
      watchers <- readIORef gCellsEventWatchers
      traverse_ stopQueueWatcher watchers
  pure
    GlobalEnv
      { gServiceMap = sm,
        gDomain1 = intConfig.backendOne.originDomain,
        gDomain2 = intConfig.backendTwo.originDomain,
        gIntegrationTestHostName = intConfig.integrationTestHostName,
        gFederationV0Domain = intConfig.federationV0.originDomain,
        gFederationV1Domain = intConfig.federationV1.originDomain,
        gFederationV2Domain = intConfig.federationV2.originDomain,
        gFederationV3Domain = intConfig.federationV3.originDomain,
        gFederationV4Domain = intConfig.federationV4.originDomain,
        gDynamicDomains = (.domain) <$> Map.elems intConfig.dynamicBackends,
        gDefaultAPIVersion = 20,
        gServicesCwdBase = devEnvProjectRoot <&> (</> "services"),
        gBackendResourcePool = resourcePool,
        gRabbitMQConfig = intConfig.rabbitmq,
        gRabbitMQConfigV0 = intConfig.rabbitmqV0,
        gRabbitMQConfigV1 = intConfig.rabbitmqV1,
        gRabbitMQConfigV2 = intConfig.rabbitmqV2,
        gRabbitMQConfigV3 = intConfig.rabbitmqV3,
        gRabbitMQConfigV4 = intConfig.rabbitmqV4,
        gTempDir = tempDir,
        gTimeOutSeconds = timeOutSeconds,
        gDNSMockServerConfig = intConfig.dnsMockServer,
        gCellsEventQueue = intConfig.cellsEventQueue,
        gCellsEventWatchersLock,
        gCellsEventWatchers,
        gCassClient
      }
  where
    createSSLContext :: Maybe FilePath -> IO (Maybe OpenSSL.SSLContext)
    createSSLContext (Just certFilePath) = do
      print ("TLS: Connecting to Cassandra with TLS. Provided CA path:" ++ certFilePath)
      sslContext <- OpenSSL.context
      OpenSSL.contextSetCAFile sslContext certFilePath
      OpenSSL.contextSetVerificationMode
        sslContext
        OpenSSL.VerifyPeer
          { vpFailIfNoPeerCert = True,
            vpClientOnce = True,
            vpCallback = Nothing
          }
      pure $ Just sslContext
    createSSLContext Nothing = pure Nothing

mkEnv :: Maybe String -> GlobalEnv -> Codensity IO Env
mkEnv currentTestName ge = do
  mls <- liftIO . newIORef =<< mkMLSState
  -- Fresh connection pool per test: HTTP requests must never reuse
  -- keep-alive connections (or their state) from a previous test. The manager
  -- closes itself automatically once the env (its only holder) is unreachable;
  -- the explicit `closeManager` is deprecated.
  manager <- liftIO $ HTTP.newManager HTTP.defaultManagerSettings
  liftIO $ do
    curlTrace <- newIORef []
    reqId <- newIORef 0
    pure
      Env
        { serviceMap = gServiceMap ge,
          domain1 = gDomain1 ge,
          domain2 = gDomain2 ge,
          requestIdCounter = reqId,
          integrationTestHostName = gIntegrationTestHostName ge,
          federationV0Domain = gFederationV0Domain ge,
          federationV1Domain = gFederationV1Domain ge,
          federationV2Domain = gFederationV2Domain ge,
          federationV3Domain = gFederationV3Domain ge,
          federationV4Domain = gFederationV4Domain ge,
          dynamicDomains = gDynamicDomains ge,
          defaultAPIVersion = gDefaultAPIVersion ge,
          -- hardcode API versions for federated domains because they don't have
          -- latest things. Ensure we do not use development API versions in
          -- those domains.
          apiVersionByDomain =
            Map.fromList
              [ (gFederationV0Domain ge, 4),
                (gFederationV1Domain ge, 5),
                (gFederationV2Domain ge, 8),
                (gFederationV3Domain ge, 8),
                (gFederationV4Domain ge, 18)
              ],
          manager = manager,
          servicesCwdBase = gServicesCwdBase ge,
          mls = mls,
          resourcePool = ge.gBackendResourcePool,
          rabbitMQConfig = ge.gRabbitMQConfig,
          timeOutSeconds = ge.gTimeOutSeconds,
          currentTestName,
          dnsMockServerConfig = ge.gDNSMockServerConfig,
          cellsEventQueue = ge.gCellsEventQueue,
          cellsEventWatchersLock = ge.gCellsEventWatchersLock,
          cellsEventWatchers = ge.gCellsEventWatchers,
          cassClient = ge.gCassClient,
          curlTrace
        }

allCiphersuites :: [Ciphersuite]
allCiphersuites = map Ciphersuite ["0x0001", "0x0002", "0x0005", "0x0007"]

-- | The post-quantum suites from table 2 of draft-ietf-mls-pq-ciphersuites-07.
-- mls-test-cli cannot make key packages for the private-use codepoints
-- (0xF001 to 0xF00B), so wire-api unit tests cover those.
pqCiphersuites :: [Ciphersuite]
pqCiphersuites =
  map
    Ciphersuite
    [ "0x0010",
      "0x0011",
      "0x0012",
      "0x0013",
      "0x0014",
      "0x0015",
      "0x0016",
      "0x0017",
      "0x0020",
      "0x0021",
      "0x0022"
    ]

mkMLSState :: Codensity IO MLSState
mkMLSState = Codensity $ \k ->
  withSystemTempDirectory "mls" $ \tmp -> do
    k
      MLSState
        { baseDir = tmp,
          convs = mempty,
          clientGroupState = mempty,
          historyClientState = mempty
        }

getMLSConv :: (HasCallStack) => ConvId -> App MLSConv
getMLSConv convId = do
  mConv <- Map.lookup convId . (.convs) <$> getMLSState
  case mConv of
    Just conv -> pure conv
    Nothing -> do
      assertFailure $ "MLSConv not found, convId=" <> show convId

withAPIVersion :: Int -> App a -> App a
withAPIVersion v = local $ \e -> e {defaultAPIVersion = v}
