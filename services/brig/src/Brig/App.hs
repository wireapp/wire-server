{-# LANGUAGE DeepSubsumption #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
-- FUTUREWORK: Get rid of this option once Polysemy is fully introduced to Brig
{-# OPTIONS_GHC -Wno-orphans #-}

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

module Brig.App
  ( schemaVersion,

    -- * App Environment
    Env (..),
    mkIndexEnv,
    newEnv,
    closeEnv,
    providerTemplatesWithLocale,
    teamTemplatesWithLocale,
    invitationUrlTemplates,
    cargoholdLens,
    galleyLens,
    galleyEndpointLens,
    sparEndpointLens,
    gundeckEndpointLens,
    cargoholdEndpointLens,
    federatorLens,
    wireServerEnterpriseEndpointLens,
    casClientLens,
    hasqlPoolLens,
    smtpEnvLens,
    emailSenderLens,
    awsEnvLens,
    appLoggerLens,
    internalEventsLens,
    requestIdLens,
    providerTemplatesLens,
    emailTemplatesLens,
    templateBrandingLens,
    templateBrandingAsMapLens,
    meetingReplyToLens,
    httpManagerLens,
    http2ManagerLens,
    extGetManagerLens,
    settingsLens,
    publicKeyBundleLens,
    fsWatcherLens,
    turnEnvLens,
    sftEnvLens,
    currentTimeLens,
    zauthEnvLens,
    digestSHA256Lens,
    digestMD5Lens,
    indexEnvLens,
    randomPrekeyLocalLockLens,
    keyPackageLocalLockLens,
    rabbitmqChannelLens,
    disabledVersionsLens,
    disabledFederationVersionsLens,
    enableSFTFederationLens,
    rateLimitEnvLens,
    amqpJobsPublisherChannelLens,
    postgresMigrationLens,
    searchBackendLens,
    initZAuth,
    initLogger,
    initPostgresPool,

    -- * App Monad
    AppT (..),
    viewFederationDomain,
    qualifyLocal,
    qualifyLocal',
    ensureLocal,

    -- * Crutches that should be removed once Brig has been completely transitioned to Polysemy
    wrapClient,
    wrapClientE,
    wrapClientM,
    wrapHttpClient,
    wrapHttpClientE,
    wrapHttp,
    HttpClientIO (..),
    runHttpClientIO,
    liftSem,
    lowerAppT,
    initHttpManagerWithTLSConfig,
    adhocSessionStoreInterpreter,
  )
where

import Bilge qualified as RPC
import Bilge.IO
import Bilge.RPC (HasRequestId (..))
import Brig.AWS qualified as AWS
import Brig.Calling qualified as Calling
import Brig.DeleteQueue.Interpreter
import Brig.Options (ElasticSearchOpts, Opts, Settings (..))
import Brig.Options qualified as Opt
import Brig.Provider.Template
import Brig.Queue.Stomp qualified as Stomp
import Brig.Queue.Types
import Brig.Schema.Run qualified as Migrations
import Brig.Team.Template
import Brig.Template (InvitationUrlTemplates (..), genTemplateBranding, genTemplateBrandingMap)
import Brig.User.Search.Index (IndexEnv (..), MonadIndexIO (..), runIndexIO)
import Brig.User.Template
import Cassandra (runClient)
import Cassandra qualified as Cas
import Cassandra.Util (initCassandraForService)
import Control.AutoUpdate
import Control.Error
import Control.Exception qualified as Ex
import Control.Lens hiding (index, (.=))
import Control.Monad.Catch
import Control.Monad.Trans.Resource
import Data.ByteString qualified as BS
import Data.ByteString.Conversion (fromByteString)
import Data.Credentials (Credentials (..))
import Data.Domain
import Data.Id
import Data.Misc
import Data.PEMKeys (PEMKeys)
import Data.Qualified
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.Time.Clock
import Database.Bloodhound qualified as ES
import HTTP2.Client.Manager (Http2Manager, http2ManagerWithSSLCtx)
import Hasql.Pool (UsageError)
import Hasql.Pool.Extended (initPostgresPool)
import Hasql.Pool.Extended qualified as HasqlPool
import Imports
import Network.AMQP qualified as Q
import Network.AMQP.Extended qualified as Q
import Network.HTTP.Client (responseTimeoutMicro)
import Network.HTTP.Client.OpenSSL
import OpenSSL.EVP.Digest (Digest, getDigestByName)
import OpenSSL.Session (SSLOption (..))
import OpenSSL.Session qualified as SSL
import Polysemy
import Polysemy.Error (Error, runError)
import Polysemy.Fail
import Polysemy.Final
import Polysemy.Input (Input, input, runInputConst)
import Polysemy.TinyLog (TinyLog)
import Prometheus
import System.FSNotify qualified as FS
import System.Logger.Class hiding (Settings, settings)
import System.Logger.Class qualified as LC
import System.Logger.Extended qualified as Log
import Util.Options
import Util.SuffixNamer
import Wire.API.Federation.Error (federationNotImplemented)
import Wire.API.Federation.Version qualified as Federation
import Wire.API.Locale (Locale)
import Wire.API.Routes.Version
import Wire.API.User.Identity
import Wire.AuthenticationSubsystem.Config (ZAuthEnv)
import Wire.AuthenticationSubsystem.Config qualified as AuthenticationSubsystem
import Wire.EmailSending.Options qualified as EmailOpt
import Wire.EmailSending.SMTP qualified as SMTP
import Wire.EmailSubsystem.Template (EmailTemplates (..), Localised, TemplateBranding, forLocale, loadMeetingTemplates)
import Wire.Error (postgresUsageErrorToHttpError)
import Wire.ExternalAccess.External
import Wire.Postgres (PGConstraints)
import Wire.PostgresMigrationOpts
import Wire.RateLimit.Interpreter
import Wire.Sem.Logger.TinyLog (loggerToTinyLogReqId)
import Wire.SessionStore
import Wire.SessionStore.Cassandra
import Wire.SessionStore.Postgres (interpretSessionStoreToPostgres)

schemaVersion :: Int32
schemaVersion = Migrations.lastSchemaVersion

-------------------------------------------------------------------------------
-- Environment

data Env = Env
  { cargohold :: RPC.Request,
    galley :: RPC.Request,
    galleyEndpoint :: Endpoint,
    sparEndpoint :: Endpoint,
    gundeckEndpoint :: Endpoint,
    cargoholdEndpoint :: Endpoint,
    federator :: Maybe Endpoint, -- FUTUREWORK: should we use a better type here? E.g. to avoid fresh connections all the time?
    wireServerEnterpriseEndpoint :: Maybe Endpoint,
    casClient :: Cas.ClientState,
    hasqlPool :: HasqlPool.Pool,
    smtpEnv :: Maybe SMTP.SMTP,
    emailSender :: EmailAddress,
    awsEnv :: AWS.Env,
    appLogger :: Logger,
    internalEvents :: QueueEnv,
    requestId :: RequestId,
    emailTemplates :: EmailTemplates,
    providerTemplates :: Localised ProviderTemplates,
    templateBranding :: TemplateBranding,
    templateBrandingAsMap :: Map Text Text,
    -- | Optional Reply-To for meeting emails (from @emailSMS.general.meeting.replyTo@).
    meetingReplyTo :: Maybe EmailAddress,
    httpManager :: Manager,
    http2Manager :: Http2Manager,
    extGetManager :: (Manager, [Fingerprint Rsa] -> SSL.SSL -> IO ()),
    settings :: Settings,
    publicKeyBundle :: Maybe PEMKeys,
    fsWatcher :: FS.WatchManager,
    turnEnv :: Calling.TurnEnv,
    sftEnv :: Maybe Calling.SFTEnv,
    currentTime :: IO UTCTime,
    zauthEnv :: ZAuthEnv,
    digestSHA256 :: Digest,
    digestMD5 :: Digest,
    indexEnv :: IndexEnv,
    searchBackend :: Opt.SearchBackend,
    randomPrekeyLocalLock :: Maybe (MVar ()),
    keyPackageLocalLock :: MVar (),
    rabbitmqChannel :: MVar Q.Channel,
    disabledVersions :: Set Version,
    disabledFederationVersions :: Set Federation.Version,
    enableSFTFederation :: Maybe Bool,
    rateLimitEnv :: RateLimitEnv,
    amqpJobsPublisherChannel :: MVar Q.Channel,
    postgresMigration :: PostgresMigrationOpts
  }

makeLensesWith (lensRules & lensField .~ suffixNamer) ''Env

-- | Read and parse the DPoP public key bundle once at startup. Returns
-- 'Nothing' when no path is configured or the file is missing/unparseable; in
-- the latter case a warning is logged to aid diagnosis.
loadPublicKeyBundle :: Logger -> Maybe FilePath -> IO (Maybe PEMKeys)
loadPublicKeyBundle lgr path = case path of
  Nothing -> pure Nothing
  Just fp -> do
    contents :: Either Ex.IOException ByteString <- Ex.try $ BS.readFile fp
    case contents of
      Left _ -> do
        Log.warn lgr (Log.msg ("Failed to read DPoP public key bundle from " <> fp))
        pure Nothing
      Right bs -> case fromByteString bs of
        Nothing -> do
          Log.warn lgr (Log.msg ("Failed to parse DPoP public key bundle from " <> fp))
          pure Nothing
        Just keys -> pure $ Just keys

loadEmailTemplates :: Opt.Opts -> IO EmailTemplates
loadEmailTemplates opts = do
  userTemplates <- loadUserTemplates opts
  teamTemplates <- loadTeamTemplatesWithBrigOpts opts
  meetingTemplates <-
    loadMeetingTemplates
      opts.emailSMS.general.templateDir
      (Opt.defaultTemplateLocale opts.settings)
      (Opt.checkedMeetingEmailSender opts.emailSMS.general)
  pure EmailTemplates {userTemplates, teamTemplates, meetingTemplates}

newEnv :: Opts -> IO Env
newEnv opts = do
  either error pure $
    sequenceA_
      [ Opt.validatePropertiesStorage opts.postgresMigration.properties,
        Opt.validateMlsKeyPackagesStorage opts.postgresMigration.mlsKeyPackages,
        migrationToPostgresqlUnsupported "brig.yaml: postgresMigration.clients" opts.postgresMigration.clients,
        migrationToPostgresqlUnsupported "brig.yaml: postgresMigration.federationDomainConfig" opts.postgresMigration.federationDomainConfig,
        migrationToPostgresqlUnsupported "brig.yaml: postgresMigration.userKey" opts.postgresMigration.userKey
      ]
  -- Fail fast at startup: the Postgres search backend requires the brig
  -- user store in Postgres.  Previously this surfaced as a lazy `error` in
  -- the CanonicalInterpreter chain, i.e. only on the first search request.
  when
    ( fromMaybe Opt.SearchBackendElasticSearch opts.searchBackend == Opt.SearchBackendPostgres
        && opts.postgresMigration.user == CassandraStorage
    )
    $ error "UserSearchStore requires the brig user store in Postgres: set postgresMigration.user to PostgresqlStorage or MigrationToPostgresql"
  Just md5 <- getDigestByName "MD5"
  Just sha256 <- getDigestByName "SHA256"
  Just sha512 <- getDigestByName "SHA512"
  lgr <- initLogger opts
  cas <- initCassandra opts lgr
  mgr <- initHttpManager
  h2Mgr <- initHttp2Manager
  ext <- initExtGetManager
  ptp <- loadProviderTemplates opts
  etp <- loadEmailTemplates opts
  let branding = genTemplateBranding . Opt.templateBranding . Opt.general . Opt.emailSMS $ opts
      brandingAsMap = genTemplateBrandingMap . Opt.templateBranding . Opt.general . Opt.emailSMS $ opts
  (emailAWSOpts, emailSMTP) <- emailConn lgr $ Opt.email (Opt.emailSMS opts)
  aws <- AWS.mkEnv lgr (Opt.aws opts) emailAWSOpts mgr
  zau <- initZAuth opts
  clock <- mkAutoUpdate defaultUpdateSettings {updateAction = getCurrentTime}
  w <-
    FS.startManagerConf $
      FS.defaultConfig {FS.confWatchMode = FS.WatchModeOS}
  let turnOpts = Opt.turn opts
  turnSecret <- Text.encodeUtf8 . Text.strip <$> Text.readFile (Opt.secret turnOpts)
  Just sha1 <- getDigestByName "SHA1"
  mCoturnSecret <- forM (Opt.coturnSecret turnOpts) $ (fmap (Text.encodeUtf8 . Text.strip) . Text.readFile)
  turn <- Calling.mkTurnEnv (Opt.serversSource turnOpts) (Opt.tokenTTL turnOpts) (Opt.configTTL turnOpts) turnSecret sha512 sha1 mCoturnSecret
  eventsQueue :: QueueEnv <- case opts.internalEvents.internalEventsQueue of
    StompQueueOpts q -> do
      stomp :: Stomp.Env <- case (opts.stompOptions, opts.settings.stomp) of
        (Just s, Just c) -> Stomp.mkEnv s <$> initCredentials c
        (Just _, Nothing) -> error "STOMP is configured but 'setStomp' is not set"
        (Nothing, Just _) -> error "'setStomp' is present but STOMP is not configured"
        (Nothing, Nothing) -> error "stomp is selected for internal events, but not configured in 'setStomp', STOMP"
      pure (StompQueueEnv (Stomp.broker stomp) q)
    SqsQueueOpts q -> do
      let throttleMillis = fromMaybe Opt.defSqsThrottleMillis opts.settings.sqsThrottleMillis
      SqsQueueEnv aws throttleMillis <$> AWS.getQueueUrl (aws ^. AWS.amazonkaEnv) q
  mSFTEnv <- mapM (Calling.mkSFTEnv sha512) $ Opt.sft opts
  prekeyLocalLock <- case Opt.randomPrekeys opts of
    Just True -> do
      Log.info lgr $ Log.msg (Log.val "randomPrekeys: active")
      Just <$> newMVar ()
    _ -> do
      Log.info lgr $ Log.msg (Log.val "randomPrekeys: not active; using dynamoDB instead.")
      pure Nothing
  kpLock <- newMVar ()
  rabbitChan <- Q.mkRabbitMqChannelMVar lgr (Just "brig") opts.rabbitmq
  let allDisabledVersions = foldMap expandVersionExp opts.settings.disabledAPIVersions
      allDisabledFederationVersions = foldMap Federation.expandVersionExp opts.settings.disabledFederationAPIVersions
  idxEnv <- mkIndexEnv opts.elasticsearch lgr (Opt.galley opts) mgr
  rateLimitEnv <- newRateLimitEnv opts.settings.passwordHashingRateLimit
  hasqlPool <- initPostgresPool opts.postgresqlPool opts.postgresql opts.postgresqlPassword
  amqpJobsPublisherChannel <- Q.mkRabbitMqChannelMVar lgr (Just "brig") opts.rabbitmq
  pubKeyBundle <- loadPublicKeyBundle lgr opts.settings.publicKeyBundle
  pure $!
    Env
      { cargohold = mkEndpoint $ opts.cargohold,
        galley = mkEndpoint $ opts.galley,
        galleyEndpoint = opts.galley,
        sparEndpoint = opts.spar,
        gundeckEndpoint = opts.gundeck,
        cargoholdEndpoint = opts.cargohold,
        federator = opts.federatorInternal,
        wireServerEnterpriseEndpoint = opts.wireServerEnterprise,
        casClient = cas,
        hasqlPool = hasqlPool,
        smtpEnv = emailSMTP,
        emailSender = Opt.checkedEmailSender $ opts.emailSMS.general,
        awsEnv = aws, -- used by `journalEvent` directly
        appLogger = lgr,
        internalEvents = (eventsQueue :: QueueEnv),
        requestId = RequestId defRequestId,
        emailTemplates = etp,
        providerTemplates = ptp,
        templateBranding = branding,
        templateBrandingAsMap = brandingAsMap,
        meetingReplyTo = opts.emailSMS.general.meeting >>= (.replyTo),
        httpManager = mgr,
        http2Manager = h2Mgr,
        extGetManager = ext,
        settings = opts.settings,
        publicKeyBundle = pubKeyBundle,
        turnEnv = turn,
        sftEnv = mSFTEnv,
        fsWatcher = w,
        currentTime = clock,
        zauthEnv = zau,
        digestMD5 = md5,
        digestSHA256 = sha256,
        indexEnv = idxEnv,
        searchBackend = fromMaybe Opt.SearchBackendElasticSearch opts.searchBackend,
        randomPrekeyLocalLock = prekeyLocalLock,
        keyPackageLocalLock = kpLock,
        rabbitmqChannel = rabbitChan,
        disabledVersions = allDisabledVersions,
        disabledFederationVersions = allDisabledFederationVersions,
        enableSFTFederation = opts.multiSFT,
        rateLimitEnv,
        amqpJobsPublisherChannel,
        postgresMigration = opts.postgresMigration
      }
  where
    emailConn _ (EmailOpt.EmailAWS aws) = pure (Just aws, Nothing)
    emailConn lgr (EmailOpt.EmailSMTP s) = do
      let h = s.smtpEndpoint.host
          p = Just . fromInteger . toInteger $ s.smtpEndpoint.port
      smtpCredentials <- case EmailOpt.smtpCredentials s of
        Just (EmailOpt.EmailSMTPCredentials u p') -> do
          Just . (SMTP.Username u,) . SMTP.Password <$> initCredentials p'
        _ -> pure Nothing
      smtp <- SMTP.initSMTP lgr h p smtpCredentials (EmailOpt.smtpConnType s)
      pure (Nothing, Just smtp)
    mkEndpoint service = RPC.host (encodeUtf8 service.host) . RPC.port service.port $ RPC.empty

mkIndexEnv :: ElasticSearchOpts -> Logger -> Endpoint -> Manager -> IO IndexEnv
mkIndexEnv esOpts logger galleyEp rpcHttpManager = do
  mEsCreds :: Maybe Credentials <- for esOpts.credentials initCredentials
  mEsAddCreds :: Maybe Credentials <- for esOpts.additionalCredentials initCredentials

  let mkBhEnv skipVerifyTls mCustomCa mCreds url = do
        mgr <- initHttpManagerWithTLSConfig skipVerifyTls mCustomCa
        let bhe = ES.mkBHEnv url mgr
        pure $ maybe bhe (\creds -> bhe {ES.bhRequestHook = ES.basicAuthHook (ES.EsUsername creds.username) (ES.EsPassword creds.password)}) mCreds
      esLogger = Log.clone (Just "index.brig") logger
  bhEnv <- mkBhEnv esOpts.insecureSkipVerifyTls esOpts.caCert mEsCreds esOpts.url
  additionalBhEnv <-
    for esOpts.additionalWriteIndexUrl $
      mkBhEnv esOpts.additionalInsecureSkipVerifyTls esOpts.additionalCaCert mEsAddCreds
  pure $
    IndexEnv
      { idxLogger = esLogger,
        idxElastic = bhEnv,
        idxRequest = Nothing,
        idxName = esOpts.index,
        idxAdditionalName = esOpts.additionalWriteIndex,
        idxAdditionalElastic = additionalBhEnv,
        idxGalley = galleyEp,
        idxRpcHttpManager = rpcHttpManager,
        idxCredentials = mEsCreds
      }

initZAuth :: Opts -> IO ZAuthEnv
initZAuth o = do
  let zOpts = Opt.zauth o
      privateKeys = Opt.privateKeys zOpts
      publicKeys = Opt.publicKeys zOpts
  sk <- AuthenticationSubsystem.readKeys privateKeys
  pk <- AuthenticationSubsystem.readKeys publicKeys
  case (sk, pk) of
    (Nothing, _) -> error ("No private key in: " ++ privateKeys)
    (_, Nothing) -> error ("No public key in: " ++ publicKeys)
    (Just s, Just p) -> AuthenticationSubsystem.mkZAuthEnv s p $ Opt.authSettings zOpts

initHttpManager :: IO Manager
initHttpManager = do
  initHttpManagerWithTLSConfig False Nothing

initHttpManagerWithTLSConfig :: Bool -> Maybe FilePath -> IO Manager
initHttpManagerWithTLSConfig skipTlsVerify mCustomCa = do
  -- See Note [SSL context]
  ctx <- SSL.context
  SSL.contextAddOption ctx SSL_OP_NO_SSLv2
  SSL.contextAddOption ctx SSL_OP_NO_SSLv3
  SSL.contextSetCiphers ctx "HIGH"
  if skipTlsVerify
    then SSL.contextSetVerificationMode ctx SSL.VerifyNone
    else
      SSL.contextSetVerificationMode ctx $
        SSL.VerifyPeer True True Nothing
  case mCustomCa of
    Nothing -> SSL.contextSetDefaultVerifyPaths ctx
    Just customCa -> do
      filePath <- canonicalizePath customCa
      SSL.contextSetCAFile ctx filePath
  -- Unfortunately, there are quite some AWS services we talk to
  -- (e.g. SES, Dynamo) that still only support TLSv1.
  -- Ideally: SSL.contextAddOption ctx SSL_OP_NO_TLSv1
  newManager
    (opensslManagerSettings (pure ctx))
      { managerConnCount = 1024,
        managerIdleConnectionCount = 4096,
        managerResponseTimeout = responseTimeoutMicro 10000000
      }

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

-- Note [SSL context]
-- ~~~~~~~~~~~~
--
-- 'openSslManagerSettings' takes an IO action for creating the context;
-- presumably a new context is created for each connection, then. However,
-- judging by comments at https://github.com/snoyberg/http-client/pull/227,
-- it should be fine to reuse the context, and reusing it is probably
-- faster. So, we reuse the context.
initExtGetManager :: IO (Manager, [Fingerprint Rsa] -> SSL.SSL -> IO ())
initExtGetManager = do
  let disableTlsV1 = False
  extEnv <- initExtEnv disableTlsV1
  pure $ extEnv.extGetManager

initLogger :: Opts -> IO Logger
initLogger opts =
  Log.mkLogger opts.logLevel opts.logNetStrings opts.logFormat

initCassandra :: Opts -> Logger -> IO Cas.ClientState
initCassandra o g =
  initCassandraForService
    (Opt.cassandra o)
    "brig"
    (Opt.discoUrl o)
    (Just schemaVersion)
    g

teamTemplatesWithLocale :: (MonadReader Env m) => Maybe Locale -> m (Locale, TeamTemplates)
teamTemplatesWithLocale l = forLocale l <$> asks (.emailTemplates.teamTemplates)

providerTemplatesWithLocale :: (MonadReader Env m) => Maybe Locale -> m (Locale, ProviderTemplates)
providerTemplatesWithLocale l = forLocale l <$> asks (.providerTemplates)

invitationUrlTemplates :: (MonadReader Env m) => m InvitationUrlTemplates
invitationUrlTemplates = do
  -- this works because team templates is not affected by `forLocale`; it is useful where we
  -- use the `TeamTemplates` only for finding invitation url templates (those are not localized).
  teamTemplates <- snd <$> teamTemplatesWithLocale Nothing
  pure $
    InvitationUrlTemplates
      { personalUser = teamTemplates.existingUserInvitationEmail.invitationEmailUrl,
        newUser = teamTemplates.invitationEmail.invitationEmailUrl
      }

closeEnv :: Env -> IO ()
closeEnv e = do
  Cas.shutdown $ e.casClient
  FS.stopManager $ e.fsWatcher
  Log.flush $ e.appLogger
  Log.close $ e.appLogger

-------------------------------------------------------------------------------
-- App Monad

newtype AppT r a = AppT
  { unAppT :: (Member (Final IO) r) => ReaderT Env (Sem r) a
  }
  deriving
    ( Semigroup,
      Monoid
    )
    via (Ap (AppT r) a)

lowerAppT :: (Member (Final IO) r) => Env -> AppT r a -> Sem r a
lowerAppT env (AppT r) = runReaderT r env

instance Functor (AppT r) where
  fmap fab (AppT x0) = AppT $ fmap fab x0

instance Applicative (AppT r) where
  pure a = AppT $ pure a
  (AppT x0) <*> (AppT x1) = AppT $ x0 <*> x1

instance Monad (AppT r) where
  (AppT x0) >>= f = AppT $ x0 >>= unAppT . f

instance MonadIO (AppT r) where
  liftIO io = AppT $ lift $ embedFinal io

instance MonadMonitor (AppT r) where
  doIO = liftIO

instance MonadThrow (AppT r) where
  throwM = liftIO . throwM

instance (Member Fail r) => MonadFail (AppT r) where
  fail = AppT . fail

instance (Member (Final IO) r) => MonadThrow (Sem r) where
  throwM = embedFinal . throwM @IO

instance (Member (Final IO) r) => MonadCatch (Sem r) where
  catch m handler = withStrategicToFinal @IO $ do
    m' <- runS m
    st <- getInitialStateS
    handler' <- bindS handler
    pure $ m' `catch` \e -> handler' $ e <$ st

instance MonadCatch (AppT r) where
  catch (AppT m) handler = AppT $
    ReaderT $ \env ->
      catch (runReaderT m env) (\x -> runReaderT (unAppT $ handler x) env)

instance MonadReader Env (AppT r) where
  ask = AppT ask
  local f (AppT m) = AppT $ local f m

liftSem :: Sem r a -> AppT r a
liftSem sem = AppT $ lift sem

instance (MonadIO m) => MonadLogger (ReaderT Env m) where
  log l m = do
    g <- asks (.appLogger)
    r <- asks (.requestId)
    Log.log g l $ field "request" (unRequestId r) ~~ m

instance MonadLogger (AppT r) where
  log l m = do
    g <- asks (.appLogger)
    r <- asks (.requestId)
    AppT $
      lift $
        embedFinal @IO $
          Log.log g l $
            field "request" (unRequestId r) ~~ m

instance MonadLogger (ExceptT err (AppT r)) where
  log l m = lift (LC.log l m)

instance MonadHttp (AppT r) where
  handleRequestWithCont req handler = do
    manager <- asks (.httpManager)
    liftIO $ withResponse req manager handler

-- | The function serves as a crutch while Brig is being polysemised. Use it
-- whenever the compiler complains that there is no instance of `MonadClient`
-- for `AppT r`. It can be removed once there is no `AppT` anymore.
wrapClient :: ReaderT Env Cas.Client a -> AppT r a
wrapClient m = do
  env <- ask
  runClient env.casClient $ runReaderT m env

wrapClientE :: ExceptT e (ReaderT Env Cas.Client) a -> ExceptT e (AppT r) a
wrapClientE = mapExceptT wrapClient

wrapClientM :: MaybeT (ReaderT Env Cas.Client) b -> MaybeT (AppT r) b
wrapClientM = mapMaybeT wrapClient

wrapHttp ::
  HttpClientIO a ->
  AppT r a
wrapHttp action = do
  env <- ask
  runHttpClientIO env action

newtype HttpClientIO a = HttpClientIO
  { unHttpClientIO :: ReaderT Env (HttpT Cas.Client) a
  }
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadReader Env,
      MonadLogger,
      MonadHttp,
      MonadIO,
      MonadThrow,
      MonadCatch,
      MonadMask,
      MonadUnliftIO,
      MonadIndexIO
    )

runHttpClientIO :: (MonadIO m) => Env -> HttpClientIO a -> m a
runHttpClientIO env =
  runClient (env.casClient)
    . runHttpT (env.httpManager)
    . flip runReaderT env
    . unHttpClientIO

instance HasRequestId HttpClientIO where
  getRequestId = asks (.requestId)

instance Cas.MonadClient HttpClientIO where
  liftClient cl = do
    env <- ask
    liftIO $ runClient (asks (.casClient) env) cl
  localState f = local (casClientLens %~ f)

instance MonadMonitor HttpClientIO where
  doIO = liftIO

wrapHttpClient ::
  HttpClientIO a ->
  AppT r a
wrapHttpClient = wrapHttp

wrapHttpClientE :: ExceptT e HttpClientIO a -> ExceptT e (AppT r) a
wrapHttpClientE = mapExceptT wrapHttpClient

instance (MonadIO m) => MonadIndexIO (ReaderT Env m) where
  liftIndexIO m = asks (.indexEnv) >>= \e -> runIndexIO e m

instance MonadIndexIO (AppT r) where
  liftIndexIO m = do
    AppT $ mapReaderT (embedToFinal @IO) $ liftIndexIO m

instance (MonadIndexIO (AppT r)) => MonadIndexIO (ExceptT err (AppT r)) where
  liftIndexIO m = asks (.indexEnv) >>= \e -> runIndexIO e m

instance HasRequestId (AppT r) where
  getRequestId = asks (.requestId)

-------------------------------------------------------------------------------
-- Ad hoc interpreters

-- | similarly to `wrapClient`, this function serves as a crutch while Brig is being polysemised.
adhocSessionStoreInterpreter :: (MonadIO m, MonadReader Env m) => Sem (SessionStore ': SessionStoreStack) a -> m a
adhocSessionStoreInterpreter action = do
  env <- ask
  let runWith = runSessionStore env.hasqlPool env.appLogger env.requestId
  liftIO $ case env.postgresMigration.sessions of
    PostgresqlStorage -> runWith interpretSessionStoreToPostgres action
    -- Sessions have no dual-write; 'MigrationToPostgresql' keeps using Cassandra.
    _ -> runWith (interpretSessionStoreCassandra env.casClient) action

-- | Effects below the 'SessionStore' slot for the ad-hoc interpreters.  The
-- Postgres interpreter needs 'Input Pool' and 'Error UsageError' supplied
-- locally; 'TinyLog' is kept for the interpreter's logging.
type SessionStoreStack =
  [ TinyLog,
    Input HasqlPool.Pool,
    Error UsageError,
    Embed IO,
    Final IO
  ]

-- | Runs a SessionStore interpreter over 'SessionStoreStack': supplies
-- Input Pool and Error UsageError locally and surfaces UsageError as an
-- HttpError exception.
runSessionStore ::
  HasqlPool.Pool ->
  Logger ->
  RequestId ->
  ( forall r.
    (PGConstraints r, Member TinyLog r) =>
    InterpreterFor SessionStore r
  ) ->
  Sem (SessionStore ': SessionStoreStack) a ->
  IO a
runSessionStore pool logger reqId interp act = do
  eith <-
    runFinal
      . embedToFinal
      . runError @UsageError
      . runInputConst pool
      . loggerToTinyLogReqId reqId logger
      . interp
      $ act
  case eith of
    Left e -> throwM (postgresUsageErrorToHttpError e)
    Right a -> pure a

--------------------------------------------------------------------------------
-- Federation

viewFederationDomain :: (MonadReader Env m) => m Domain
viewFederationDomain = asks (.settings.federationDomain)

-- FUTUREWORK: rename to 'qualifyLocalMtl'
qualifyLocal :: (MonadReader Env m) => a -> m (Local a)
qualifyLocal a = toLocalUnsafe <$> viewFederationDomain <*> pure a

-- FUTUREWORK: rename to 'qualifyLocalPoly'
qualifyLocal' :: ((Member (Input (Local ()))) r) => a -> Sem r (Local a)
qualifyLocal' a = flip toLocalUnsafe a . tDomain <$> input

-- | Convert a qualified value into a local one. Throw if the value is not actually local.
ensureLocal :: Qualified a -> AppT r (Local a)
ensureLocal x = do
  loc <- qualifyLocal ()
  foldQualified loc pure (\_ -> throwM federationNotImplemented) x
