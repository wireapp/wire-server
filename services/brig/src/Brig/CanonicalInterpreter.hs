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

module Brig.CanonicalInterpreter where

import Brig.AWS (amazonkaEnv, prekeyTable)
import Brig.App as App
import Brig.DeleteQueue.Interpreter as DQ
import Brig.IO.Intra (runEvents)
import Brig.Options (SearchBackend (..), Settings (consumableNotifications), federationDomainConfigs, federationStrategy)
import Brig.Options qualified as Opt
import Brig.Template (InvitationUrlTemplates)
import Brig.User.Search.Index (IndexEnv (..))
import Cassandra qualified as Cas
import Control.Exception (ErrorCall)
import Control.Lens (to, (^.), _Just)
import Control.Monad.Catch (throwM)
import Data.Coerce (coerce)
import Data.Qualified (Local, toLocalUnsafe)
import Data.Set qualified as Set
import Data.ZAuth.CryptoSign (CryptoSign, runCryptoSign)
import Hasql.Pool (UsageError)
import Hasql.Pool.Extended qualified as HasqlPoolExt
import Imports
import Network.Wai.Utilities.Error qualified as Wai
import Polysemy
import Polysemy.Async
import Polysemy.Conc
import Polysemy.Embed (runEmbedded)
import Polysemy.Error (Error, errorToIOFinal, mapError, runError)
import Polysemy.Input (Input, runInputConst)
import Polysemy.Internal.Kind
import Polysemy.Resource
import Polysemy.TinyLog (TinyLog)
import Wire.API.Error (ErrorS, errorToWai)
import Wire.API.Error.Galley
import Wire.API.Federation.Client qualified
import Wire.API.Federation.Error
import Wire.API.Federation.Version qualified as Federation
import Wire.API.Team.Collaborator
import Wire.ActivationCodeStore (ActivationCodeStore)
import Wire.ActivationCodeStore.Cassandra (interpretActivationCodeStoreToCassandra)
import Wire.AppStore
import Wire.AppStore.Postgres
import Wire.AppSubsystem
import Wire.AppSubsystem.Interpreter
import Wire.AuthenticationSubsystem
import Wire.AuthenticationSubsystem.Config
import Wire.AuthenticationSubsystem.Interpreter
import Wire.BackendNotificationQueueAccess (BackendNotificationQueueAccess)
import Wire.BackendNotificationQueueAccess.RabbitMq (interpretBackendNotificationQueueAccess)
import Wire.BackendNotificationQueueAccess.RabbitMq qualified as BackendNotificationQueueAccess
import Wire.BackgroundJobsPublisher (BackgroundJobPublisher)
import Wire.BackgroundJobsPublisher.RabbitMQ (interpretBackgroundJobPublisherRabbitMQ)
import Wire.BlockListStore
import Wire.BlockListStore.Cassandra
import Wire.BlockListStore.DualWrite
import Wire.BlockListStore.Postgres
import Wire.BudgetStore
import Wire.BudgetStore.Cassandra
import Wire.BudgetStore.DualWrite (interpretBudgetStoreToCassandraAndPostgres)
import Wire.BudgetStore.Postgres (interpretBudgetStoreToPostgres)
import Wire.ClientStore (ClientStore)
import Wire.ClientStore.Cassandra
import Wire.ClientStore.DynamoDB (OptimisticLockEnv (..))
import Wire.ClientStore.Postgres (interpretClientStoreToPostgres)
import Wire.ClientSubsystem
import Wire.ClientSubsystem.Error (clientErrorToHttpError)
import Wire.ClientSubsystem.Interpreter
import Wire.ConnectionStore (ConnectionStore)
import Wire.ConnectionStore.Cassandra (connectionStoreToCassandra)
import Wire.ConnectionStore.DualWrite (interpretConnectionStoreToCassandraAndPostgres)
import Wire.ConnectionStore.Postgres (interpretConnectionStoreToPostgres)
import Wire.DeleteQueue
import Wire.DomainRegistrationStore
import Wire.DomainRegistrationStore.Cassandra
import Wire.DomainRegistrationStore.DualWrite
import Wire.DomainRegistrationStore.Postgres (interpretDomainRegistrationStoreToPostgres)
import Wire.DomainVerificationChallengeStore
import Wire.DomainVerificationChallengeStore.Cassandra
import Wire.DomainVerificationChallengeStore.DualWrite (interpretDomainVerificationChallengeStoreToCassandraAndPostgres)
import Wire.DomainVerificationChallengeStore.Postgres (interpretDomainVerificationChallengeStoreToPostgres)
import Wire.EmailSending
import Wire.EmailSending.SES
import Wire.EmailSending.SMTP
import Wire.EmailSubsystem
import Wire.EmailSubsystem.Interpreter
import Wire.EnterpriseLoginSubsystem
import Wire.EnterpriseLoginSubsystem.Error (EnterpriseLoginSubsystemError, enterpriseLoginSubsystemErrorToHttpError)
import Wire.EnterpriseLoginSubsystem.Interpreter
import Wire.EnterpriseLoginSubsystem.Null
import Wire.Error
import Wire.Events
import Wire.FederationAPIAccess qualified
import Wire.FederationAPIAccess.Interpreter (FederationAPIAccessConfig (..), interpretFederationAPIAccess)
import Wire.FederationConfigStore (FederationConfigStore)
import Wire.FederationConfigStore.Cassandra (interpretFederationConfigStoreCassandra)
import Wire.FederationConfigStore.Postgres (interpretFederationDomainConfigStorePostgres)
import Wire.FederationConfigSubsystem (FederationConfigSubsystem)
import Wire.FederationConfigSubsystem.Interpreter (interpretFederationConfigSubsystem, remotesMapFromCfgFile)
import Wire.GalleyAPIAccess (GalleyAPIAccess)
import Wire.GalleyAPIAccess.Rpc
import Wire.GundeckAPIAccess
import Wire.HashPassword
import Wire.HashPassword.Interpreter
import Wire.IndexedUserStore
import Wire.IndexedUserStore qualified as IndexedUserStore
import Wire.IndexedUserStore.ElasticSearch
import Wire.InvitationStore (InvitationStore)
import Wire.InvitationStore.Postgres (interpretInvitationStore)
import Wire.JwtTools
import Wire.MigrationLock
import Wire.MlsKeyPackageStore (MlsKeyPackageStore)
import Wire.MlsKeyPackageStore.Cassandra (interpretMlsKeyPackageStoreToCassandra)
import Wire.MlsKeyPackageStore.Postgres (interpretMlsKeyPackageStoreToPostgres)
import Wire.MlsKeyPackageSubsystem (MlsKeyPackageSubsystem)
import Wire.MlsKeyPackageSubsystem.Interpreter (interpretMlsKeyPackageSubsystem)
import Wire.NonceStore
import Wire.NonceStore.Cassandra
import Wire.NonceStore.DualWrite
import Wire.NonceStore.Postgres
import Wire.NotificationSubsystem
import Wire.NotificationSubsystem.Interpreter (defaultNotificationSubsystemConfig, runNotificationSubsystemGundeck)
import Wire.OAuthAuthCodeStore (OAuthAuthCodeStore)
import Wire.OAuthAuthCodeStore.Cassandra (oauthAuthCodeStoreToCassandra)
import Wire.OAuthAuthCodeStore.Postgres (interpretOAuthAuthCodeStoreToPostgres)
import Wire.ParseException
import Wire.PasswordResetCodeStore (PasswordResetCodeStore)
import Wire.PasswordResetCodeStore.Cassandra (interpretClientToIO, passwordResetCodeStoreToCassandra)
import Wire.PasswordResetCodeStore.DualWrite (interpretPasswordResetCodeStoreToCassandraAndPostgres)
import Wire.PasswordResetCodeStore.Postgres (interpretPasswordResetCodeStoreToPostgres)
import Wire.PasswordStore (PasswordStore)
import Wire.PasswordStore.Cassandra (interpretPasswordStore)
import Wire.PostgresMigrationOpts
import Wire.PropertyStore
import Wire.PropertyStore.Cassandra
import Wire.PropertyStore.Postgres (interpretPropertyStoreToPostgres)
import Wire.PropertySubsystem
import Wire.PropertySubsystem.Interpreter
import Wire.RateLimit
import Wire.RateLimit.Interpreter
import Wire.Rpc
import Wire.SAMLEmailSubsystem
import Wire.SAMLEmailSubsystem.Interpreter
import Wire.SFT (SFT, interpretSFT)
import Wire.Sem.Concurrency
import Wire.Sem.Concurrency.IO
import Wire.Sem.Delay
import Wire.Sem.Jwk
import Wire.Sem.Logger.TinyLog (loggerToTinyLogReqId)
import Wire.Sem.Metrics
import Wire.Sem.Metrics.IO (runMetricsToIO)
import Wire.Sem.Now (Now)
import Wire.Sem.Now.IO (nowToIOAction)
import Wire.Sem.Paging.Cassandra (InternalPaging)
import Wire.Sem.Random
import Wire.Sem.Random.IO
import Wire.SessionStore
import Wire.SessionStore.Cassandra (interpretSessionStoreCassandra)
import Wire.SessionStore.Postgres (interpretSessionStoreToPostgres)
import Wire.SparAPIAccess (SparAPIAccess)
import Wire.SparAPIAccess.Rpc
import Wire.TeamCollaboratorsStore
import Wire.TeamCollaboratorsStore.Postgres
import Wire.TeamCollaboratorsSubsystem
import Wire.TeamCollaboratorsSubsystem.Interpreter
import Wire.TeamInvitationSubsystem
import Wire.TeamInvitationSubsystem.Error
import Wire.TeamInvitationSubsystem.Interpreter
import Wire.TeamSubsystem
import Wire.TeamSubsystem.GalleyAPI
import Wire.UserGroupStore
import Wire.UserGroupStore.Postgres (interpretUserGroupStoreToPostgres)
import Wire.UserGroupSubsystem
import Wire.UserGroupSubsystem.Interpreter
import Wire.UserKeyStore
import Wire.UserKeyStore.Cassandra
import Wire.UserKeyStore.Postgres (interpretUserKeyStoreToPostgres)
import Wire.UserPendingActivationStore (UserPendingActivation (..), UserPendingActivationStore)
import Wire.UserPendingActivationStore qualified as PendingActivation
import Wire.UserPendingActivationStore.Cassandra (userPendingActivationStoreToCassandra)
import Wire.UserSearchStore
import Wire.UserSearchStore.ElasticSearch (interpretUserSearchStoreElasticSearch)
import Wire.UserSearchStore.Postgres (interpretUserSearchStorePostgres, setTeamSearchVisibilityInboundPostgres)
import Wire.UserStore
import Wire.UserStore.Cassandra
import Wire.UserStore.Postgres (interpretUserStorePostgres)
import Wire.UserSubsystem
import Wire.UserSubsystem.Error
import Wire.UserSubsystem.Interpreter
import Wire.VerificationCodeStore
import Wire.VerificationCodeStore.Cassandra
import Wire.VerificationCodeSubsystem
import Wire.VerificationCodeSubsystem.Interpreter

type BrigCanonicalEffects = NonRecursiveEffects1 `Append` RecursiveEffects `Append` NonRecursiveEffects2

type NonRecursiveEffects1 =
  '[ TeamInvitationSubsystem,
     EnterpriseLoginSubsystem,
     UserGroupSubsystem
   ]

type RecursiveEffects =
  '[ AuthenticationSubsystem,
     UserSubsystem,
     AppSubsystem,
     ClientSubsystem
   ]

type NonRecursiveEffects2 =
  '[ TeamCollaboratorsSubsystem
   ]
    `Append` BrigLowerLevelEffects

-- | These effects have interpreters which don't depend on each other
type BrigLowerLevelEffects =
  '[ SAMLEmailSubsystem,
     TeamSubsystem,
     TeamCollaboratorsStore,
     AppStore,
     EmailSubsystem,
     VerificationCodeSubsystem,
     PropertySubsystem,
     DeleteQueue,
     Wire.Events.Events,
     NotificationSubsystem,
     BackendNotificationQueueAccess,
     BackgroundJobPublisher,
     RateLimit,
     UserKeyStore,
     MlsKeyPackageSubsystem,
     MlsKeyPackageStore,
     UserStore,
     UserGroupStore,
     UserSearchStore,
     DomainRegistrationStore,
     DomainVerificationChallengeStore,
     NonceStore,
     BlockListStore,
     FederationConfigSubsystem,
     FederationConfigStore,
     Error AppSubsystemError,
     Error TeamCollaboratorsError,
     ClientStore,
     Error UsageError,
     Error EnterpriseLoginSubsystemError,
     Error MigrationLockError,
     Error UserSubsystemError,
     Error UserGroupSubsystemError,
     Error TeamInvitationSubsystemError,
     Error AuthenticationSubsystemError,
     Error Wire.API.Federation.Error.FederationError,
     Error VerificationCodeSubsystemError,
     Error PropertySubsystemError,
     Error RateLimitExceeded,
     ErrorS 'TeamMemberNotFound,
     ErrorS 'TeamNotFound,
     Error Wai.Error,
     Wire.FederationAPIAccess.FederationAPIAccess Wire.API.Federation.Client.FederatorClient,
     CryptoSign,
     HashPassword,
     IndexedUserStore,
     SessionStore,
     PasswordStore,
     VerificationCodeStore,
     ActivationCodeStore,
     InvitationStore,
     PropertyStore,
     SFT,
     ConnectionStore InternalPaging,
     Input Cas.ClientState,
     Input HasqlPoolExt.Pool,
     Input AppSubsystemConfig,
     Input UserSubsystemConfig,
     Input VerificationCodeThrottleTTL,
     Input (Local ()),
     Input (AuthenticationSubsystemConfig),
     Input InvitationUrlTemplates,
     Input ClientSubsystemConfig,
     GundeckAPIAccess,
     Jwk,
     JwtTools,
     BudgetStore,
     UserPendingActivationStore InternalPaging,
     Now,
     Delay,
     Random,
     PasswordResetCodeStore,
     OAuthAuthCodeStore,
     GalleyAPIAccess,
     SparAPIAccess,
     EmailSending,
     Error EmailSendingAWSError,
     Rpc,
     Metrics,
     Embed Cas.Client,
     Error ClientError,
     Error ParseException,
     Error ErrorCall,
     Error SomeException,
     Error HttpError,
     TinyLog,
     Embed HttpClientIO,
     Embed IO,
     Race,
     Async,
     Resource,
     Concurrency 'Unsafe,
     Final IO
   ]

-- These interpreters depend on each other, we use let recursion to solve that.
--
-- This terminates if and only if we do not create an action sequence at
-- runtime such that interpretation of actions results in a call cycle.
--
-- Cloned from "Wire.MiniBackend".
runRecursiveEffects ::
  (Members NonRecursiveEffects2 r) =>
  Sem (RecursiveEffects `Append` r) a ->
  Sem r a
runRecursiveEffects = runClient . runApp . runUser . runAuth
  where
    runAuth :: forall r. (Members NonRecursiveEffects2 r) => InterpreterFor AuthenticationSubsystem r
    runAuth = interpretAuthenticationSubsystem runUser

    runUser :: forall r. (Members NonRecursiveEffects2 r) => InterpreterFor UserSubsystem r
    runUser = runUserSubsystem runAuth runApp runClient

    runApp :: forall r. (Members NonRecursiveEffects2 r) => InterpreterFor AppSubsystem r
    runApp = runAppSubsystem runUser runAuth

    runClient :: forall r. (Members NonRecursiveEffects2 r) => InterpreterFor ClientSubsystem r
    runClient = runClientSubsystem runAuth runUser

runBrigToIO :: App.Env -> AppT BrigCanonicalEffects a -> IO a
runBrigToIO e (AppT ma) = do
  let blockedDomains =
        e
          ^. ( App.settingsLens
                 . Opt.customerExtensionsLens
                 . _Just
                 . to
                   ( coerce {- safely drop newtype wrapper -}
                       Opt.domainsBlockedForRegistration
                   )
             )
      userSubsystemConfig =
        UserSubsystemConfig
          { emailVisibilityConfig = e.settings.emailVisibility,
            defaultLocale = Opt.defaultUserLocale e.settings,
            searchSameTeamOnly = fromMaybe False e.settings.searchSameTeamOnly,
            maxTeamSize = e.settings.maxTeamSize,
            activationCodeTimeout = e.settings.activationTimeout,
            blockedDomains = blockedDomains,
            mlsEnabled = fromMaybe False e.settings.enableMLS
          }
      appSubsystemConfig = AppSubsystemConfig {defaultLocale = userSubsystemConfig.defaultLocale}
      teamInvitationSubsystemConfig =
        TeamInvitationSubsystemConfig
          { maxTeamSize = e.settings.maxTeamSize,
            teamInvitationTimeout = e.settings.teamInvitationTimeout,
            blockedDomains = blockedDomains
          }
      federationApiAccessConfig =
        FederationAPIAccessConfig
          { ownDomain = e.settings.federationDomain,
            federatorEndpoint = e.federator,
            http2Manager = e.http2Manager,
            requestId = e.requestId,
            localVersions = Federation.supportedVersions Set.\\ e.disabledFederationVersions
          }
      propertySubsystemConfig =
        PropertySubsystemConfig
          { maxKeyLength = fromMaybe Opt.defMaxKeyLen e.settings.propertyMaxKeyLen,
            maxValueLength = fromMaybe Opt.defMaxValueLen e.settings.propertyMaxValueLen,
            maxProperties = 16
          }
      localUnit = toLocalUnsafe e.settings.federationDomain ()
      authenticationSubsystemConfig =
        AuthenticationSubsystemConfig
          { zauthEnv = e.zauthEnv,
            allowlistEmailDomains = e.settings.allowlistEmailDomains,
            local = localUnit,
            userCookieRenewAge = e.settings.userCookieRenewAge,
            userCookieLimit = e.settings.userCookieLimit,
            userCookieThrottle = e.settings.userCookieThrottle
          }
      mainESEnv = e.indexEnv ^. to idxElastic
      indexedUserStoreConfig =
        IndexedUserStoreConfig
          { conn =
              ESConn
                { env = mainESEnv,
                  indexName = e.indexEnv ^. to idxName
                },
            additionalConn =
              (e.indexEnv ^. to idxAdditionalName) <&> \additionalIndexName ->
                ESConn
                  { env = e.indexEnv ^. to idxAdditionalElastic . to (fromMaybe mainESEnv),
                    indexName = additionalIndexName
                  }
          }
      clientStoreCassandraEnv =
        ClientStoreCassandraEnv
          { prekeyLocking =
              maybe
                ( Right $
                    OptimisticLockEnv
                      { awsEnv = e.awsEnv ^. amazonkaEnv,
                        prekeyTable = e.awsEnv ^. Brig.AWS.prekeyTable
                      }
                )
                Left
                e.randomPrekeyLocalLock,
            casClient = e.casClient
          }
      clientSubsystemConfig =
        ClientSubsystemConfig
          { userMaxPermClients = fromMaybe Opt.defUserMaxPermClients e.settings.userMaxPermClients,
            consumableNotificationsEnabled = e.settings.consumableNotifications
          }
      backendNotificationQueueEnv =
        BackendNotificationQueueAccess.Env
          { channelMVar = e.rabbitmqChannel,
            logger = e.appLogger,
            local = localUnit,
            requestId = e.requestId
          }
      domainRegistrationStore = case e.postgresMigration.domainRegistration of
        CassandraStorage -> interpretDomainRegistrationStoreToCassandra e.casClient
        PostgresqlStorage -> interpretDomainRegistrationStoreToPostgres
        MigrationToPostgresql -> interpretDomainRegistrationStoreToCassandraAndPostgres e.casClient

      blockListStore = case e.postgresMigration.blockList of
        CassandraStorage -> interpretBlockListStoreToCassandra e.casClient
        PostgresqlStorage -> interpretBlockListStoreToPostgres
        MigrationToPostgresql -> interpretBlockListStoreToCassandraAndPostgres e.casClient

      nonceStore = case e.postgresMigration.nonce of
        CassandraStorage -> interpretNonceStoreToCassandra e.casClient
        PostgresqlStorage -> interpretNonceStoreToPostgres
        MigrationToPostgresql -> interpretNonceStoreToCassandraAndPostgres e.casClient
      -- Clients have no dual-write interpreter; 'MigrationToPostgresql' is
      -- rejected at startup in 'Brig.App.newEnv'.
      clientStore = case e.postgresMigration.clients of
        CassandraStorage -> interpretClientStoreCassandra clientStoreCassandraEnv
        PostgresqlStorage -> interpretClientStoreToPostgres
        MigrationToPostgresql ->
          error "brig.yaml: postgresMigration.clients: 'migration-to-postgresql' should have been rejected at startup (Brig.App.newEnv)"

      -- SessionStore sits before the global runInputConst e.hasqlPool /
      -- mapError postgresUsageErrorToHttpError providers, so the Postgres-backed
      -- branches supply Input Pool and Error UsageError locally (raiseUnder2 +
      -- runInputConst + mapError); UsageError is mapped to HttpError (handled
      -- by rethrowHttpErrorIO further up).
      sessionStoreInterpreter = case e.postgresMigration.sessions of
        CassandraStorage -> interpretSessionStoreCassandra e.casClient
        -- Sessions have no dual-write; this setting keeps using Cassandra.
        MigrationToPostgresql -> interpretSessionStoreCassandra e.casClient
        PostgresqlStorage ->
          runInputConst e.hasqlPool
            . mapError postgresUsageErrorToHttpError
            . interpretSessionStoreToPostgres
            . raiseUnder2

      -- Like PasswordResetCodeStore below, the Postgres-backed property store
      -- branches supply Input Pool and Error UsageError locally (raiseUnder2 +
      -- runInputConst + mapError) so they are self-contained at this stack slot.
      propertyStoreInterpreter = case e.postgresMigration.properties of
        CassandraStorage -> interpretPropertyStoreCassandra e.casClient
        MigrationToPostgresql ->
          error "postgresMigration.properties: 'migration-to-postgresql' should have been rejected at startup (Brig.Options.validatePropertiesStorage)"
        PostgresqlStorage ->
          runInputConst e.hasqlPool
            . mapError postgresUsageErrorToHttpError
            . interpretPropertyStoreToPostgres
            . raiseUnder2

      domainVerificationChallengeStore = case e.postgresMigration.domainRegistration of
        CassandraStorage -> interpretDomainVerificationChallengeStoreToCassandra e.settings.challengeTTL
        PostgresqlStorage -> interpretDomainVerificationChallengeStoreToPostgres e.settings.challengeTTL
        MigrationToPostgresql -> interpretDomainVerificationChallengeStoreToCassandraAndPostgres e.settings.challengeTTL

      userStoreInterpreter =
        case e.postgresMigration.user of
          CassandraStorage -> interpretUserStoreCassandra e.casClient
          PostgresqlStorage -> interpretUserStorePostgres
          MigrationToPostgresql -> interpretUserStoreToCassandraAndPostgres e.casClient

      -- OAuthAuthCodeStore is peeled at the same slot as PasswordResetCodeStore:
      -- it precedes the global runInputConst e.hasqlPool / mapError
      -- postgresUsageErrorToHttpError providers, so the Postgres-backed branch
      -- supplies Input Pool and Error UsageError locally.
      --
      -- Authorization codes live for minutes, so their data is not migrated:
      -- 'MigrationToPostgresql' behaves exactly like 'PostgresqlStorage'.
      oauthAuthCodeStoreInterpreter =
        case e.postgresMigration.oauthAuthCode of
          CassandraStorage -> oauthAuthCodeStoreToCassandra @Cas.Client
          _postgresqlOrMigration ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretOAuthAuthCodeStoreToPostgres
              . raiseUnder2

      mlsKeyPackageStore = case e.postgresMigration.mlsKeyPackages of
        CassandraStorage -> interpretMlsKeyPackageStoreToCassandra e.casClient
        MigrationToPostgresql ->
          error "brig.yaml: postgresMigration.mlsKeyPackages: 'migration-to-postgresql' should have been rejected at startup (Brig.App.newEnv)"
        PostgresqlStorage -> interpretMlsKeyPackageStoreToPostgres

      -- PasswordResetCodeStore must be peeled at this slot in the stack (between
      -- interpretGalleyAPIAccessToRpc and randomToIO), which precedes the global
      -- runInputConst e.hasqlPool / mapError postgresUsageErrorToHttpError providers.
      -- The Postgres-backed branches therefore supply Input Pool and Error UsageError
      -- locally (raiseUnder2 + runInputConst + mapError) so they stay self-contained;
      -- UsageError is mapped to HttpError (handled by rethrowHttpErrorIO further up).
      passwordResetCodeStoreInterpreter =
        case e.postgresMigration.passwordReset of
          CassandraStorage -> passwordResetCodeStoreToCassandra @Cas.Client
          PostgresqlStorage ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretPasswordResetCodeStoreToPostgres
              . raiseUnder2
          MigrationToPostgresql ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretPasswordResetCodeStoreToCassandraAndPostgres @Cas.Client
              . raiseUnder2

      budgetStoreInterpreter =
        case e.postgresMigration.budget of
          CassandraStorage -> budgetStoreToCassandra @Cas.Client
          PostgresqlStorage ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretBudgetStoreToPostgres
              . raiseUnder2
          MigrationToPostgresql ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretBudgetStoreToCassandraAndPostgres @Cas.Client
              . raiseUnder2

      -- Same slot consideration as passwordResetCodeStore above: the
      -- Postgres-backed branches supply Input Pool and Error UsageError
      -- locally (raiseUnder2 + runInputConst + mapError).
      connectionsStoreInterpreter =
        case e.postgresMigration.connections of
          CassandraStorage -> connectionStoreToCassandra
          PostgresqlStorage ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretConnectionStoreToPostgres
              . raiseUnder2
          MigrationToPostgresql ->
            runInputConst e.hasqlPool
              . mapError postgresUsageErrorToHttpError
              . interpretConnectionStoreToCassandraAndPostgres
              . raiseUnder2

      federationDomainConfigStoreInterpreter =
        case e.postgresMigration.federationDomainConfig of
          CassandraStorage -> interpretFederationConfigStoreCassandra e.casClient
          PostgresqlStorage -> interpretFederationDomainConfigStorePostgres
          -- FUTUREWORK: implement dual write
          MigrationToPostgresql -> error "brig.yaml: postgresMigration.federationDomainConfig: 'migration-to-postgresql' should have been rejected at startup"

      userKeyStoreInterpreter =
        case e.postgresMigration.userKey of
          CassandraStorage -> interpretUserKeyStoreCassandra e.casClient
          PostgresqlStorage -> interpretUserKeyStoreToPostgres
          MigrationToPostgresql -> error "brig.yaml: postgresMigration.userKey: 'migration-to-postgresql' should have been rejected at startup"

  ( either throwM pure
      <=< ( runFinal
              . unsafelyPerformConcurrency
              . resourceToIOFinal
              . asyncToIOFinal
              . interpretRace
              . embedToFinal
              . runEmbedded (runHttpClientIO e)
              . loggerToTinyLogReqId e.requestId e.appLogger
              . rethrowHttpErrorIO
              . runError @SomeException
              . mapError @ErrorCall SomeException
              . mapError @ParseException SomeException
              . mapError clientErrorToHttpError
              . interpretClientToIO e.casClient
              . runMetricsToIO
              . runRpcWithHttp e.httpManager e.requestId
              . mapError emailSendingErrorToHttpError
              . emailSendingInterpreter e
              . interpretSparAPIAccessToRpc e.sparEndpoint
              . interpretGalleyAPIAccessToRpc e.disabledVersions e.galleyEndpoint
              . oauthAuthCodeStoreInterpreter
              . passwordResetCodeStoreInterpreter
              . randomToIO
              . runDelay
              . nowToIOAction e.currentTime
              . userPendingActivationStoreToCassandra
              . budgetStoreInterpreter
              . interpretJwtTools
              . interpretJwk
              . runGundeckAPIAccess e.gundeckEndpoint
              . runInputConst clientSubsystemConfig
              . runInputConst (invitationUrlTemplates e)
              . runInputConst authenticationSubsystemConfig
              . runInputConst localUnit
              . runInputConst (fromIntegral $ Opt.twoFACodeGenerationDelaySecs e.settings)
              . runInputConst userSubsystemConfig
              . runInputConst appSubsystemConfig
              . runInputConst e.hasqlPool
              . runInputConst e.casClient
              . connectionsStoreInterpreter
              . interpretSFT e.httpManager
              . propertyStoreInterpreter
              . (mapError postgresUsageErrorToHttpError . interpretInvitationStore e.casClient . raiseUnder)
              . interpretActivationCodeStoreToCassandra e.casClient
              . interpretVerificationCodeStoreCassandra e.casClient
              . interpretPasswordStore e.casClient
              . sessionStoreInterpreter
              . ( case e.searchBackend of
                    SearchBackendElasticSearch -> interpretIndexedUserStoreES indexedUserStoreConfig
                    SearchBackendPostgres -> interpretIndexedUserStoreNoop
                )
              . runHashPassword e.settings.passwordHashingOptions
              . runCryptoSign
              . interpretFederationAPIAccess federationApiAccessConfig
              . mapError StdError -- Wai.Error
              . mapError (const $ errorToWai @'TeamNotFound) -- ErrorS 'TeamNotFound
              . mapError (const $ errorToWai @'TeamMemberNotFound) -- ErrorS 'TeamMemberNotFound
              . mapError rateLimitExceededToHttpError
              . mapError propertySubsystemErrorToHttpError
              . mapError verificationCodeSubsystemErrorToHttpError
              . mapError (StdError . federationErrorToWai)
              . mapError authenticationSubsystemErrorToHttpError
              . mapError teamInvitationErrorToHttpError
              . mapError userGroupSubsystemErrorToHttpError
              . mapError userSubsystemErrorToHttpError
              . mapError migrationLockErrorToHttpError
              . mapError enterpriseLoginSubsystemErrorToHttpError
              . mapError postgresUsageErrorToHttpError
              . clientStore
              . mapError teamCollaboratorsSubsystemErrorToHttpError
              . mapError appSubsystemErrorToHttpError
              . federationDomainConfigStoreInterpreter
              . interpretFederationConfigSubsystem e.settings.federationStrategy (foldMap (remotesMapFromCfgFile . fmap (.federationDomainConfig)) e.settings.federationDomainConfigs)
              . blockListStore
              . nonceStore
              . domainVerificationChallengeStore
              . domainRegistrationStore
              . ( case e.searchBackend of
                    SearchBackendElasticSearch -> interpretUserSearchStoreElasticSearch setTeamSearchVisibilityInboundPostgres
                    -- Misconfigurations (postgres search with the user
                    -- store still on Cassandra) are rejected at startup in
                    -- 'Brig.App.newEnv'.
                    SearchBackendPostgres -> interpretUserSearchStorePostgres
                )
              . interpretUserGroupStoreToPostgres
              . userStoreInterpreter
              . mlsKeyPackageStore
              . interpretMlsKeyPackageSubsystem e.settings.keyPackageMaximumLifetime e.keyPackageLocalLock
              . userKeyStoreInterpreter
              . interpretRateLimit e.rateLimitEnv
              . interpretBackgroundJobPublisherRabbitMQ e.requestId e.amqpJobsPublisherChannel
              . interpretBackendNotificationQueueAccess (Just backendNotificationQueueEnv)
              . runNotificationSubsystemGundeck (defaultNotificationSubsystemConfig e.requestId)
              . runEvents
              . runDeleteQueue e.internalEvents
              . interpretPropertySubsystem propertySubsystemConfig
              . interpretVerificationCodeSubsystem
              . emailSubsystemInterpreter e.emailTemplates e.templateBrandingAsMap e.meetingReplyTo
              . interpretAppStoreToPostgres
              . interpretTeamCollaboratorsStoreToPostgres
              . interpretTeamSubsystemToGalleyAPI
              . samlEmailSubsystemInterpreter
              . interpretTeamCollaboratorsSubsystem
              . runRecursiveEffects
              . interpretUserGroupSubsystem
              . maybe
                runEnterpriseLoginSubsystemNoConfig
                runEnterpriseLoginSubsystemWithConfig
                (mkEnterpriseLoginSubsystemConfig e)
              . runTeamInvitationSubsystem
                teamInvitationSubsystemConfig
                ( \uid expiresAt createAccount -> do
                    -- Register expiry first so GC can find an account even if creation is interrupted.
                    PendingActivation.add @InternalPaging (UserPendingActivation uid expiresAt)
                    created <- createAccount
                    unless created $ PendingActivation.remove @InternalPaging uid
                    pure created
                )
          )
    )
    $ runReaderT ma e

mkEnterpriseLoginSubsystemEmailConfig :: Env -> Maybe EnterpriseLoginSubsystemEmailConfig
mkEnterpriseLoginSubsystemEmailConfig env = do
  recipient <- env.settings.auditLogEmailRecipient
  let sender = env.emailSender
  pure
    EnterpriseLoginSubsystemEmailConfig
      { auditEmailSender = sender,
        auditEmailRecipient = recipient
      }

mkEnterpriseLoginSubsystemConfig :: Env -> Maybe EnterpriseLoginSubsystemConfig
mkEnterpriseLoginSubsystemConfig env = do
  endpoint <- env.wireServerEnterpriseEndpoint
  pure
    EnterpriseLoginSubsystemConfig
      { emailConfig = mkEnterpriseLoginSubsystemEmailConfig env,
        wireServerEnterpriseEndpoint = endpoint
      }

rethrowHttpErrorIO :: (Member (Final IO) r) => InterpreterFor (Error HttpError) r
rethrowHttpErrorIO act = do
  eithError <- errorToIOFinal act
  case eithError of
    Left err -> embedToFinal $ throwM $ err
    Right a -> pure a

emailSendingInterpreter ::
  ( Member (Embed IO) r,
    Member (Error EmailSendingAWSError) r,
    Member TinyLog r
  ) =>
  Env -> InterpreterFor EmailSending r
emailSendingInterpreter e = do
  case e.smtpEnv of
    Just smtp -> emailViaSMTPInterpreter e.appLogger smtp
    Nothing -> emailViaSESInterpreter (e.awsEnv ^. amazonkaEnv)

-- | Disables the ElasticSearch index when brig serves user search from
-- Postgres ('SearchBackendPostgres'): no writes go to the index any more, so
-- ElasticSearch can be decommissioned.
interpretIndexedUserStoreNoop :: InterpreterFor IndexedUserStore r
interpretIndexedUserStoreNoop = interpret \case
  IndexedUserStore.Upsert {} -> pure ()
  IndexedUserStore.BulkUpsert {} -> pure ()
  IndexedUserStore.UpdateTeamSearchVisibilityInbound {} -> pure ()
  IndexedUserStore.DoesIndexExist -> pure False
  IndexedUserStore.SearchUsers {} -> error "IndexedUserStore: disabled when searchBackend=postgres"
  IndexedUserStore.PaginateTeamMembers {} -> error "IndexedUserStore: disabled when searchBackend=postgres"
  IndexedUserStore.GetTeamSize {} -> error "IndexedUserStore: disabled when searchBackend=postgres"
