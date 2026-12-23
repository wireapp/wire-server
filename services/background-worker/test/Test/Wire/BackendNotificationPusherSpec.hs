{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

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

module Test.Wire.BackendNotificationPusherSpec where

import Control.Exception
import Control.Monad.Trans.Except
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Default
import Data.Domain
import Data.Id
import Data.List.NonEmpty qualified as NE
import Data.Misc
import Data.Range
import Data.Secret (secretText)
import Data.Sequence qualified as Seq
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Federator.MockServer
import Imports
import Network.AMQP qualified as Q
import Network.HTTP.Client (defaultManagerSettings, newManager, responseTimeoutNone)
import Network.HTTP.Media
import Network.HTTP.Types
import Network.RabbitMqAdmin
import Network.Wai qualified as Wai
import Network.Wai.Internal qualified as Wai
import Network.Wai.Utilities qualified as Wai
import Prometheus
import Servant hiding (respond)
import Servant.Client
import Servant.Client.Core
import Servant.Client.Internal.HttpClient (mkFailureResponse)
import Servant.Server.Generic
import Servant.Types.SourceT
import System.Logger.Class qualified as Logger
import System.Timeout qualified as Timeout
import Test.Hspec
import Test.QuickCheck
import Test.Wire.Util
import UnliftIO.Async
import Util.Options
import Wire.API.Conversation.Action
import Wire.API.Conversation.Config
import Wire.API.Federation.API
import Wire.API.Federation.API.Brig
import Wire.API.Federation.API.Common
import Wire.API.Federation.API.Galley
import Wire.API.Federation.BackendNotifications
import Wire.API.Federation.Version
import Wire.API.RawJson
import Wire.API.Team.FeatureFlags
import Wire.BackendNotificationPusher
import Wire.BackgroundWorker.Env
import Wire.BackgroundWorker.Options
import Wire.BackgroundWorker.Util
import Wire.PostgresMigrationOpts
import Wire.RateLimit.Interpreter (newRateLimitEnv)

spec :: Spec
spec = do
  describe "PayloadBundle" $ do
    it "should default to keeping a notification queued when decoding a bundle without a policy" $ do
      let bundle = testBundle KeepQueued (rangeFromVersion V1)
          oldBundle = Aeson.object ["notifications" .= bundle.notifications]
      Aeson.fromJSON @(PayloadBundle 'Brig) oldBundle `shouldBe` Aeson.Success bundle

    it "should use the safe keep-queued policy when combining bundles with different policies" $ do
      let keepQueuedBundle = testBundle KeepQueued (rangeFromVersion V1)
          dropBundle = testBundle DropIfUnsupported (rangeFromVersion V1)
      (keepQueuedBundle <> dropBundle).unsupportedVersionPolicy `shouldBe` KeepQueued

  describe "untilChannelClosed" $ do
    it "cancels an in-flight action and runs its cleanup on channel closure" $ do
      closed <- newEmptyTMVarIO
      started <- newEmptyMVar
      cleanedUp <- newEmptyMVar
      blocked <- newEmptyMVar @_ @()
      withAsync
        (untilChannelClosed closed $ (putMVar started () >> takeMVar blocked) `finally` putMVar cleanedUp ())
        $ \task -> do
          Timeout.timeout 1_000_000 (takeMVar started) `shouldReturn` Just ()
          atomically $ putTMVar closed ()
          Timeout.timeout 1_000_000 (wait task) `shouldReturn` Just ()
          tryTakeMVar cleanedUp `shouldReturn` Just ()

    it "interrupts a retry delay on channel closure" $ do
      closed <- newEmptyTMVarIO
      started <- newEmptyMVar
      withAsync
        (untilChannelClosed closed $ putMVar started () >> threadDelay 300_000_000)
        $ \task -> do
          Timeout.timeout 1_000_000 (takeMVar started) `shouldReturn` Just ()
          atomically $ putTMVar closed ()
          Timeout.timeout 1_000_000 (wait task) `shouldReturn` Just ()

    it "does not start deliveries on a closed channel" $ do
      closed <- newTMVarIO ()
      calls <- newIORef (0 :: Int)
      untilChannelClosed closed $ modifyIORef' calls (+ 1)
      readIORef calls `shouldReturn` 0

    it "keeps replacement-channel tasks alive when the old channel closes" $ do
      oldClosed <- newEmptyTMVarIO
      newClosed <- newEmptyTMVarIO
      started <- newEmptyMVar
      finish <- newEmptyMVar
      oldStarted <- newEmptyMVar
      oldBlocked <- newEmptyMVar
      withAsync (untilChannelClosed oldClosed $ putMVar oldStarted () >> takeMVar oldBlocked) $ \oldTask ->
        withAsync (untilChannelClosed newClosed $ putMVar started () >> takeMVar finish) $ \task -> do
          Timeout.timeout 1_000_000 (takeMVar started) `shouldReturn` Just ()
          Timeout.timeout 1_000_000 (takeMVar oldStarted) `shouldReturn` Just ()
          atomically $ putTMVar oldClosed ()
          Timeout.timeout 1_000_000 (wait oldTask) `shouldReturn` Just ()
          poll task >>= (`shouldSatisfy` isNothing)
          putMVar finish ()
          Timeout.timeout 1_000_000 (wait task) `shouldReturn` Just ()

  describe "pushNotification" $ do
    forM_
      [ Q.ConnectionClosedException Q.Abnormal "connection lost",
        Q.ChannelClosedException Q.Abnormal "channel lost"
      ]
      $ \closedException ->
        it ("does not resend a delivered notification after " <> show closedException) $ do
          attempts <- newIORef 0
          let envelope = ClosedEnvelope closedException attempts
              notification = (testBundle KeepQueued (rangeFromVersion V1)).notifications
              msg = Q.newMsg {Q.msgBody = Aeson.encode (NE.head notification)}
          runningFlag <- newMVar ()
          ((), requests) <- withTempMockFederator def . runTestAppT $ do
            task <- pushNotification runningFlag (Domain "target.example.com") (msg, envelope)
            liftIO $ flip finally (cancel task) $ do
              result <- Timeout.timeout 1_000_000 (waitCatch task)
              case result of
                Just (Left err) -> fromException err `shouldBe` Just closedException
                _ -> expectationFailure "Expected processing to terminate with the closed AMQP exception"
          readIORef attempts `shouldReturn` 1
          length requests `shouldBe` 1
          tryTakeMVar runningFlag `shouldReturn` Just ()

    it "should push notifications" $ do
      let origDomain = Domain "origin.example.com"
          targetDomain = Domain "target.example.com"
      -- Just using 'arbitrary' could generate a very big list, making tests very
      -- slow. Make me wonder if notification pusher should even try to parse the
      -- actual content, seems like wasted compute power.
      notifContent <- generate $ UserDeletedConnectionsNotification <$> arbitrary <*> (unsafeRange . (: []) <$> arbitrary)
      let notif =
            BackendNotification
              { targetComponent = Brig,
                ownDomain = origDomain,
                path = "/on-user-deleted-connections",
                body = RawJson $ Aeson.encode notifContent,
                bodyVersions = Nothing,
                requestId = Just $ RequestId defRequestId
              }
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode notif,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def . runTestAppT $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      fedReqs
        `shouldBe` [ FederatedRequest
                       { frTargetDomain = targetDomain,
                         frOriginDomain = origDomain,
                         frComponent = Brig,
                         frRPC = "on-user-deleted-connections",
                         frBody = Aeson.encode notifContent
                       }
                   ]
      getVectorWith env.backendNotificationMetrics.pushedCounter getCounter
        `shouldReturn` [(domainText targetDomain, 1)]

    it "bad request should not clog the queue" $ do
      let origDomain = Domain "origin.example.com"
          targetDomain = Domain "target.example.com"
          badRequest = Wai.mkError status400 "bad-request" "Aeson parsing error"
          fedError =
            ( Wai.mkError
                (mkStatus 533 "federation-remote-error")
                "federation-remote-error"
                "A remote federator failed with status code: 400"
            )
              { Wai.innerError = Just badRequest
              }

          mockRemote :: p -> IO MockResponse
          mockRemote _ = do
            pure $ MockResponse (mkStatus 533 "federation-remote-error") "application/json" (Aeson.encode fedError)

          notifContent = Aeson.object ["foo" .= ("bar" :: Text)]
          notif =
            BackendNotification
              { targetComponent = Brig,
                ownDomain = origDomain,
                path = "/on-user-deleted-connections",
                body = RawJson $ Aeson.encode notifContent,
                bodyVersions = Nothing,
                requestId = Just $ RequestId defRequestId
              }
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode notif,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, _) <- withTempMockFederator def {handler = mockRemote} . runTestAppT $ do
        notification <- pushNotification runningFlag targetDomain (msg, envelope)
        void . liftIO . try @SomeException $ wait notification
        ask

      readIORef envelope.acks `shouldReturn` 0
      readIORef envelope.rejections `shouldReturn` [False]

      getVectorWith env.backendNotificationMetrics.pushedCounter getCounter
        `shouldReturn` []

      getVectorWith env.backendNotificationMetrics.stuckQueuesGauge getGauge
        `shouldReturn` [(domainText targetDomain, 0)]

      getVectorWith env.backendNotificationMetrics.errorCounter getCounter
        `shouldReturn` [(domainText targetDomain, 1)]

    it "should push notification bundles" $ do
      let origDomain = Domain "origin.example.com"
          targetDomain = Domain "target.example.com"
      -- Just using 'arbitrary' could generate a very big list, making tests very
      -- slow. Make me wonder if notification pusher should even try to parse the
      -- actual content, seems like wasted compute power.
      notifContent <-
        generate $
          ClientRemovedRequest <$> arbitrary <*> arbitrary <*> arbitrary
      let bundle = toBundle @'OnClientRemovedTag (RequestId defRequestId) origDomain notifContent
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode bundle,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def . runTestAppT $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      fedReqs
        `shouldBe` [ FederatedRequest
                       { frTargetDomain = targetDomain,
                         frOriginDomain = origDomain,
                         frComponent = Galley,
                         frRPC = "on-client-removed",
                         frBody = Aeson.encode notifContent
                       }
                   ]
      getVectorWith env.backendNotificationMetrics.pushedCounter getCounter
        `shouldReturn` [(domainText targetDomain, 1)]

    it "should negotiate the best version" $ do
      let origDomain = Domain "origin.example.com"
          targetDomain = Domain "target.example.com"
      update <- generate $ do
        now <- arbitrary
        user <- arbitrary
        convId <- arbitrary
        pure
          ConversationUpdate
            { time = now,
              origUserId = user,
              convId = convId,
              alreadyPresentUsers = [],
              action = SomeConversationAction SConversationLeaveTag (),
              extraConversationData = Nothing
            }
      let update0 = conversationUpdateToV0 update
      let bundle =
            toBundle (RequestId defRequestId) origDomain update
              <> toBundle (RequestId defRequestId) origDomain update0
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode bundle,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def {versions = [0, 999999]} . runTestAppT $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      fedReqs
        `shouldBe` [ FederatedRequest
                       { frTargetDomain = targetDomain,
                         frOriginDomain = origDomain,
                         frComponent = Galley,
                         frRPC = "on-conversation-updated",
                         frBody = Aeson.encode update0
                       }
                   ]
      getVectorWith env.backendNotificationMetrics.pushedCounter getCounter
        `shouldReturn` [(domainText targetDomain, 1)]

    it "should leave an unsupported notification queued by default" $ do
      let targetDomain = Domain "target.example.com"
          bundle = testBundle KeepQueued (rangeFromVersion V1)
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode bundle,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def {versions = [0]} . runTestAppT $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 0
      readIORef envelope.rejections `shouldReturn` []
      fedReqs `shouldBe` []
      getVectorWith env.backendNotificationMetrics.droppedUnsupportedVersionCounter getCounter
        `shouldReturn` []
      getVectorWith env.backendNotificationMetrics.stuckQueuesGauge getGauge
        `shouldReturn` [(domainText targetDomain, 1)]

    it "should drop an unsupported notification when configured" $ do
      let targetDomain = Domain "target.example.com"
          bundle = testBundle DropIfUnsupported (rangeFromVersion V1)
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode bundle,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def {versions = [0]} . runTestAppT $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      fedReqs `shouldBe` []
      getVectorWith env.backendNotificationMetrics.droppedUnsupportedVersionCounter getCounter
        `shouldReturn` [(domainText targetDomain, 1)]
      getVectorWith env.backendNotificationMetrics.stuckQueuesGauge getGauge
        `shouldReturn` [(domainText targetDomain, 0)]

    it "should deliver a compatible notification with the drop policy" $ do
      let targetDomain = Domain "target.example.com"
          bundle = testBundle DropIfUnsupported (rangeFromVersion V1)
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode bundle,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def {versions = [1]} . runTestAppT $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      fedReqs
        `shouldBe` [ FederatedRequest
                       { frTargetDomain = targetDomain,
                         frOriginDomain = testOriginDomain,
                         frComponent = Brig,
                         frRPC = "unsupported-version-test",
                         frBody = Aeson.encode testNotificationBody
                       }
                   ]
      getVectorWith env.backendNotificationMetrics.droppedUnsupportedVersionCounter getCounter
        `shouldReturn` []

    it "should retry delivery failures instead of applying the drop policy" $ do
      isRemoteBrokenRef <- newIORef True
      fedCalls <- newIORef (0 :: Int)
      let mockRemote :: req -> IO MockResponse
          mockRemote _ = do
            isRemoteBroken <- readIORef isRemoteBrokenRef
            atomicModifyIORef fedCalls $ \c -> (c + 1, ())
            pure $
              if isRemoteBroken
                then MockResponse status200 "text/html" "<marquee>down for maintenance</marquee>"
                else MockResponse status200 "application/json" (Aeson.encode EmptyResponse)
          targetDomain = Domain "target.example.com"
          bundle = testBundle DropIfUnsupported (rangeFromVersion V1)
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode bundle,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      env <- testEnv
      pushThread <-
        async $ withTempMockFederator def {handler = mockRemote, versions = [1]} . runTestAppTWithEnv env $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)

      untilM $ (>= 2) <$> readIORef fedCalls
      readIORef envelope.acks `shouldReturn` 0
      getVectorWith env.backendNotificationMetrics.droppedUnsupportedVersionCounter getCounter
        `shouldReturn` []

      writeIORef isRemoteBrokenRef False
      void $ wait pushThread

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      getVectorWith env.backendNotificationMetrics.droppedUnsupportedVersionCounter getCounter
        `shouldReturn` []

    it "should reject invalid notifications" $ do
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = "unparseable notification",
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      (env, fedReqs) <-
        withTempMockFederator def . runTestAppT $ do
          wait =<< pushNotification runningFlag (Domain "target.example.com") (msg, envelope)
          ask

      readIORef envelope.acks `shouldReturn` 0
      readIORef envelope.rejections `shouldReturn` [False]
      fedReqs `shouldBe` []
      getVectorWith env.backendNotificationMetrics.pushedCounter getCounter
        `shouldReturn` []

    it "should retry failed deliveries" $ do
      isRemoteBrokenRef <- newIORef True
      fedCalls <- newIORef (0 :: Int)
      let mockRemote :: req -> IO MockResponse
          mockRemote _ = do
            isRemoteBroken <- readIORef isRemoteBrokenRef
            atomicModifyIORef fedCalls $ \c -> (c + 1, ())
            pure $
              if isRemoteBroken
                then MockResponse status200 "text/html" "<marquee>down for maintenance</marquee>"
                else MockResponse status200 "application/json" (Aeson.encode EmptyResponse)
          origDomain = Domain "origin.example.com"
          targetDomain = Domain "target.example.com"
      notifContent <- generate $ UserDeletedConnectionsNotification <$> arbitrary <*> (unsafeRange . (: []) <$> arbitrary)
      let notif =
            BackendNotification
              { targetComponent = Brig,
                ownDomain = origDomain,
                path = "/on-user-deleted-connections",
                body = RawJson $ Aeson.encode notifContent,
                bodyVersions = Nothing,
                requestId = Just $ RequestId defRequestId
              }
      envelope <- newMockEnvelope
      let msg =
            Q.newMsg
              { Q.msgBody = Aeson.encode notif,
                Q.msgContentType = Just "application/json"
              }
      runningFlag <- newMVar ()
      env <- testEnv
      pushThread <-
        async $ withTempMockFederator def {handler = mockRemote} . runTestAppTWithEnv env $ do
          wait =<< pushNotification runningFlag targetDomain (msg, envelope)

      -- Wait for two calls, so we can be sure that the metric about stuck
      -- queues has been updated
      untilM $ (>= 2) <$> readIORef fedCalls
      getVectorWith env.backendNotificationMetrics.stuckQueuesGauge getGauge
        `shouldReturn` [(domainText targetDomain, 1)]

      -- Unstuck the queue
      writeIORef isRemoteBrokenRef False
      (_, fedReqs) <- wait pushThread

      readIORef envelope.acks `shouldReturn` 1
      readIORef envelope.rejections `shouldReturn` []
      let expectedReq =
            FederatedRequest
              { frTargetDomain = targetDomain,
                frOriginDomain = origDomain,
                frComponent = Brig,
                frRPC = "on-user-deleted-connections",
                frBody = Aeson.encode notifContent
              }
      forM_ fedReqs (`shouldBe` expectedReq)
      length fedReqs `shouldSatisfy` (>= 3)
      getVectorWith env.backendNotificationMetrics.stuckQueuesGauge getGauge
        `shouldReturn` [(domainText targetDomain, 0)]

  describe "getRemoteDomains" $ do
    it "should parse remoteDomains from queues with name starting with 'backend-notifications.' and ignore the other queues" $ do
      mockAdmin <-
        newMockRabbitMqAdmin
          False
          [ "backend-notifications.foo.example",
            "backend-notifications.bar.example",
            "some-other-queue",
            "backend-notifications.baz.example",
            "backend-notifications.not-a-domain"
          ]
      logger <- Logger.new Logger.defSettings
      httpManager <- newManager defaultManagerSettings
      let cassandra = undefined
          cassandraGalley = undefined
          cassandraBrig = undefined
          federatorInternal = Endpoint "localhost" 8097
          http2Manager = undefined
          statuses = undefined
          rabbitmqAdminClient = Just $ mockRabbitMqAdminClient mockAdmin
          rabbitmqVHost = "test-vhost"
          defederationTimeout = responseTimeoutNone
          backendNotificationsConfig = BackendNotificationsConfig 1000 500000 1000
          backgroundJobsConfig =
            BackgroundJobsConfig
              { concurrency = toRange (Proxy @1),
                jobTimeout = Duration 100,
                maxAttempts = toRange (Proxy @3)
              }
          hasqlPool = undefined
          amqpJobsPublisherChannel = undefined
          amqpBackendNotificationsChannel = undefined
          federationDomain = Domain "local"
          federationVersions = supportedVersions
          postgresMigration =
            PostgresMigrationOpts
              { conversation = CassandraStorage,
                conversationCodes = CassandraStorage,
                teamFeatures = CassandraStorage,
                domainRegistration = CassandraStorage,
                user = CassandraStorage,
                blockList = CassandraStorage,
                passwordReset = CassandraStorage,
                customBackend = CassandraStorage,
                budget = CassandraStorage,
                nonce = CassandraStorage,
                connections = CassandraStorage,
                sessions = CassandraStorage,
                oauthAuthCode = CassandraStorage,
                properties = CassandraStorage,
                teamStore = CassandraStorage,
                notifications = CassandraStorage,
                clients = CassandraStorage,
                mlsKeyPackages = CassandraStorage,
                federationDomainConfig = PostgresqlStorage,
                userKey = CassandraStorage,
                scimExternalIds = CassandraStorage,
                scimUserMeta = CassandraStorage
              }
          gundeckEndpoint = undefined
          brigEndpoint = undefined
          sparEndpoint = undefined
          galleyEndpoint = undefined
          maxTeamSize = 1000
          maxFanoutSize = Nothing
          exposeInvitationURLsTeamAllowlist = Nothing
          intraListing = True
          federationProtocols = Nothing
          guestLinkTTLSeconds = Nothing
          passwordHashingOptions = PasswordHashingScrypt
          checkGroupInfo = Nothing
          license = Nothing
          arbiterConnStr = secretText ""
          convCodeURI = Left (fromRight (error "Failed to parse test HttpsUrl") $ httpsUrlFromText "https://localhost")
          featureFlags = def
          conversationSubsystemConfig =
            ConversationSubsystemConfig
              { mlsKeys = Nothing,
                federationProtocols = Nothing,
                legalholdDefaults = FeatureLegalHoldDisabledPermanently,
                maxConvSize = 500,
                listClientsUsingBrig = False
              }

      passwordHashingRateLimitEnv <- newRateLimitEnv defTestRateLimitConfig
      backendNotificationMetrics <- mkBackendNotificationMetrics
      meetingsCleanupMetrics <- mkMeetingsCleanupMetrics
      workerRunningGauge <- mkWorkerRunningGauge
      domains <- runAppT Env {..} $ getRemoteDomains (fromJust rabbitmqAdminClient)
      domains `shouldBe` map Domain ["foo.example", "bar.example", "baz.example"]
      readTVarIO mockAdmin.listQueuesVHostCalls `shouldReturn` ["test-vhost"]

    it "should retry fetching domains if a request fails" $ do
      mockAdmin <- newMockRabbitMqAdmin True ["backend-notifications.foo.example"]
      logger <- Logger.new Logger.defSettings
      let cassandra = undefined
          cassandraGalley = undefined
      httpManager <- newManager defaultManagerSettings
      let federatorInternal = Endpoint "localhost" 8097
          cassandraBrig = undefined
          http2Manager = undefined
          statuses = undefined
          rabbitmqAdminClient = Just $ mockRabbitMqAdminClient mockAdmin
          rabbitmqVHost = "test-vhost"
          defederationTimeout = responseTimeoutNone
          backendNotificationsConfig = BackendNotificationsConfig 1000 500000 1000
          backgroundJobsConfig =
            BackgroundJobsConfig
              { concurrency = toRange (Proxy @1),
                jobTimeout = Duration 100,
                maxAttempts = toRange (Proxy @3)
              }
          hasqlPool = undefined
          amqpJobsPublisherChannel = undefined
          amqpBackendNotificationsChannel = undefined
          federationDomain = Domain "local"
          federationVersions = supportedVersions
          postgresMigration =
            PostgresMigrationOpts
              { conversation = CassandraStorage,
                conversationCodes = CassandraStorage,
                teamFeatures = CassandraStorage,
                domainRegistration = CassandraStorage,
                user = CassandraStorage,
                blockList = CassandraStorage,
                passwordReset = CassandraStorage,
                customBackend = CassandraStorage,
                budget = CassandraStorage,
                nonce = CassandraStorage,
                connections = CassandraStorage,
                sessions = CassandraStorage,
                oauthAuthCode = CassandraStorage,
                properties = CassandraStorage,
                teamStore = CassandraStorage,
                notifications = CassandraStorage,
                clients = CassandraStorage,
                mlsKeyPackages = CassandraStorage,
                federationDomainConfig = PostgresqlStorage,
                userKey = CassandraStorage,
                scimExternalIds = CassandraStorage,
                scimUserMeta = CassandraStorage
              }
          gundeckEndpoint = undefined
          brigEndpoint = undefined
          sparEndpoint = undefined
          galleyEndpoint = undefined
          maxTeamSize = 1000
          maxFanoutSize = Nothing
          exposeInvitationURLsTeamAllowlist = Nothing
          intraListing = True
          federationProtocols = Nothing
          guestLinkTTLSeconds = Nothing
          passwordHashingOptions = PasswordHashingScrypt
          checkGroupInfo = Nothing
          license = Nothing
          arbiterConnStr = secretText ""
          convCodeURI = Left (fromRight (error "Failed to parse test HttpsUrl") $ httpsUrlFromText "https://localhost")
          featureFlags = def
          conversationSubsystemConfig =
            ConversationSubsystemConfig
              { mlsKeys = Nothing,
                federationProtocols = Nothing,
                legalholdDefaults = FeatureLegalHoldDisabledPermanently,
                maxConvSize = 500,
                listClientsUsingBrig = False
              }

      passwordHashingRateLimitEnv <- newRateLimitEnv defTestRateLimitConfig
      backendNotificationMetrics <- mkBackendNotificationMetrics
      meetingsCleanupMetrics <- mkMeetingsCleanupMetrics
      workerRunningGauge <- mkWorkerRunningGauge
      domainsThread <- async $ runAppT Env {..} $ getRemoteDomains (fromJust rabbitmqAdminClient)

      -- Wait for first call
      untilM (readTVarIO mockAdmin.listQueuesVHostCalls >>= \calls -> pure $ not $ null calls)

      -- Wait a bit to ensure at least one retry happens while the API is still broken
      -- The retry policy uses exponential backoff starting at 10ms, so 50ms should be enough
      threadDelay 50000

      -- Unbreak the API
      atomically $ writeTVar mockAdmin.broken False

      -- Now the thread can finish
      wait domainsThread `shouldReturn` [Domain "foo.example"]

      calls <- readTVarIO mockAdmin.listQueuesVHostCalls

      -- This test cannot guarantee how many times retries happened due to the
      -- concurrency, so just assert that there were at least 2 calls.
      calls `shouldSatisfy` (\c -> length c >= 2)
      mapM_ (\vhost -> vhost `shouldBe` rabbitmqVHost) calls

testOriginDomain :: Domain
testOriginDomain = Domain "origin.example.com"

testNotificationBody :: Aeson.Value
testNotificationBody = Aeson.object ["foo" .= ("bar" :: Text)]

testBundle :: UnsupportedVersionPolicy -> VersionRange -> PayloadBundle 'Brig
testBundle policy versions =
  PayloadBundle
    { notifications =
        pure
          BackendNotification
            { targetComponent = Brig,
              ownDomain = testOriginDomain,
              path = "/unsupported-version-test",
              body = RawJson $ Aeson.encode testNotificationBody,
              bodyVersions = Just versions,
              requestId = Just $ RequestId defRequestId
            },
      unsupportedVersionPolicy = policy
    }

untilM :: (Monad m) => m Bool -> m ()
untilM action = do
  b <- action
  unless b $ untilM action

instance RabbitMQEnvelope MockEnvelope where
  ack e = atomicModifyIORef' e.acks $ \a -> (a + 1, ())
  reject e requeueFlag = atomicModifyIORef' e.rejections $ \r -> (r <> [requeueFlag], ())

data MockEnvelope = MockEnvelope
  { rejections :: IORef [Bool],
    acks :: IORef Int
  }

newMockEnvelope :: IO MockEnvelope
newMockEnvelope =
  MockEnvelope
    <$> newIORef []
    <*> newIORef 0

data MockRabbitMqAdmin = MockRabbitMqAdmin
  { broken :: TVar Bool,
    queues :: [Text],
    listQueuesVHostCalls :: TVar [Text]
  }

newMockRabbitMqAdmin :: Bool -> [Text] -> IO MockRabbitMqAdmin
newMockRabbitMqAdmin isBroken queues = do
  broken <- newTVarIO isBroken
  listQueuesVHostCalls <- newTVarIO []
  pure $ MockRabbitMqAdmin {..}

mockApi :: MockRabbitMqAdmin -> AdminAPI (AsServerT Servant.Handler)
mockApi mockAdmin =
  AdminAPI
    { listQueuesByVHost = mockListQueuesByVHost mockAdmin,
      deleteQueue = mockListDeleteQueue mockAdmin,
      listConnectionsByVHost = mockListConnectionsByVHost mockAdmin,
      deleteConnection = mockDeleteConnection mockAdmin
    }

mockListQueuesByVHost :: MockRabbitMqAdmin -> Text -> Text -> Bool -> Int -> Int -> Servant.Handler (Page Queue)
mockListQueuesByVHost MockRabbitMqAdmin {..} vhost _ _ _ _ = do
  atomically $ modifyTVar listQueuesVHostCalls (<> [vhost])
  readTVarIO broken >>= \case
    True -> throwError $ Servant.err500
    False ->
      pure
        Page
          { items = map (\n -> Queue n vhost) queues,
            pageCount = 1,
            page = 1
          }

mockListDeleteQueue :: MockRabbitMqAdmin -> Text -> Text -> Servant.Handler NoContent
mockListDeleteQueue _ _ _ = do
  pure NoContent

mockListConnectionsByVHost :: MockRabbitMqAdmin -> Text -> Servant.Handler [Connection]
mockListConnectionsByVHost _ _ = pure []

mockDeleteConnection :: MockRabbitMqAdmin -> Text -> Servant.Handler NoContent
mockDeleteConnection _ _ = pure NoContent

mockRabbitMqAdminApp :: MockRabbitMqAdmin -> Application
mockRabbitMqAdminApp mockAdmin = genericServe (mockApi mockAdmin)

mockRabbitMqAdminClient :: forall api. (api ~ ToServant AdminAPI AsApi) => MockRabbitMqAdmin -> AdminAPI (AsClientT IO)
mockRabbitMqAdminClient mockAdmin = fromServant $ hoistClient (Proxy @api) (flip runReaderT (mockRabbitMqAdminApp mockAdmin) . runWaiClient) (waiClient @api)

-- | Create servant client for an API, this can be run using 'hoistClient'.
waiClient :: forall api. (HasClient WaiClient api) => Client WaiClient api
waiClient = clientIn (Proxy @api) (Proxy @WaiClient)

-- | Runs a servant client by directly calling a wai application, instead of
-- talking to an HTTP server.
--
-- In theory, it should be possible to call a servant server directly, but this
-- requires too much internal knowledge of servant.
newtype WaiClient a = WaiClient {runWaiClient :: ReaderT Application IO a}
  deriving (Functor, Applicative, Monad, MonadReader Application, MonadIO)

instance RunClient WaiClient where
  runRequestAcceptStatus :: Maybe [Status] -> Request -> WaiClient Response
  runRequestAcceptStatus mAcceptedStatuses req = do
    let waiReq =
          Wai.defaultRequest
            { Wai.requestMethod = req.requestMethod,
              Wai.pathInfo = maybe [] (Text.splitOn "/") $ Text.stripPrefix "/" $ Text.decodeUtf8 $ LBS.toStrict $ Builder.toLazyByteString $ req.requestPath,
              Wai.queryString = toList $ req.requestQueryString,
              Wai.requestHeaders =
                (hAccept, renderHeader (toList req.requestAccept)) : toList req.requestHeaders,
              Wai.requestBody = case req.requestBody of
                Nothing -> pure mempty
                Just (RequestBodyLBS lbs, _) -> pure $ LBS.toStrict lbs
                Just (RequestBodyBS bs, _) -> pure bs
                Just (RequestBodySource src, _) ->
                  fmap (LBS.toStrict . mconcat)
                    . either error pure
                    =<< runExceptT (runSourceT src)
            }
    app <- ask
    respMVar <- newEmptyMVar
    void $ liftIO $ app waiReq $ \res -> do
      putMVar respMVar res
      pure Wai.ResponseReceived
    res <- waiResponseToServant =<< takeMVar respMVar
    let isGoodStatus = case mAcceptedStatuses of
          Nothing -> statusIsSuccessful res.responseStatusCode
          Just acceptedStatuses -> res.responseStatusCode `elem` acceptedStatuses
    if isGoodStatus
      then pure res
      else
        let burl =
              BaseUrl
                { baseUrlScheme = Http,
                  baseUrlHost = "localhost",
                  baseUrlPort = 80,
                  baseUrlPath = "/"
                }
         in throwClientError $ mkFailureResponse burl req res

  throwClientError :: ClientError -> WaiClient a
  throwClientError = liftIO . throwIO

waiResponseToServant :: (MonadIO m) => Wai.Response -> m Response
waiResponseToServant res = do
  let (status, hdrs, contBody) = Wai.responseToStream res
  body <- liftIO $ contBody $ \streamingBody -> do
    builderRef <- newIORef mempty
    streamingBody (\b -> modifyIORef' builderRef (b <>)) (pure ())
    Builder.toLazyByteString <$> readIORef builderRef
  pure
    Response
      { responseStatusCode = status,
        responseHeaders = Seq.fromList hdrs,
        responseHttpVersion = http11,
        responseBody = body
      }

-- Models a successful remote delivery whose AMQP acknowledgement cannot succeed.
data ClosedEnvelope = ClosedEnvelope Q.AMQPException (IORef Int)

instance RabbitMQEnvelope ClosedEnvelope where
  ack (ClosedEnvelope err attempts) = do
    modifyIORef' attempts (+ 1)
    throwIO err
  reject (ClosedEnvelope err _) _ = throwIO err
