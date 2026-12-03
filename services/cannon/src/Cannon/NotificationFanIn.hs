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

-- | Socket adapter and interpreter bootstrap for the notification fan-in API.
-- Each socket has its own state lock. The shared registry only routes wake-ups;
-- database reads never hold its lock.
module Cannon.NotificationFanIn where

import Bilge qualified
import Cannon.App (maxLifetime)
import Cannon.NotificationFanIn.Inbox
import Cannon.Options qualified as O
import Cannon.WS qualified as Legacy
import Control.Concurrent.Async (concurrently)
import Control.Concurrent.STM (check, retry)
import Control.Exception (catch, evaluate, finally, throwIO, try)
import Data.Aeson qualified as A
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Conversion (fromByteString, toByteString')
import Data.Hashable (hash)
import Data.Id
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Range (fromRange, unsafeRange)
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import Hasql.Pool (UsageError)
import Hasql.Pool.Extended qualified as PG
import Imports
import Network.HTTP.Types (status400, status403, status500, statusCode)
import Network.Wai.Utilities.Error qualified as Wai
import Network.WebSockets qualified as WS
import Network.WebSockets.Connection qualified as WS
import Polysemy hiding (run)
import Polysemy.Error hiding (catch, try)
import Polysemy.State
import Prometheus qualified as Prom
import System.Logger qualified as Log
import UnliftIO (timeout, tryAny)
import Wire.API.Notification.FanIn
import Wire.API.Presence qualified as Presence
import Wire.FanInAckStore
import Wire.FanInAckStore.Postgres
import Wire.FanInDeliveryAccess
import Wire.FanInDeliveryAccess.Rpc
import Wire.FanInDeliverySubsystem
import Wire.FanInDeliverySubsystem.Interpreter
import Wire.FanInEpochMembershipStore
import Wire.FanInEpochMembershipStore.Postgres
import Wire.FanInNotificationStore
import Wire.FanInNotificationStore.Postgres
import Wire.ParseException
import Wire.Rpc

-- Fan-in sockets are registered here for explicit wakeups. Registering them
-- with legacy presence would make Gundeck target them with legacy pushes.
data FanInSocket = FanInSocket
  { userId :: UserId,
    clientId :: Maybe ClientId,
    wake :: TVar (Maybe ReadRequest),
    transient :: TBQueue FanInPush,
    socket :: WS.Connection
  }

data ReadTrigger = ReadConnect | ReadAfterAck | ReadAfterFullSync | ReadAfterSend | ReadRecovery | ReadWakeup
  deriving stock (Eq, Ord)

data ReadRequest = ReadRequest
  { readTriggers :: !(Set ReadTrigger),
    readWakeupAt :: !(Maybe Double)
  }

-- A socket can have one pending read, even when several things request it.
queueRead :: ReadTrigger -> Maybe Double -> Maybe ReadRequest -> ReadRequest
queueRead trigger notifiedAt = \case
  Nothing -> ReadRequest (Set.singleton trigger) notifiedAt
  Just pending ->
    ReadRequest
      (Set.insert trigger pending.readTriggers)
      ( case (pending.readWakeupAt, notifiedAt) of
          (Just earlier, Just later) -> Just (min earlier later)
          (previous, current) -> previous <|> current
      )

readMetricLabels :: ReadRequest -> Int -> [FanInServerMessage] -> (Text, Text)
readMetricLabels request eventCount messages =
  (Text.intercalate "+" (map triggerLabel (Set.toAscList request.readTriggers)), outcome)
  where
    triggerLabel = \case
      ReadConnect -> "connect"
      ReadAfterAck -> "ack"
      ReadAfterFullSync -> "full_sync_ack"
      ReadAfterSend -> "after_send"
      ReadRecovery -> "recovery"
      ReadWakeup -> "wakeup"
    outcome
      | eventCount > 0 = "events"
      | null messages = "empty"
      | otherwise = "control"

data SocketCommand = ReadBacklog !ReadRequest | RecoverBacklog | Forward FanInPush | PeerClosed

data InputEnd = PeerDisconnected | PeerClose WS.Message | InvalidClientMessage

data FanInRuntime = FanInRuntime
  { pool :: PG.Pool,
    sockets :: TVar (Map FanInSessionId FanInSocket)
  }

newFanInRuntime :: O.NotificationFanInPostgres -> IO FanInRuntime
newFanInRuntime config = do
  pool <- PG.initPostgresPool config.pool config.connection config.password
  sockets <- newTVarIO Map.empty
  -- Register the metrics before the first scrape.
  void (evaluate fanInAckLockWait)
  void (evaluate fanInAckProcessing)
  void (evaluate fanInAckBatchMessages)
  void (evaluate fanInRecoveryChecks)
  void (evaluate fanInReads)
  registerFanInDeliveryMetrics
  pure FanInRuntime {pool, sockets}

type FanInApp = Sem '[FanInDeliverySubsystem, State FanInDeliveryState, FanInDeliveryAccess, FanInNotificationStore, FanInAckStore, FanInEpochMembershipStore, Error FanInDeliveryError, Error FanInNotificationStoreError, Error FanInAckStoreError, Error FanInEpochMembershipStoreError, Error UsageError, Error ParseException, Error Wai.Error, Rpc, Embed IO]

runFanIn :: O.Opts -> Legacy.Env -> FanInRuntime -> FanInDeliveryState -> FanInApp a -> IO (FanInDeliveryState, a)
runFanIn opts env runtime state action = do
  result <-
    runM
      . runRpcWithHttp env.manager env.reqId
      . runError @Wai.Error
      . mapError (const internalError :: ParseException -> Wai.Error)
      . mapError (const internalError :: UsageError -> Wai.Error)
      . mapError (const internalError :: FanInEpochMembershipStoreError -> Wai.Error)
      . mapError (const internalError :: FanInAckStoreError -> Wai.Error)
      . mapError (const internalError :: FanInNotificationStoreError -> Wai.Error)
      . mapError deliveryError
      . interpretFanInEpochMembershipStoreToPostgres runtime.pool
      . interpretFanInAckStoreToPostgres runtime.pool
      . interpretFanInNotificationStoreToPostgres runtime.pool
      . runFanInDeliveryAccess opts._optsBrig opts._optsGalley opts._optsFederationDomain (notifySockets runtime)
      . runState state
      . interpretFanInDeliverySubsystem opts._optsFederationDomain
      $ action
  either throwIO pure result
  where
    internalError = Wai.mkError status500 "server-error" "Could not process fan-in notifications"
    deliveryError = \case
      FanInClientNotOwned -> Wai.mkError status403 "client-not-owned" "The client does not belong to this user"
      FanInInvalidStoredPayload -> internalError
      _ -> Wai.mkError status400 "invalid-fan-in-message" "Invalid fan-in session message"

notifySockets :: FanInRuntime -> FanInCannonRequest -> IO ()
notifySockets runtime request = do
  let recipientClients = Set.fromList [(recipient.userId, recipient.clientId) | recipient <- toList request.recipients]
      recipientUsers = Set.fromList (map fst (Set.toList recipientClients))
      matches entry = maybe (Set.member entry.userId recipientUsers) (\cid -> Set.member (entry.userId, cid) recipientClients) entry.clientId
  notifiedAt <- getMonotonicTime
  atomically $ do
    sockets <- readTVar runtime.sockets
    for_ (Map.elems sockets) $ \entry ->
      when (matches entry) $
        if request.push.transient
          then do
            full <- isFullTBQueue entry.transient
            unless full (writeTBQueue entry.transient request.push)
          -- Several notifications can share the same read. Keep the earliest wake-up.
          else markReadNotified notifiedAt entry

wakeFanInSessions :: FanInRuntime -> FanInWakeRequest -> IO ()
wakeFanInSessions runtime request = do
  notifiedAt <- getMonotonicTime
  atomically $ do
    sockets <- readTVar runtime.sockets
    for_ (fromRange request.sessions) $ \conn -> for_ (fromByteString (fromConnId conn)) $ \(Id uuid) ->
      for_ (Map.lookup (FanInSessionId uuid) sockets) (markReadNotified notifiedAt)

markReadNotified :: Double -> FanInSocket -> STM ()
markReadNotified notifiedAt entry =
  modifyTVar' entry.wake (Just . queueRead ReadWakeup (Just notifiedAt))

notifyFanIn :: O.Opts -> Legacy.Env -> FanInRuntime -> FanInCannonRequest -> IO ()
notifyFanIn opts env runtime request = void $ runFanIn opts env runtime emptyFanInDeliveryState (notifyFanInSessions request)

drainFanIn :: FanInRuntime -> IO ()
drainFanIn runtime = do
  sockets <- readTVarIO runtime.sockets
  for_ (Map.elems sockets) $ \entry -> void (try @SomeException (WS.sendClose entry.socket ("server shutdown" :: Text)))

receiveClientInput :: WS.Connection -> IO (Either InputEnd FanInClientMessage)
receiveClientInput socket =
  WS.receive socket >>= \case
    WS.DataMessage _ _ _ message ->
      pure $ either (const (Left InvalidClientMessage)) Right (A.eitherDecode (WS.fromDataMessage message))
    close@(WS.ControlMessage (WS.Close _ _)) -> pure (Left (PeerClose close))
    WS.ControlMessage (WS.Pong _) -> do
      void $ tryPutMVar (WS.connectionHeartbeat socket) ()
      WS.connectionOnPong (WS.connectionOptions socket)
      receiveClientInput socket
    WS.ControlMessage (WS.Ping payload) -> do
      WS.send socket (WS.ControlMessage (WS.Pong payload))
      receiveClientInput socket

fanInWebSocketApp :: O.Opts -> Legacy.Env -> FanInRuntime -> UserId -> Maybe ClientId -> WS.ServerApp
fanInWebSocketApp opts env runtime uid cid pending = do
  state <- newMVar emptyFanInDeliveryState
  let run :: forall a. FanInApp a -> IO a
      run action = modifyMVar state $ \current -> runFanIn opts env runtime current action
  opened <- try @Wai.Error (run (openFanInSession uid cid))
  case opened of
    Left err -> WS.rejectRequestWith pending WS.defaultRejectRequest {WS.rejectCode = statusCode err.code, WS.rejectMessage = "Fan-in connection rejected", WS.rejectBody = BS.toStrict (A.encode err)}
    Right sid -> do
      conn <- WS.acceptRequest pending
      let FanInSessionId uuid = sid
          session = ConnId (toByteString' (Id uuid))
          presencePath = "/i/fan-in/presences"
          wakeResource = "http://" <> env.externalHostname <> ":" <> B8.pack (show env.portnum) <> "/i/fan-in/wake"
          register = do
            resource <-
              maybe
                (throwIO $ Wai.mkError status500 "server-error" "Invalid Cannon wake-up address")
                pure
                (fromByteString wakeResource)
            void $
              Bilge.runHttpT env.manager $
                Bilge.put' env.upstream $
                  Bilge.path presencePath
                    . Bilge.timeout 5_000_000
                    . Bilge.expect2xx
                    . Bilge.json (Presence.Presence uid session resource cid 0 "")
          unregister =
            void $
              tryAny $
                Bilge.runHttpT env.manager $
                  Bilge.delete' env.upstream $
                    Bilge.paths [presencePath, toByteString' uid, fromConnId session] . Bilge.timeout 5_000_000 . Bilge.expect2xx
          close = do
            atomically $ modifyTVar' runtime.sockets (Map.delete sid)
            when opts._optsFanInWakeups unregister
            void (try @SomeException (run (closeFanInSession sid)))
            sentClose <- readIORef (WS.connectionSentClose conn)
            unless sentClose $ void (try @SomeException (WS.sendClose conn ("" :: Text)))
      flip finally close $ WS.withPingPong WS.defaultPingPongOptions conn $ \socket -> do
        wake <- newTVarIO (Just (queueRead ReadConnect Nothing Nothing))
        transient <- newTBQueueIO 100
        let entry = FanInSocket uid cid wake transient socket
        atomically $ modifyTVar' runtime.sockets (Map.insert sid entry)
        inbox <- newInbox
        let requestRead trigger = atomically $ modifyTVar' wake (Just . queueRead trigger Nothing)
            handleAckBatch first = do
              requestedAt <- getMonotonicTime
              (startedAt, finishedAt, batchSize, resume) <- modifyMVar state $ \current -> do
                startedAt <- getMonotonicTime
                -- Include ACKs that arrived while we were waiting for the lock.
                acks <- atomically (takeAckBatch opts._optsFanInAckBatchSize inbox first)
                (updated, resume) <- runFanIn opts env runtime current (acknowledgeFanInBatch sid acks)
                finishedAt <- getMonotonicTime
                pure (updated, (startedAt, finishedAt, NE.length acks, resume))
              Prom.observe fanInAckLockWait (startedAt - requestedAt)
              Prom.observe fanInAckProcessing (finishedAt - startedAt)
              Prom.observe fanInAckBatchMessages (fromIntegral batchSize)
              when resume (requestRead ReadAfterAck)
            receiveMessages = do
              received <- try @WS.ConnectionException (receiveClientInput socket)
              case either (const (Left PeerDisconnected)) id received of
                Left end -> atomically (finishInbox inbox end)
                Right message -> atomically (writeMessage inbox message) >> receiveMessages
            processMessages = do
              next <- atomically (readInput inbox)
              case next of
                Right message -> do
                  case message of
                    FanInAck ack -> handleAckBatch ack
                    FanInAckFullSync -> run (handleFanInClientMessage sid FanInAckFullSync) >> requestRead ReadAfterFullSync
                  processMessages
                Left end -> pure end
            sendBatch readRequest = do
              requestedAt <- getMonotonicTime
              (startedAt, batch) <- modifyMVar state $ \current -> do
                startedAt <- getMonotonicTime
                (updated, batch) <- runFanIn opts env runtime current (readFanInSession sid (unsafeRange 100))
                pure (updated, (startedAt, batch))
              let events = batch.messages
              Prom.observe fanInReadLockWait (startedAt - requestedAt)
              for_ readRequest.readWakeupAt $ \notifiedAt ->
                Prom.observe fanInWakeToRead (startedAt - notifiedAt)
              sendStartedAt <- getMonotonicTime
              for_ events (WS.sendBinaryData socket . A.encode)
              sendFinishedAt <- getMonotonicTime
              unless (null events) $ Prom.observe fanInWebSocketWrite (sendFinishedAt - sendStartedAt)
              let eventCount = length [() | FanInEvent _ <- events]
              Prom.observe fanInBatchEvents (fromIntegral eventCount)
              when batch.continueReading (requestRead ReadAfterSend)
              Prom.withLabel fanInReads (readMetricLabels readRequest eventCount events) Prom.incCounter
            -- A wake-up can be lost when Redis loses a registration or Arbiter
            -- exhausts its retries. Stagger a full read and registration refresh
            -- across sessions so recovery does not require the client to reconnect.
            newRecoveryTimer =
              traverse registerDelay $
                (240 + hash (fromConnId session) `mod` 121) * 1_000_000 <$ guard opts._optsFanInWakeups
            sendMessages recoveryTimer preferTransient = do
              let backlog = do
                    readRequest <- readTVar wake >>= maybe retry pure
                    writeTVar wake Nothing
                    pure (ReadBacklog readRequest)
                  ephemeral = Forward <$> readTBQueue transient
                  recover = maybe retry (\timer -> readTVar timer >>= check) recoveryTimer $> RecoverBacklog
              command <-
                atomically $
                  (PeerClosed <$ waitForEnd inbox)
                    `orElse` recover
                    `orElse` (if preferTransient then ephemeral `orElse` backlog else backlog `orElse` ephemeral)
              case command of
                PeerClosed -> pure ()
                ReadBacklog readRequest -> sendBatch readRequest >> sendMessages recoveryTimer True
                RecoverBacklog -> do
                  Prom.incCounter fanInRecoveryChecks
                  -- Still read the durable backlog if the presence store is down.
                  void (tryAny register)
                  requestRead ReadRecovery
                  timer <- newRecoveryTimer
                  sendMessages timer preferTransient
                Forward push -> do
                  event <- run (deliverFanInTransient sid push)
                  for_ event (WS.sendBinaryData socket . A.encode)
                  sendMessages recoveryTimer False
            sendUntilClosed = do
              timer <- newRecoveryTimer
              sendMessages timer False `catch` \(err :: WS.ConnectionException) -> do
                -- A write racing with peer shutdown must let queued ACKs finish.
                closed <- atomically ((True <$ waitForEnd inbox) `orElse` pure False)
                unless closed (throwIO err)
        let receiveAndSend = do
              -- Register after adding the local socket and before the first
              -- backlog read to cover notifications published as it connects.
              when opts._optsFanInWakeups register
              concurrently receiveMessages (concurrently processMessages sendUntilClosed)
            runConnection
              | opts._optsFanInWakeups = timeout (maxLifetime * 1_000_000) receiveAndSend
              | otherwise = Just <$> receiveAndSend
        result <- try @SomeException $ do
          -- Finish earlier ACKs and stop sending events before replying to Close.
          completed <- runConnection
          for_ completed $ \(_, (end, ())) -> case end of
            PeerDisconnected -> pure ()
            PeerClose closeMessage -> do
              sentClose <- readIORef (WS.connectionSentClose socket)
              unless sentClose (WS.send socket closeMessage)
            InvalidClientMessage ->
              WS.sendCloseCode socket 1008 ("Invalid fan-in message" :: Text) >> throwIO (Wai.mkError status400 "invalid-fan-in-message" "Invalid fan-in message")
        case result of
          Right () -> pure ()
          Left _ -> Log.debug env.logg (Log.msg (Log.val "Fan-in WebSocket closed") . Log.field "user" (idToText uid))

fanInLatencyBuckets :: [Double]
fanInLatencyBuckets = [0.0005, 0.001, 0.002, 0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2, 3, 5, 10]

{-# NOINLINE fanInRecoveryChecks #-}
fanInRecoveryChecks :: Prom.Counter
fanInRecoveryChecks =
  Prom.unsafeRegister $
    Prom.counter (Prom.Info "wire_cannon_fan_in_recovery_checks_total" "Periodic fan-in session checks for missed wake-ups")

{-# NOINLINE fanInWakeToRead #-}
fanInWakeToRead :: Prom.Histogram
fanInWakeToRead =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_wake_to_read_seconds" "Time from the earliest pending external wake-up to the start of a session read")
      fanInLatencyBuckets

{-# NOINLINE fanInReadLockWait #-}
fanInReadLockWait :: Prom.Histogram
fanInReadLockWait =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_read_lock_wait_seconds" "Time a backlog read waits to acquire the session lock")
      fanInLatencyBuckets

{-# NOINLINE fanInAckLockWait #-}
fanInAckLockWait :: Prom.Histogram
fanInAckLockWait =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_ack_lock_wait_seconds" "Time a successfully handled notification ACK batch waits to acquire the session lock")
      fanInLatencyBuckets

{-# NOINLINE fanInAckProcessing #-}
fanInAckProcessing :: Prom.Histogram
fanInAckProcessing =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_ack_processing_seconds" "Time to handle a successful notification ACK batch under the session lock, including any PostgreSQL writes")
      fanInLatencyBuckets

{-# NOINLINE fanInAckBatchMessages #-}
fanInAckBatchMessages :: Prom.Histogram
fanInAckBatchMessages =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_ack_batch_messages" "Number of WebSocket ACK messages in each successfully handled batch")
      [1, 2, 4, 8, 16, 32, 64, 100]

{-# NOINLINE fanInWebSocketWrite #-}
fanInWebSocketWrite :: Prom.Histogram
fanInWebSocketWrite =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_websocket_write_seconds" "Time to encode and write a nonempty fan-in read batch to the WebSocket")
      fanInLatencyBuckets

{-# NOINLINE fanInBatchEvents #-}
fanInBatchEvents :: Prom.Histogram
fanInBatchEvents =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_read_batch_events" "Notification events in each completed backlog read, including empty reads")
      [0, 1, 2, 5, 10, 20, 50, 100]

{-# NOINLINE fanInReads #-}
fanInReads :: Prom.Vector (Text, Text) Prom.Counter
fanInReads =
  Prom.unsafeRegister $
    Prom.vector ("trigger", "outcome") $
      Prom.counter (Prom.Info "wire_cannon_fan_in_reads_total" "Completed fan-in backlog reads by merged triggers and outcome")
