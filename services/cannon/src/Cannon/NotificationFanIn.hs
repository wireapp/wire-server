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

import Cannon.NotificationFanIn.Inbox
import Cannon.Options qualified as O
import Cannon.WS qualified as Legacy
import Control.Concurrent.Async (concurrently)
import Control.Concurrent.STM (retry)
import Control.Exception (catch, evaluate, finally, throwIO, try)
import Data.Aeson qualified as A
import Data.ByteString qualified as BS
import Data.Id
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Range (unsafeRange)
import Data.Set qualified as Set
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
import Wire.API.Notification.FanIn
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

data ReadRequest = ReadRequested | ReadNotified !Double

data SocketCommand = ReadBacklog !ReadRequest | Forward FanInPush | PeerClosed

data InputEnd = PeerDisconnected | PeerClose WS.Message | InvalidClientMessage

data FanInRuntime = FanInRuntime
  { pool :: PG.Pool,
    sockets :: TVar (Map FanInSessionId FanInSocket)
  }

newFanInRuntime :: O.NotificationFanInPostgres -> IO FanInRuntime
newFanInRuntime config = do
  pool <- PG.initPostgresPool config.pool config.connection config.password
  sockets <- newTVarIO Map.empty
  -- Register the histograms before the first scrape, even with no ACKs yet.
  void (evaluate fanInAckLockWait)
  void (evaluate fanInAckProcessing)
  void (evaluate fanInAckBatchMessages)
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
          else modifyTVar' entry.wake $ \case
            Just (ReadNotified pendingAt) -> Just (ReadNotified (min pendingAt notifiedAt))
            _ -> Just (ReadNotified notifiedAt)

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
      let close = do
            atomically $ modifyTVar' runtime.sockets (Map.delete sid)
            void (try @SomeException (run (closeFanInSession sid)))
            sentClose <- readIORef (WS.connectionSentClose conn)
            unless sentClose $ void (try @SomeException (WS.sendClose conn ("" :: Text)))
      flip finally close $ WS.withPingPong WS.defaultPingPongOptions conn $ \socket -> do
        wake <- newTVarIO (Just ReadRequested)
        transient <- newTBQueueIO 100
        let entry = FanInSocket uid cid wake transient socket
        atomically $ modifyTVar' runtime.sockets (Map.insert sid entry)
        inbox <- newInbox
        let requestRead = atomically $ modifyTVar' wake (Just . fromMaybe ReadRequested)
            handleAckBatch first = do
              requestedAt <- getMonotonicTime
              (startedAt, finishedAt, batchSize) <- modifyMVar state $ \current -> do
                startedAt <- getMonotonicTime
                -- Include ACKs that arrived while we were waiting for the lock.
                acks <- atomically (takeAckBatch opts._optsFanInAckBatchSize inbox first)
                (updated, ()) <- runFanIn opts env runtime current (acknowledgeFanInBatch sid acks)
                finishedAt <- getMonotonicTime
                pure (updated, (startedAt, finishedAt, NE.length acks))
              Prom.observe fanInAckLockWait (startedAt - requestedAt)
              Prom.observe fanInAckProcessing (finishedAt - startedAt)
              Prom.observe fanInAckBatchMessages (fromIntegral batchSize)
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
                    FanInAckFullSync -> run (handleFanInClientMessage sid FanInAckFullSync)
                  requestRead
                  processMessages
                Left end -> pure end
            sendBatch readRequest = do
              requestedAt <- getMonotonicTime
              (startedAt, events) <- modifyMVar state $ \current -> do
                startedAt <- getMonotonicTime
                (updated, events) <- runFanIn opts env runtime current (readFanInSession sid (unsafeRange 100))
                pure (updated, (startedAt, events))
              Prom.observe fanInReadLockWait (startedAt - requestedAt)
              case readRequest of
                ReadRequested -> pure ()
                ReadNotified notifiedAt -> Prom.observe fanInWakeToRead (startedAt - notifiedAt)
              sendStartedAt <- getMonotonicTime
              for_ events (WS.sendBinaryData socket . A.encode)
              sendFinishedAt <- getMonotonicTime
              unless (null events) $ Prom.observe fanInWebSocketWrite (sendFinishedAt - sendStartedAt)
              Prom.observe fanInBatchEvents (fromIntegral (length [() | FanInEvent _ <- events]))
              unless (null events) requestRead
            sendMessages preferTransient = do
              let backlog = do
                    readRequest <- readTVar wake >>= maybe retry pure
                    writeTVar wake Nothing
                    pure (ReadBacklog readRequest)
                  ephemeral = Forward <$> readTBQueue transient
              command <-
                atomically $
                  (PeerClosed <$ waitForEnd inbox)
                    `orElse` (if preferTransient then ephemeral `orElse` backlog else backlog `orElse` ephemeral)
              case command of
                PeerClosed -> pure ()
                ReadBacklog readRequest -> sendBatch readRequest >> sendMessages True
                Forward push -> do
                  event <- run (deliverFanInTransient sid push)
                  for_ event (WS.sendBinaryData socket . A.encode)
                  sendMessages False
            sendUntilClosed =
              sendMessages False `catch` \(err :: WS.ConnectionException) -> do
                -- A write racing with peer shutdown must let queued ACKs finish.
                closed <- atomically ((True <$ waitForEnd inbox) `orElse` pure False)
                unless closed (throwIO err)
        result <- try @SomeException $ do
          (_, (end, ())) <- concurrently receiveMessages (concurrently processMessages sendUntilClosed)
          -- Finish earlier ACKs and stop sending events before replying to Close.
          case end of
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
