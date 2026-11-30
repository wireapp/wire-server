{-# LANGUAGE StrictData #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option)
-- any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
-- FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
-- details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

-- | Session-local state machine. The adapter serializes operations for each
-- socket independently; no lock or cursor is shared between sockets.
module Wire.FanInDeliverySubsystem.Interpreter
  ( interpretFanInDeliverySubsystem,
    FanInDeliveryState,
    emptyFanInDeliveryState,
    registerFanInDeliveryMetrics,
  )
where

import Control.Exception (evaluate)
import Data.Aeson qualified as A
import Data.Domain (Domain)
import Data.Id
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Qualified (Qualified (..))
import Data.Range
import Data.Set qualified as Set
import Data.UUID.V4 qualified as UUID
import GHC.Clock (getMonotonicTime)
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.State
import Prometheus qualified as Prom
import Wire.API.Event.WebSocketProtocol (AckData (..), EventData (..))
import Wire.API.MLS.Epoch (Epoch)
import Wire.API.MLS.Group (GroupId)
import Wire.API.Notification (NotificationId, queuedNotification)
import Wire.API.Notification.FanIn
import Wire.FanInAckStore
import Wire.FanInDeliveryAccess
import Wire.FanInDeliverySubsystem
import Wire.FanInEpochMembershipStore
import Wire.FanInNotificationStore

-- Stream identities are private to delivery. Store operations remain typed.
data Stream = UserStream UserId | ClientStream UserId ClientId | TeamStream TeamId | EpochStream GroupId Epoch | LocalStream UserId | RemoteStream Domain UserId
  deriving stock (Eq, Ord, Show)

data StreamState = StreamState {ackKeys :: [FanInAckKey], cursor :: Maybe NotificationId}

data Pending = Pending {stream :: Stream, notificationId :: NotificationId, acknowledged :: Bool}

data Session = Session
  { userId :: UserId,
    clientId :: Maybe ClientId,
    streams :: Map Stream StreamState,
    pending :: Map Word64 Pending,
    nextTag :: Word64,
    missed :: Bool,
    missedReported :: Bool,
    synchronized :: Bool,
    turn :: Int
  }

type FanInDeliveryState = Map FanInSessionId Session

emptyFanInDeliveryState :: FanInDeliveryState
emptyFanInDeliveryState = Map.empty

type DeliveryConstraints r = (Member FanInDeliveryAccess r, Member FanInNotificationStore r, Member FanInAckStore r, Member FanInEpochMembershipStore r, Member (State FanInDeliveryState) r, Member (Error FanInDeliveryError) r, Member (Embed IO) r)

interpretFanInDeliverySubsystem :: forall r. (DeliveryConstraints r) => Domain -> InterpreterFor FanInDeliverySubsystem r
interpretFanInDeliverySubsystem localDomain = interpret $ \case
  OpenFanInSession uid cid -> do
    sid <- FanInSessionId <$> liftIO UUID.nextRandom
    session <- refresh localDomain Nothing (Session uid cid Map.empty Map.empty 1 False False False 0)
    modify (Map.insert sid session)
    pure sid
  ReadFanInSession sid pageSize -> do
    original <- findSession sid
    session <- observeDuration fanInReadRefresh (refresh localDomain (Just readRefreshMetrics) original)
    if session.missed
      then do
        save sid session {missedReported = True}
        pure [FanInNotificationsMissed | not session.missedReported]
      else do
        -- Count acknowledged-but-blocked entries too: otherwise acknowledging
        -- later tags could grow memory without bound behind one missing ack.
        let capacity = max 0 (min 100 (fromIntegral (fromRange pageSize)) - Map.size session.pending)
            ordered = Map.keys session.streams
            offset = if null ordered then 0 else session.turn `mod` length ordered
            keys = drop offset ordered <> take offset ordered
        (updated, events, more) <- observeDuration fanInReadFetch (fetchStreams capacity session keys)
        let marker = not updated.synchronized && not more
        save sid updated {synchronized = updated.synchronized || marker, turn = session.turn + 1}
        pure (events <> [FanInSynchronization | marker])
  HandleFanInClientMessage sid message -> do
    original <- findSession sid
    case message of
      FanInAckFullSync -> do
        session <- refresh localDomain Nothing original
        unless session.missed $ throw FanInUnexpectedFullSyncAck
        states <- for (Map.toList session.streams) $ \(key, state) -> do
          headId <- lastId key
          boundary <- maybe createFanInEmptyCursor pure headId
          for_ state.ackKeys $ \ackKey -> advanceFanInAck ackKey boundary
          pure (key, state {cursor = Just boundary})
        save sid session {streams = Map.fromList states, pending = Map.empty, missed = False, missedReported = False, synchronized = False}
      FanInAck ack -> acknowledge localDomain sid original (ack NE.:| [])
  AcknowledgeFanInBatch sid acks -> do
    session <- findSession sid
    acknowledge localDomain sid session acks
  DeliverFanInTransient sid push -> do
    session <- findSession sid >>= refresh localDomain Nothing
    -- Recheck current membership for transient events too. These events do not
    -- consume durable acknowledgement state or the persistent delivery window.
    let allowed = any (targetAllowed localDomain session.streams session.userId) (NE.toList push.targets)
    if not push.transient || session.missed || not allowed
      then pure Nothing
      else do
        let tag = session.nextTag
        when (tag == maxBound) $ throw FanInInvalidDeliveryTag
        save sid session {nextTag = tag + 1}
        pure $ Just (FanInEvent (EventData (queuedNotification push.notificationId (push.json NE.:| [])) tag))
  NotifyFanInSessions request -> notifyFanInSockets request
  CloseFanInSession sid -> modify (Map.delete sid)

observeDuration :: (Member (Embed IO) r) => Prom.Histogram -> Sem r a -> Sem r a
observeDuration metric action = do
  started <- liftIO getMonotonicTime
  result <- action
  finished <- liftIO getMonotonicTime
  liftIO $ Prom.observe metric (finished - started)
  pure result

fanInLatencyBuckets :: [Double]
fanInLatencyBuckets = [0.0005, 0.001, 0.002, 0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2, 3, 5, 10]

{-# NOINLINE fanInReadRefresh #-}
fanInReadRefresh :: Prom.Histogram
fanInReadRefresh =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_read_refresh_seconds" "Time to refresh a fan-in session's client ownership and stream membership before reading")
      fanInLatencyBuckets

{-# NOINLINE fanInReadFetch #-}
fanInReadFetch :: Prom.Histogram
fanInReadFetch =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_read_fetch_seconds" "Time to fetch eligible fan-in streams for one backlog read")
      fanInLatencyBuckets

registerFanInDeliveryMetrics :: IO ()
registerFanInDeliveryMetrics = do
  void (evaluate fanInReadRefresh)
  void (evaluate fanInAckRefresh)
  void (evaluate fanInAckPersist)
  void (evaluate fanInAckMembership)
  void (evaluate readRefreshMetrics.membershipDuration)
  void (evaluate readRefreshMetrics.cursorDuration)

{-# NOINLINE fanInAckRefresh #-}
fanInAckRefresh :: Prom.Histogram
fanInAckRefresh =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_ack_refresh_seconds" "Time to recheck access to streams with an acknowledged prefix ready for persistence")
      fanInLatencyBuckets

{-# NOINLINE fanInAckPersist #-}
fanInAckPersist :: Prom.Histogram
fanInAckPersist =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info "wire_cannon_fan_in_ack_persist_seconds" "Time to persist contiguous acknowledged prefixes for authorized streams")
      fanInLatencyBuckets

data RefreshMetrics = RefreshMetrics
  { membershipDuration :: Prom.Histogram,
    cursorDuration :: Prom.Histogram
  }

{-# NOINLINE readRefreshMetrics #-}
readRefreshMetrics :: RefreshMetrics
readRefreshMetrics =
  RefreshMetrics
    { membershipDuration = membershipMetric "wire_cannon_fan_in_read_refresh_membership_seconds",
      cursorDuration =
        Prom.unsafeRegister $
          Prom.histogram
            (Prom.Info "wire_cannon_fan_in_read_refresh_cursors_seconds" "Time to load stream heads, initialize cursors, and check cursor retention during session refresh")
            fanInLatencyBuckets
    }

{-# NOINLINE fanInAckMembership #-}
fanInAckMembership :: Prom.Histogram
fanInAckMembership = membershipMetric "wire_cannon_fan_in_ack_refresh_membership_seconds"

membershipMetric :: Text -> Prom.Histogram
membershipMetric name =
  Prom.unsafeRegister $
    Prom.histogram
      (Prom.Info name "Time to resolve client ownership and membership for the relevant fan-in streams")
      fanInLatencyBuckets

findSession :: (DeliveryConstraints r) => FanInSessionId -> Sem r Session
findSession sid = gets (Map.lookup sid) >>= maybe (throw FanInUnknownSession) pure

save :: (Member (State FanInDeliveryState) r) => FanInSessionId -> Session -> Sem r ()
save sid session = modify (Map.insert sid session)

refresh :: (DeliveryConstraints r) => Domain -> Maybe RefreshMetrics -> Session -> Sem r Session
refresh localDomain metrics session = do
  authorized <- maybe id (observeDuration . (.membershipDuration)) metrics (authorizedStreams localDomain Nothing session)
  maybe id (observeDuration . (.cursorDuration)) metrics (refreshCursors session authorized)

-- Deduplicate shared streams when no client was selected. Deliver each event
-- once, with acknowledgements advancing all eligible clients' durable cursors.
authorizedStreams :: (DeliveryConstraints r) => Domain -> Maybe (Set Stream) -> Session -> Sem r (Map Stream [FanInAckKey])
authorizedStreams localDomain selected session = do
  registered <- getFanInClientIds session.userId
  clients <- case session.clientId of
    Just cid -> if cid `elem` registered then pure [cid] else throw FanInClientNotOwned
    Nothing -> pure registered
  teams <- if needs isTeam then getFanInTeamIds session.userId else pure []
  connections <- if needs isConnection then getFanInAcceptedConnections session.userId else pure []
  epochs <- fmap concat $ for (if needs isEpoch then clients else []) $ \cid -> do
    refs <- getFanInEpochsForClient session.userId cid
    pure [(EpochStream ref.fanInEpochRefGroupId ref.fanInEpochRefEpoch, [FanInEpochAck session.userId cid ref.fanInEpochRefGroupId ref.fanInEpochRefEpoch]) | ref <- refs]
  let uid = session.userId
      scopes =
        [(UserStream uid, [FanInUserAck uid cid | cid <- clients])]
          <> [(ClientStream uid cid, [FanInClientAck uid cid]) | cid <- clients]
          <> [(TeamStream tid, [FanInTeamAck uid cid tid | cid <- clients]) | tid <- teams]
          <> epochs
          <> [(if domain == localDomain then LocalStream connected else RemoteStream domain connected, [if domain == localDomain then FanInLocalConnectionAck uid connected else FanInRemoteConnectionAck uid domain connected]) | Qualified connected domain <- connections]
      authorized = Map.fromListWith (<>) scopes
  pure (maybe authorized (Map.restrictKeys authorized) selected)
  where
    needs matches = maybe True (any matches) selected
    isTeam TeamStream {} = True
    isTeam _ = False
    isConnection LocalStream {} = True
    isConnection RemoteStream {} = True
    isConnection _ = False
    isEpoch EpochStream {} = True
    isEpoch _ = False

refreshCursors :: (DeliveryConstraints r) => Session -> Map Stream [FanInAckKey] -> Sem r Session
refreshCursors session authorized = do
  states <- for (Map.toList authorized) $ \(key, ackKeys) -> do
    case Map.lookup key session.streams of
      Just state | Set.fromList state.ackKeys == Set.fromList ackKeys -> pure (key, state)
      _ -> do
        headId <- lastId key
        acknowledged <- traverse getFanInAck ackKeys
        boundary <- if any isNothing acknowledged then Just <$> maybe createFanInEmptyCursor pure headId else pure headId
        cursors <- for (zip ackKeys acknowledged) $ \(ackKey, previous) -> case previous of
          Just nid -> pure (Just nid)
          Nothing -> traverse (initializeFanInAck ackKey) boundary
        pure (key, StreamState ackKeys (if null cursors then headId else minimum cursors))
  let streams = Map.fromList states
      eligible =
        Map.filter
          ( \entry -> case (Map.lookup entry.stream streams, Map.lookup entry.stream session.streams) of
              (Just now, Just old) -> now.ackKeys == old.ackKeys
              _ -> False
          )
          session.pending
  gaps <- for (Map.toList streams) $ \(key, state) -> case state.cursor of
    Nothing -> pure False
    Just nid -> do
      headId <- lastId key
      -- Heads outlive event partitions. No head means this stream has never
      -- had an event, so expiration of its empty boundary alone is not a gap.
      if isNothing headId || headId == Just nid
        then pure False
        else do
          eventRetained <- contains key nid
          boundaryRetained <- if eventRetained then pure False else hasFanInEmptyCursor nid
          pure (not (eventRetained || boundaryRetained))
  pure session {streams, pending = eligible, missed = session.missed || or gaps}

fetchStreams :: (DeliveryConstraints r) => Int -> Session -> [Stream] -> Sem r (Session, [FanInServerMessage], Bool)
fetchStreams _ session [] = pure (session, [], False)
fetchStreams capacity session keys@(key : rest)
  | capacity <= 0 = pure (session, [], not (null keys))
  | otherwise = do
      state <- maybe (throw FanInUnknownSession) pure (Map.lookup key session.streams)
      page <- pageAfter key state.cursor (unsafeRange (fromIntegral capacity))
      (sent, events) <- foldM (emit key) (session, []) page.fanInNotifications
      let latest = case reverse page.fanInNotifications of
            n : _ -> Just n.fanInNotificationId
            [] -> state.cursor
          next = sent {streams = Map.insert key state {cursor = latest} sent.streams}
      (final, later, more) <- fetchStreams (capacity - length events) next rest
      pure (final, events <> later, page.fanInNotificationsHaveMore || more)

emit :: (DeliveryConstraints r) => Stream -> (Session, [FanInServerMessage]) -> FanInNotification -> Sem r (Session, [FanInServerMessage])
emit key (session, events) notification = do
  payload <- case A.fromJSON notification.fanInNotificationPayload of
    A.Success payload -> pure payload
    A.Error _ -> throw FanInInvalidStoredPayload
  let tag = session.nextTag
  when (tag == maxBound) $ throw FanInInvalidDeliveryTag
  let event = FanInEvent (EventData (queuedNotification notification.fanInNotificationId payload) tag)
      pending = Map.insert tag (Pending key notification.fanInNotificationId False) session.pending
  pure (session {pending, nextTag = tag + 1}, events <> [event])

acknowledge :: (DeliveryConstraints r) => Domain -> FanInSessionId -> Session -> NE.NonEmpty AckData -> Sem r ()
acknowledge localDomain sid session acks = do
  let (validAcks, invalidAcks) = span (\ack -> ack.deliveryTag > 0 && ack.deliveryTag < session.nextTag) (NE.toList acks)
  unless (session.missed || null validAcks) $ do
    let cumulativeTag = foldl' (\latest ack -> if ack.multiple then max latest ack.deliveryTag else latest) 0 validAcks
        tags = Set.fromList (map (.deliveryTag) validAcks)
        marked = Map.mapWithKey (\tag entry -> entry {acknowledged = entry.acknowledged || tag <= cumulativeTag || Set.member tag tags}) session.pending
        byStream = Map.foldrWithKey (\tag entry -> Map.insertWith (<>) entry.stream [(tag, entry)]) Map.empty marked
        -- Tags are in ascending order within each stream. A later ACK can
        -- mark a delivery without advancing its cursor past an earlier gap.
        prefixes = Map.mapMaybe (NE.nonEmpty . takeWhile (\(_, entry) -> entry.acknowledged)) byStream
    if Map.null prefixes
      then save sid session {pending = marked}
      else do
        authorized <-
          observeDuration fanInAckRefresh $
            observeDuration fanInAckMembership $
              authorizedStreams localDomain (Just (Map.keysSet prefixes)) session
        let stillAuthorized key = case (Map.lookup key session.streams, Map.lookup key authorized) of
              (Just original, Just current) -> Set.fromList original.ackKeys == Set.fromList current
              _ -> False
            (valid, invalid) = Map.partitionWithKey (\key _ -> stillAuthorized key) prefixes
            revoked = Map.keysSet invalid
        remaining <- observeDuration fanInAckPersist (foldM (commitPrefix authorized) marked (Map.toList valid))
        -- A changed set of ACK keys invalidates every delivery for that
        -- stream. If access returns, read again from the durable cursor.
        save sid session {streams = Map.withoutKeys session.streams revoked, pending = Map.filter (\entry -> Set.notMember entry.stream revoked) remaining}
  -- The socket closes on an invalid tag. Preserve durable progress from ACKs
  -- that arrived before it, as in the single-message path.
  unless (null invalidAcks) $ throw FanInInvalidDeliveryTag

commitPrefix :: (Member FanInAckStore r) => Map Stream [FanInAckKey] -> Map Word64 Pending -> (Stream, NE.NonEmpty (Word64, Pending)) -> Sem r (Map Word64 Pending)
commitPrefix authorized entries (key, prefix) = do
  let (_, latest) = NE.last prefix
  for_ (Map.findWithDefault [] key authorized) $ \ackKey -> advanceFanInAck ackKey latest.notificationId
  pure (foldr (Map.delete . fst) entries prefix)

lastId :: (Member FanInNotificationStore r) => Stream -> Sem r (Maybe NotificationId)
lastId = \case
  UserStream uid -> getLastFanInUserNotificationId uid
  ClientStream uid cid -> getLastFanInClientNotificationId uid cid
  TeamStream tid -> getLastFanInTeamNotificationId tid
  EpochStream gid epoch -> getLastFanInEpochNotificationId gid epoch
  LocalStream uid -> getLastFanInLocalConnectionNotificationId uid
  RemoteStream domain uid -> getLastFanInRemoteConnectionNotificationId domain uid

contains :: (Member FanInNotificationStore r) => Stream -> NotificationId -> Sem r Bool
contains key nid = case key of
  UserStream uid -> hasFanInUserNotification uid nid
  ClientStream uid cid -> hasFanInClientNotification uid cid nid
  TeamStream tid -> hasFanInTeamNotification tid nid
  EpochStream gid epoch -> hasFanInEpochNotification gid epoch nid
  LocalStream uid -> hasFanInLocalConnectionNotification uid nid
  RemoteStream domain uid -> hasFanInRemoteConnectionNotification domain uid nid

pageAfter :: (Member FanInNotificationStore r) => Stream -> Maybe NotificationId -> Range 1 10000 Int32 -> Sem r FanInNotificationPage
pageAfter key = case key of
  UserStream uid -> getFanInUserNotificationPage uid
  ClientStream uid cid -> getFanInClientNotificationPage uid cid
  TeamStream tid -> getFanInTeamNotificationPage tid
  EpochStream gid epoch -> getFanInEpochNotificationPage gid epoch
  LocalStream uid -> getFanInLocalConnectionNotificationPage uid
  RemoteStream domain uid -> getFanInRemoteConnectionNotificationPage domain uid

targetAllowed :: Domain -> Map Stream StreamState -> UserId -> FanInTarget -> Bool
targetAllowed localDomain streams uid = \case
  FanInTargetUser target -> uid == target
  FanInTargetUserClients target clients -> uid == target && any (\cid -> Map.member (ClientStream uid cid) streams) clients
  FanInTargetTeam tid -> Map.member (TeamStream tid) streams
  FanInTargetEpoch gid epoch -> Map.member (EpochStream gid epoch) streams
  FanInTargetConnections (Qualified connected domain) -> Map.member (if domain == localDomain then LocalStream connected else RemoteStream domain connected) streams
