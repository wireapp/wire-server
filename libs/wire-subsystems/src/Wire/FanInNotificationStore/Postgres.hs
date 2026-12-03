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

-- | Postgres interpreter for fan-in notification persistence. Pass the dedicated
-- notification database pool explicitly; this never uses the ambient application
-- database pool. The pool is owned by the caller and is not closed here.
module Wire.FanInNotificationStore.Postgres
  ( interpretFanInNotificationStoreToPostgres,
    interpretFanInNotificationStoreWith,
    FanInSessionRunner,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Range (Range, fromRange)
import Data.Vector qualified as V
import Hasql.Pool (UsageError)
import Hasql.Pool.Extended qualified as PG
import Hasql.Session qualified as Session
import Hasql.Statement (Statement)
import Imports
import Polysemy
import Polysemy.Error (Error, throw)
import Wire.API.Notification (NotificationId)
import Wire.FanInNotificationStore
import Wire.FanInNotificationStore.Postgres.Queries
import Wire.Postgres (useWithResetAndRetry)

interpretFanInNotificationStoreToPostgres :: (Member (Embed IO) r, Member (Error UsageError) r, Member (Error FanInNotificationStoreError) r) => PG.Pool -> InterpreterFor FanInNotificationStore r
interpretFanInNotificationStoreToPostgres pool = interpretFanInNotificationStoreWith (useWithResetAndRetry pool)

type FanInSessionRunner = forall a. Session.Session a -> IO (Either UsageError a)

-- | Accepts an already borrowed connection when an append must share a
-- transaction with the wake-up queue.
interpretFanInNotificationStoreWith :: (Member (Embed IO) r, Member (Error UsageError) r, Member (Error FanInNotificationStoreError) r) => FanInSessionRunner -> InterpreterFor FanInNotificationStore r
interpretFanInNotificationStoreWith runSession = interpret $ \case
  AppendFanInUserNotifications rows -> appendNotifications runSession userStatements rows
  GetFanInUserNotificationPage uid cursor pageSize -> readPage runSession userStatements uid cursor pageSize
  GetLastFanInUserNotificationId uid -> execute runSession uid userStatements.selectLast
  HasFanInUserNotification uid nid -> hasNotification runSession userStatements (uid, nid)
  AppendFanInClientNotifications rows -> appendNotifications runSession clientStatements rows
  GetFanInClientNotificationPage uid cid cursor pageSize -> readPage runSession clientStatements (uid, cid) cursor pageSize
  GetLastFanInClientNotificationId uid cid -> execute runSession (uid, cid) clientStatements.selectLast
  HasFanInClientNotification uid cid nid -> hasNotification runSession clientStatements ((uid, cid), nid)
  AppendFanInTeamNotifications rows -> appendNotifications runSession teamStatements rows
  GetFanInTeamNotificationPage tid cursor pageSize -> readPage runSession teamStatements tid cursor pageSize
  GetLastFanInTeamNotificationId tid -> execute runSession tid teamStatements.selectLast
  HasFanInTeamNotification tid nid -> hasNotification runSession teamStatements (tid, nid)
  AppendFanInEpochNotifications rows -> appendNotifications runSession epochStatements rows
  GetFanInEpochNotificationPage gid ep cursor pageSize -> readPage runSession epochStatements (gid, ep) cursor pageSize
  GetLastFanInEpochNotificationId gid ep -> execute runSession (gid, ep) epochStatements.selectLast
  HasFanInEpochNotification gid ep nid -> hasNotification runSession epochStatements ((gid, ep), nid)
  AppendFanInLocalConnectionNotifications rows -> appendNotifications runSession localConnectionStatements rows
  GetFanInLocalConnectionNotificationPage uid cursor pageSize -> readPage runSession localConnectionStatements uid cursor pageSize
  GetLastFanInLocalConnectionNotificationId uid -> execute runSession uid localConnectionStatements.selectLast
  HasFanInLocalConnectionNotification uid nid -> hasNotification runSession localConnectionStatements (uid, nid)
  AppendFanInRemoteConnectionNotifications rows -> appendNotifications runSession remoteConnectionStatements rows
  GetFanInRemoteConnectionNotificationPage domain uid cursor pageSize -> readPage runSession remoteConnectionStatements (domain, uid) cursor pageSize
  GetLastFanInRemoteConnectionNotificationId domain uid -> execute runSession (domain, uid) remoteConnectionStatements.selectLast
  HasFanInRemoteConnectionNotification domain uid nid -> hasNotification runSession remoteConnectionStatements ((domain, uid), nid)

execute :: (Member (Embed IO) r, Member (Error UsageError) r) => FanInSessionRunner -> input -> Statement input output -> Sem r output
execute runSession params stmt = liftIO (runSession (Session.statement params stmt)) >>= either throw pure

-- | Validate the whole batch and derive its partition timestamps before any
-- database access. Identical IDs always target the same primary key.
appendNotifications :: (Member (Embed IO) r, Member (Error UsageError) r, Member (Error FanInNotificationStoreError) r) => FanInSessionRunner -> NotificationStatements key -> NonEmpty (key, FanInNotification) -> Sem r ()
appendNotifications runSession statements rows = do
  prepared <- for (NE.toList rows) $ \(key, notification) -> do
    createdAt <- either throw pure (fanInNotificationCreatedAt notification)
    pure (key, notification, createdAt)
  execute runSession (V.fromList prepared) statements.insertNotifications

readPage :: (Member (Embed IO) r, Member (Error UsageError) r, Member (Error FanInNotificationStoreError) r) => FanInSessionRunner -> NotificationStatements key -> key -> Maybe NotificationId -> Range 1 10000 Int32 -> Sem r FanInNotificationPage
readPage runSession statements key cursor pageSize = do
  let size = fromRange pageSize
  createdAt <- traverse (either throw pure . fanInNotificationIdCreatedAt) cursor
  rows <- execute runSession (key, cursor, createdAt, size + 1) statements.selectPage
  pure $ FanInNotificationPage (V.toList (V.take (fromIntegral size) rows)) (V.length rows > fromIntegral size)

-- | The timestamp restricts an existence check to the notification's partition.
hasNotification :: (Member (Embed IO) r, Member (Error UsageError) r, Member (Error FanInNotificationStoreError) r) => FanInSessionRunner -> NotificationStatements key -> (key, NotificationId) -> Sem r Bool
hasNotification runSession statements (key, nid) = do
  createdAt <- either throw pure (fanInNotificationIdCreatedAt nid)
  execute runSession (key, nid, createdAt) statements.notificationExists
