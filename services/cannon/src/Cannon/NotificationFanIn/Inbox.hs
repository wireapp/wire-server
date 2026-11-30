-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it
-- under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.

module Cannon.NotificationFanIn.Inbox
  ( Inbox,
    maxAckBatchSize,
    newInbox,
    writeMessage,
    finishInbox,
    readInput,
    waitForEnd,
    takeAckBatch,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Imports
import Wire.API.Event.WebSocketProtocol (AckData)
import Wire.API.Notification.FanIn (FanInClientMessage (..))

data Inbox end = Inbox (TBQueue FanInClientMessage) (TMVar end)

maxAckBatchSize :: Int
maxAckBatchSize = 100

newInbox :: IO (Inbox end)
newInbox = Inbox <$> newTBQueueIO (fromIntegral maxAckBatchSize) <*> newEmptyTMVarIO

writeMessage :: Inbox end -> FanInClientMessage -> STM ()
writeMessage (Inbox queue _) = writeTBQueue queue

finishInbox :: Inbox end -> end -> STM ()
finishInbox (Inbox _ end) = putTMVar end

-- Process queued messages before the terminal input.
readInput :: Inbox end -> STM (Either end FanInClientMessage)
readInput inbox@(Inbox queue _) = (Right <$> readTBQueue queue) `orElse` (Left <$> waitForEnd inbox)

waitForEnd :: Inbox end -> STM end
waitForEnd (Inbox _ end) = readTMVar end

-- Drain only ACKs already queued. A full-sync message stays at the head of
-- the queue for the next call to readInput.
takeAckBatch :: Int -> Inbox end -> AckData -> STM (NonEmpty AckData)
takeAckBatch limit (Inbox queue _) first = (first :|) <$> go (limit - 1)
  where
    go n
      | n <= 0 = pure []
      | otherwise =
          tryPeekTBQueue queue >>= \case
            Just (FanInAck ack) -> readTBQueue queue *> ((ack :) <$> go (n - 1))
            _ -> pure []
