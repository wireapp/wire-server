-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it
-- under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.

module Test.Cannon.FanInInbox (tests) where

import Cannon.NotificationFanIn.Inbox
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Wire.API.Event.WebSocketProtocol (AckData (..))
import Wire.API.Notification.FanIn (FanInClientMessage (..))

tests :: TestTree
tests =
  testGroup
    "Fan-in ACK inbox"
    [ testCase "takes only ACKs already queued, up to the configured size" $ do
        inbox <- newInbox @()
        let first = AckData 1 False
            second = AckData 2 False
            third = AckData 3 True
        atomically $ mapM_ (writeMessage inbox . FanInAck) [second, third]
        atomically (takeAckBatch 2 inbox first)
          >>= (([first, second] @?=) . toList)
        atomically (readInput inbox) >>= (Right (FanInAck third) @?=)
        atomically ((Just <$> takeAckBatch 32 inbox third) `orElse` pure Nothing)
          >>= (Just [third] @?=) . fmap toList,
      testCase "preserves full-sync and close order" $ do
        inbox <- newInbox
        let first = AckData 1 False
            second = AckData 2 False
        atomically $ do
          mapM_ (writeMessage inbox) [FanInAck first, FanInAckFullSync, FanInAck second]
          finishInbox inbox ()
        atomically (readInput inbox) >>= (Right (FanInAck first) @?=)
        atomically (takeAckBatch 32 inbox first) >>= (([first] @?=) . toList)
        atomically (readInput inbox) >>= (Right FanInAckFullSync @?=)
        atomically (readInput inbox) >>= (Right (FanInAck second) @?=)
        atomically (readInput inbox) >>= (Left () @?=)
    ]
