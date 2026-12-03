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

module Main where

import Cannon.NotificationFanIn qualified as FanIn
import Data.Metrics.Servant (routesToPaths)
import Data.Metrics.Test (pathsConsistencyCheck)
import Data.Metrics.Types (treeLookup)
import Imports
import Test.Cannon.Dict qualified as D
import Test.Cannon.FanInInbox qualified as FanInInbox
import Test.Cannon.Options qualified as Options
import Test.Tasty
import Test.Tasty.HUnit
import Wire.API.Notification.FanIn (FanInServerMessage (FanInSynchronization))
import Wire.API.Routes.Internal.Cannon qualified as Internal
import Wire.API.Routes.Public.Cannon (CannonAPI)
import Wire.API.Routes.Version (SpecialiseToVersion, Version (V20))

main :: IO ()
main =
  defaultMain $
    testGroup
      "Tests"
      [ testCase "sitemap" $
          assertEqual
            "inconcistent sitemap"
            mempty
            (pathsConsistencyCheck $ routesToPaths @Internal.API),
        testCase "fan-in and classic notification routes in API v20" $ do
          let paths = routesToPaths @(SpecialiseToVersion 'V20 CannonAPI)
          treeLookup paths ["events"] @?= Just "/events"
          treeLookup paths ["await"] @?= Just "/await",
        testCase "fan-in backlog metrics retain merged triggers and the earliest wake-up" $ do
          let requested = FanIn.queueRead FanIn.ReadAfterAck Nothing Nothing
              woken = FanIn.queueRead FanIn.ReadWakeup (Just 2) (Just requested)
              merged = FanIn.queueRead FanIn.ReadWakeup (Just 1) (Just woken)
          FanIn.readWakeupAt merged @?= Just 1
          FanIn.readMetricLabels merged 0 [] @?= ("ack+wakeup", "empty")
          FanIn.readMetricLabels merged 0 [FanInSynchronization] @?= ("ack+wakeup", "control")
          FanIn.readMetricLabels merged 1 [FanInSynchronization] @?= ("ack+wakeup", "events"),
        Options.tests,
        FanInInbox.tests,
        D.tests
      ]
