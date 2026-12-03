-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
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

module Test.Wire.TeamNotificationsCleanupWorkerSpec (spec) where

import Data.Aeson qualified as Aeson
import Imports
import Test.Hspec
import Wire.API.Jobs
import Wire.TeamNotificationsCleanupWorker

spec :: Spec
spec = describe "TeamNotificationsCleanupWorker" $ do
  it "has a valid cron schedule" $
    teamNotificationsExpireCronSchedule `shouldSatisfy` isRight
  it "round-trips its job payload through the conversations queue encoding" $ do
    let payload = TeamNotificationsExpire TeamNotificationsExpireJob
    Aeson.decode (Aeson.encode payload) `shouldBe` Just payload
