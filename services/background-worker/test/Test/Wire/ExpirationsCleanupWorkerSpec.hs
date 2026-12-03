{-# OPTIONS_GHC -Wno-deprecations #-}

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

module Test.Wire.ExpirationsCleanupWorkerSpec (spec) where

import Imports
import Test.Hspec
import Wire.ExpirationsCleanupWorker

spec :: Spec
spec = describe "ExpirationsCleanupWorker" $ do
  describe "cron jobs" $ do
    it "have valid schedules" $
      for_ [minBound .. maxBound :: ExpirationsJob] $ \job ->
        isRight (expirationsCronJob job) `shouldBe` True
    -- Cron job names must be unique across all queues, as Arbiter keys cron
    -- schedules by name.
    it "have unique names across queues" $
      let names = "meetings-cleanup" : map expirationsJobName [minBound .. maxBound :: ExpirationsJob]
       in nub names `shouldBe` names

  describe "expirationsJobBatchSize" $ do
    it "deletes 50000 rows per run for notifications and their payloads" $
      for_ [ExpireNotifications, ExpireNotificationPayloads] $ \job ->
        expirationsJobBatchSize job `shouldBe` 50000
    it "defaults to 10000 rows per run for every other job" $
      for_ [minBound .. maxBound :: ExpirationsJob] $ \job ->
        unless (job `elem` [ExpireNotifications, ExpireNotificationPayloads]) $
          expirationsJobBatchSize job `shouldBe` 10000
    it "is positive for every job" $
      for_ [minBound .. maxBound :: ExpirationsJob] $ \job ->
        expirationsJobBatchSize job `shouldSatisfy` (> 0)

  describe "expirationsJobForGroupKey" $ do
    it "recognizes the group key of every cron job" $
      for_ [minBound .. maxBound :: ExpirationsJob] $ \job ->
        expirationsJobForGroupKey (expirationsJobName job) `shouldBe` Just job
    it "rejects an unknown or missing group key" $ do
      expirationsJobForGroupKey "expire-nothing" `shouldBe` Nothing
      expirationsJobForGroupKey mempty `shouldBe` Nothing
