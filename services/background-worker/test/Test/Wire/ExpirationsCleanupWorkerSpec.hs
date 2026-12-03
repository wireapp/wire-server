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

import Control.Monad.Trans.State.Strict (State, runState, state)
import Imports
import Test.Hspec
import Test.QuickCheck
import Wire.API.Jobs (ExpirationsJobPayload)
import Wire.ExpirationsCleanupWorker

-- | Simulate a table with the given number of expired rows: each batch deletes
-- up to the requested number of rows. The state is (rows left, batches run).
deleteFromTable :: Int32 -> State (Int64, Int) Int64
deleteFromTable n = state $ \(left, calls) ->
  let !deleted = min left (fromIntegral n)
      !left' = left - deleted
      !calls' = calls + 1
   in (deleted, (left', calls'))

spec :: Spec
spec = describe "ExpirationsCleanupWorker" $ do
  describe "deleteInBatches" $ do
    it "deletes every expired row with the minimal number of batches" $
      -- Bounded generators: at large QuickCheck sizes 'Int64' values span
      -- the whole range, which would mean billions of simulated batches.
      property $
        forAll ((,) <$> chooseInt64 (0, 100_000) <*> (fromIntegral <$> chooseInt (1, 1_000))) $ \(expired, batch) ->
          let (deletedTotal, (left, calls)) = runState (deleteInBatches batch deleteFromTable) (expired, 0)
           in deletedTotal === expired
                .&&. left === 0
                .&&. calls === fromIntegral (expired `div` fromIntegral batch + 1)
    it "does nothing for a non-positive batch size" $
      property $
        forAll ((,) <$> chooseInt64 (0, 100_000) <*> (fromIntegral <$> chooseInt (0, 1_000))) $ \(expired, batch :: Int32) ->
          runState (deleteInBatches (negate batch) deleteFromTable) (expired, 0)
            === (0, (expired, 0))
  describe "cron jobs" $ do
    it "have unique names" $
      let names = map expirationsJobName [minBound .. maxBound :: ExpirationsJobPayload]
       in nub names `shouldBe` names
