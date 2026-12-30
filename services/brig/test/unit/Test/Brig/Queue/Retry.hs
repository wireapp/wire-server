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

module Test.Brig.Queue.Retry (tests) where

import Brig.Options (InternalEventsOpts (..))
import Brig.Queue.Retry
import Data.Aeson (eitherDecode)
import Data.Misc (Duration (..))
import Imports
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Brig.Queue.Retry"
    [ testCase "default budget is 30 minutes" $
        budget "" @?= Right (Duration 1800),
      testCase "parse durations" $ do
        budget ",\"retryBudget\":\"30m\"" @?= Right (Duration 1800)
        budget ",\"retryBudget\":\"5s\"" @?= Right (Duration 5)
        budget ",\"retryBudget\":\"1500ms\"" @?= Right (Duration 1.5)
        budget ",\"retryBudget\":\"14d\"" @?= Right (Duration 1209600),
      testCase "round fractional budgets up to SQS seconds" $
        decide (Duration 1.5) 2500 DecodeFailure (Just "1000") (Just "2") @?= Failed 1500 2 (RetryBetween 1 1),
      testCase "reject budgets outside SQS retention bounds" $
        for_ ["0", "1800", "\"0s\"", "\"999ms\"", "\"15d\"", "\"5\""] $ \n ->
          assertBool "invalid budget" (isLeft (budget (",\"retryBudget\":" <> n))),
      testCase "success always acknowledges, even without attributes" $
        decide (Duration 5) 6000 Success Nothing Nothing @?= Acknowledge,
      testCase "failures share a deadline based on first delivery" $
        for_ [DecodeFailure, CallbackFailure] $ \failure -> do
          let at now = decide (Duration 5) now failure (Just "1000") (Just "3")
          at 5999 @?= Failed 4999 3 (RetryBetween 1 1)
          at 6000 @?= Failed 5000 3 Exhausted
          at 6001 @?= Failed 5001 3 Exhausted,
      testCase "equal jitter, exponential growth and saturation before exponentiation" $ do
        let attempt n = decide (Duration 1800) 1000 CallbackFailure (Just "1000") (Just n)
        attempt "1" @?= Failed 0 1 (RetryBetween 1 1)
        attempt "2" @?= Failed 0 2 (RetryBetween 1 2)
        attempt "3" @?= Failed 0 3 (RetryBetween 2 4)
        attempt "9" @?= Failed 0 9 (RetryBetween 128 256)
        attempt "10" @?= Failed 0 10 (RetryBetween 150 300)
        attempt "9999999999" @?= Failed 0 9999999999 (RetryBetween 150 300),
      testCase "remaining fractional seconds round up" $
        decide (Duration 5) 4999 DecodeFailure (Just "1000") (Just "10") @?= Failed 3999 10 (RetryBetween 1 2),
      testCase "bad metadata never authorizes deletion" $ do
        let failed = decide (Duration 5) 6000 DecodeFailure
        for_ [Nothing, Just "", Just "0", Just "-1", Just "2ms", Just "1.2"] $ \bad -> do
          failed bad (Just "1") @?= InvalidMetadata
          failed (Just "1000") bad @?= InvalidMetadata
        failed (Just "6001") (Just "1") @?= InvalidMetadata
    ]
  where
    budget extra = do
      opts <- eitherDecode @InternalEventsOpts ("{\"queueType\":\"sqs\",\"queueName\":\"test\"" <> extra <> "}")
      pure opts.retryBudget
