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

module Test.Util.RTS
  ( tests,
  )
where

import Data.Ratio ((%))
import GHC.Conc (getNumCapabilities, setNumCapabilities)
import Imports
import Prometheus (getGauge)
import System.Logger qualified as Log
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import UnliftIO.Exception (bracket)
import UnliftIO.Temporary (withSystemTempDirectory)
import Util.RTS

tests :: TestTree
tests =
  testGroup
    "Util.RTS"
    [ testCase "keeps the current number without a quota" $
        capabilitiesForQuota 8 NoQuota @?= 8,
      testCase "uses at least one capability" $
        capabilitiesForQuota 8 (CPUQuota (1 % 2)) @?= 1,
      testCase "rounds fractional quotas down" $
        capabilitiesForQuota 8 (CPUQuota (3 % 2)) @?= 1,
      testCase "uses the quota if it is lower than the current number" $
        capabilitiesForQuota 8 (CPUQuota 4) @?= 4,
      testCase "never raises the current number" $
        capabilitiesForQuota 8 (CPUQuota 16) @?= 8,
      testCase "keeps an explicit -N1" $
        capabilitiesForQuota 1 (CPUQuota 4) @?= 1,
      testProperty "stays between 1 and the current number" $
        \(Positive current) (NonNegative quota) (Positive period) ->
          let n = capabilitiesForQuota current (CPUQuota (quota % period))
           in n >= 1 && n <= current,
      testCase "applies, logs and exports the number of capabilities" $
        bracket getNumCapabilities setNumCapabilities $ \_ -> do
          setNumCapabilities 2

          fallbackLogs <- logsOf $ limitCapabilitiesWith (fail "no v1") (fail "no v2")
          assertCapabilities 2
          for_ ["no v1", "no v2", "keeping the number"] $ \expected ->
            assertBool (expected <> " is logged") (expected `isInfixOf` fallbackLogs)

          void . logsOf $ limitCapabilitiesWith (pure NoQuota) (fail "unused")
          assertCapabilities 2

          limitLogs <- logsOf $ limitCapabilitiesWith (fail "no v1") (pure (CPUQuota 1))
          assertCapabilities 1
          assertBool "the limit is logged" ("previous_capabilities" `isInfixOf` limitLogs)
    ]

assertCapabilities :: Int -> Assertion
assertCapabilities expected = do
  getNumCapabilities >>= (@?= expected)
  getGauge capabilitiesGauge >>= (@?= fromIntegral expected)

logsOf :: (Log.Logger -> IO ()) -> IO String
logsOf action =
  withSystemTempDirectory "rts-logs" $ \dir -> do
    let path = dir <> "/log"
    bracket (Log.new $ Log.setOutput (Log.Path path) Log.defSettings) Log.close action
    logs <- readFile path
    length logs `seq` pure logs
