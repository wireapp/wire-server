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
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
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
           in n >= 1 && n <= current
    ]
