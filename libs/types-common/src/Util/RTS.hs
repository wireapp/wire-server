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

module Util.RTS
  ( limitCapabilitiesToCPUQuota,
    capabilitiesForQuota,
    CPUQuota (..),
  )
where

import Control.Exception (evaluate)
import GHC.Conc (getNumCapabilities, setNumCapabilities)
import Imports
import System.CGroup.Types (CPUQuota (..))
import System.CGroup.V1.CPU qualified as V1
import System.CGroup.V2.CPU qualified as V2
import UnliftIO.Exception (tryAny)

-- | Lower the number of RTS capabilities to the CPU quota of the current cgroup
-- (e.g. the CPU limit of a Kubernetes pod), which GHC's @-N@ ignores.
--
-- This never raises the number of capabilities, so an explicit @+RTS -N\<k\>@
-- below the quota is kept. If there is no quota, or it cannot be read (e.g. on
-- macOS), nothing changes.
--
-- 'Control.Concurrent.CGroup.initRTSThreads' is not used because it overrides
-- @-N\<k\>@ even if there is no quota.
limitCapabilitiesToCPUQuota :: IO ()
limitCapabilitiesToCPUQuota = do
  current <- getNumCapabilities
  let target readQuota = tryAny $ evaluate . capabilitiesForQuota current =<< readQuota
  wanted <-
    target V1.getProcessCPUQuota >>= \case
      Right n -> pure n
      Left _ -> fromRight current <$> target V2.getProcessEffectiveCPUQuota
  when (wanted < current) $ setNumCapabilities wanted

-- | The number of capabilities to use, given the current number and the CPU
-- quota. Fractional quotas are rounded down to avoid CPU throttling, but the
-- result is always at least 1.
capabilitiesForQuota :: Int -> CPUQuota -> Int
capabilitiesForQuota current = \case
  NoQuota -> current
  CPUQuota quota -> max 1 (min current (floor quota))
