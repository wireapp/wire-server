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
    limitCapabilitiesWith,
    capabilitiesForQuota,
    capabilitiesGauge,
    CPUQuota (..),
  )
where

import Control.Exception (evaluate)
import GHC.Conc (getNumCapabilities, setNumCapabilities)
import Imports
import Prometheus qualified as Prom
import System.CGroup.Types (CPUQuota (..))
import System.CGroup.V1.CPU qualified as V1
import System.CGroup.V2.CPU qualified as V2
import System.Logger (Logger)
import System.Logger qualified as Log
import UnliftIO.Exception (tryAny)

-- | Lower the number of RTS capabilities to the CPU quota of the current cgroup
-- (e.g. the CPU limit of a Kubernetes pod), which GHC's @-N@ ignores.
--
-- This never raises the number of capabilities, so an explicit @+RTS -N\<k\>@
-- below the quota is kept. If there is no quota, or it cannot be read (e.g. on
-- macOS), nothing changes.
--
-- The resulting number is logged and exported as 'capabilitiesGauge'.
--
-- 'Control.Concurrent.CGroup.initRTSThreads' is not used because it overrides
-- @-N\<k\>@ even if there is no quota.
limitCapabilitiesToCPUQuota :: Logger -> IO ()
limitCapabilitiesToCPUQuota =
  limitCapabilitiesWith V1.getProcessCPUQuota V2.getProcessEffectiveCPUQuota

-- | 'limitCapabilitiesToCPUQuota' with the given actions to read the cgroup v1
-- and v2 quotas. The second one is only used if the first one fails.
limitCapabilitiesWith :: IO CPUQuota -> IO CPUQuota -> Logger -> IO ()
limitCapabilitiesWith readV1 readV2 logger = do
  current <- getNumCapabilities
  let target readQuota = tryAny $ evaluate . capabilitiesForQuota current =<< readQuota
      apply wanted = do
        when (wanted < current) $ setNumCapabilities wanted
        Log.info logger $
          Log.msg (Log.val "Set the number of RTS capabilities from the CPU quota")
            . Log.field "previous_capabilities" current
            . Log.field "capabilities" wanted
  target readV1 >>= \case
    Right wanted -> apply wanted
    Left errorV1 ->
      target readV2 >>= \case
        Right wanted -> apply wanted
        Left errorV2 ->
          Log.warn logger $
            Log.msg (Log.val "Could not read the CPU quota, keeping the number of RTS capabilities")
              . Log.field "capabilities" current
              . Log.field "cgroup_v1_error" (displayException errorV1)
              . Log.field "cgroup_v2_error" (displayException errorV2)
  Prom.setGauge capabilitiesGauge . fromIntegral =<< getNumCapabilities

{-# NOINLINE capabilitiesGauge #-}
capabilitiesGauge :: Prom.Gauge
capabilitiesGauge =
  Prom.unsafeRegister . Prom.gauge $
    Prom.Info
      { Prom.metricName = "rts_capabilities",
        Prom.metricHelp = "Number of RTS capabilities (CPU cores) used by the service"
      }

-- | The number of capabilities to use, given the current number and the CPU
-- quota. Fractional quotas are rounded down to avoid CPU throttling, but the
-- result is always at least 1.
capabilitiesForQuota :: Int -> CPUQuota -> Int
capabilitiesForQuota current = \case
  NoQuota -> current
  CPUQuota quota -> max 1 (min current (floor quota))
