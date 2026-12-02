-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option)
-- any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
-- FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
-- details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.FanInWakeupQueue
  ( FanInWakeupJob (..),
    FanInWakeupRegistry,
    fanInWakeupEnv,
    migrateFanInWakeupQueue,
    withFanInWakeups,
  )
where

import Arbiter.Core qualified as Arbiter
import Control.Exception (catch, throwIO)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bifunctor (first)
import Data.List.NonEmpty qualified as NE
import Data.Proxy (Proxy (..))
import Data.Secret (SecretText)
import GHC.Generics (Generically (..))
import Hasql.Connection qualified as Connection
import Hasql.Pool qualified as Pool
import Hasql.Pool.Extended qualified as PG
import Imports
import System.IO.Error (userError)
import Wire.API.Notification.FanIn
import Wire.FanInNotificationStore.Postgres (FanInSessionRunner)
import Wire.JobSubsystem.ArbiterAdapter
import Wire.JobSubsystem.Migrations (runRegistryMigrations)

newtype FanInWakeupJob = FanInWakeupJob {targets :: NE.NonEmpty FanInTarget}
  deriving stock (Generic)
  deriving (FromJSON, ToJSON) via Generically FanInWakeupJob

type FanInWakeupRegistry = '[Arbiter.Queue "wakeups" FanInWakeupJob]

fanInWakeupSchema :: Text
fanInWakeupSchema = "fan_in_jobs"

fanInWakeupEnv :: PG.Pool -> WireArbiterEnv
fanInWakeupEnv = mkNewWireArbiterEnv fanInWakeupSchema

migrateFanInWakeupQueue :: SecretText -> IO ()
migrateFanInWakeupQueue connStr =
  runRegistryMigrations (Proxy @FanInWakeupRegistry) connStr fanInWakeupSchema (const (pure ()))

-- | Run the append and enqueue on the same PostgreSQL connection. The caller
-- throws any validation or store error before we enqueue, so both roll back.
withFanInWakeups :: PG.Pool -> [FanInPush] -> (FanInSessionRunner -> IO a) -> IO a
withFanInWakeups pool pushes append =
  flip catch (\(_ :: Arbiter.InternalException) -> throwIO (userError "Notification wake-up queue database error")) $
    runWireArbiter env $
      withPoolConnection pool $ \conn ->
        runWireArbiter env $ beginCommitOrRollback conn $ do
          result <- liftIO $ append $ fmap (first Pool.SessionError) . Connection.use conn
          for_ pushes $ \push ->
            for_ (NE.nonEmpty (filter hasWakeup (NE.toList push.targets))) $ \targets ->
              void $
                Arbiter.insertJob @FanInWakeupJob @(WireArbiter FanInWakeupRegistry) $
                  Arbiter.defaultJob (FanInWakeupJob targets)
                    & Arbiter.setMaxAttempts (Just 5)
          pure result
  where
    env = fanInWakeupEnv pool
    -- Connection streams need reverse membership resolution before the
    -- worker can discover their online recipients.
    hasWakeup FanInTargetConnections {} = False
    hasWakeup _ = True
