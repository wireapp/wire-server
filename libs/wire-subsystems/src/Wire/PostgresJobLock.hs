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

module Wire.PostgresJobLock (withJobLock) where

import Control.Exception qualified as E
import Data.Hashable qualified as Hashable
import Hasql.Pool (Pool, use)
import Hasql.Session qualified as Session
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Imports

-- | Run a periodic job unless a replica sharing the database already runs it.
-- Returns 'Nothing' if the lock is taken.  The session-level advisory lock is
-- held on a pooled connection for the duration of the job: it is released
-- explicitly (also on exceptions) before the connection goes back to the
-- pool, and by postgres if the process dies.
withJobLock :: Pool -> String -> IO a -> IO (Maybe a)
withJobLock pool jobName job = do
  let lockId = fromIntegral (Hashable.hash ("wire-job-lock:" <> jobName))
  result <- use pool $ do
    locked <- Session.statement lockId tryLock
    if not locked
      then pure Nothing
      else do
        jobResult <- liftIO (E.try @E.SomeException job)
        Session.statement lockId unlock
        pure (Just jobResult)
  case result of
    Left usageError -> E.throwIO . userError $ "job lock: " <> show usageError
    Right Nothing -> pure Nothing
    Right (Just jobResult) -> either E.throwIO (pure . Just) jobResult
  where
    tryLock :: Hasql.Statement Int64 Bool
    tryLock = [singletonStatement|SELECT (pg_try_advisory_lock($1 :: bigint) :: bool)|]

    unlock :: Hasql.Statement Int64 ()
    unlock = [resultlessStatement|SELECT (1 :: integer) FROM (SELECT pg_advisory_unlock($1 :: bigint)) AS t|]
