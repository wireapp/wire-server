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

module Wire.UsageErrorRedaction
  ( CleanupFailure (..),
    classifyUsageError,
    renderCleanupFailure,
    cleanupFailedMessage,
    redactUsageError,
  )
where

import Data.Text qualified as T
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports

-- | Category of a failed database operation. It is what background-worker
-- logs and what Arbiter stores as a job's last error, so it must never carry
-- the text of the underlying database error: connection errors embed the
-- host, port, user and database name, and server errors may embed row data.
data CleanupFailure
  = -- | No pooled connection became available in time.
    PoolAcquisitionTimeout
  | -- | The connection to the database could not be established or was lost.
    ConnectionFailure
  | -- | A statement failed; carries the SQLSTATE code when there is one.
    SessionFailure (Maybe Text)
  deriving stock (Eq, Show)

-- | Map a pool usage error to its category, dropping all details except a
-- well-formed SQLSTATE code (five ASCII upper-case letters or digits).
classifyUsageError :: Pool.UsageError -> CleanupFailure
classifyUsageError = \case
  Pool.AcquisitionTimeoutUsageError -> PoolAcquisitionTimeout
  Pool.ConnectionError _ -> ConnectionFailure
  Pool.SessionError (HasqlErrors.ConnectionSessionError _) -> ConnectionFailure
  Pool.SessionError err -> SessionFailure (mfilter isSqlState (HasqlErrors.toSqlState err))
  where
    isSqlState code = T.length code == 5 && T.all (\c -> isAsciiUpper c || isDigit c) code

-- | Short, detail-free description of a database failure.
renderCleanupFailure :: CleanupFailure -> Text
renderCleanupFailure = \case
  PoolAcquisitionTimeout -> "connection pool acquisition timeout"
  ConnectionFailure -> "connection error"
  SessionFailure (Just code) -> "session error (SQLSTATE " <> code <> ")"
  SessionFailure Nothing -> "session error"

-- | Message of the exception that makes Arbiter retry a failed expirations
-- cleanup.
cleanupFailedMessage :: CleanupFailure -> Text
cleanupFailedMessage failure = "expirations cleanup failed: " <> renderCleanupFailure failure

-- | Detail-free error text of a pool usage error, for jobs that report their
-- failures as text (logged, and stored by the job queue for retries).
redactUsageError :: Pool.UsageError -> Text
redactUsageError err = "database error: " <> renderCleanupFailure (classifyUsageError err)
