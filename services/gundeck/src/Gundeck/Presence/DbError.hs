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

module Gundeck.Presence.DbError
  ( PresenceDbError (..),
    presenceDbError,
    renderPresenceDbError,
  )
where

import Data.Text qualified as T
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports

-- | Category of a failed presence query in PostgreSQL. It is what gundeck
-- logs and throws, so it must never carry the text of the underlying
-- 'Pool.UsageError': connection errors embed the database host, port, user
-- and name, and statement errors embed the query parameters (user,
-- connection and client IDs).
data PresenceDbError
  = -- | No pooled connection became available in time.
    PresencePoolAcquisitionTimeout
  | -- | The connection to the database could not be established or was lost.
    PresenceConnectionError
  | -- | A statement failed; carries the SQLSTATE code when there is one.
    PresenceSessionError (Maybe Text)
  deriving stock (Eq, Show)

instance Exception PresenceDbError where
  displayException = T.unpack . renderPresenceDbError

-- | Map a pool usage error to its category, dropping all details except a
-- well-formed SQLSTATE code (five ASCII upper-case letters or digits).
presenceDbError :: Pool.UsageError -> PresenceDbError
presenceDbError = \case
  Pool.AcquisitionTimeoutUsageError -> PresencePoolAcquisitionTimeout
  Pool.ConnectionError _ -> PresenceConnectionError
  Pool.SessionError (HasqlErrors.ConnectionSessionError _) -> PresenceConnectionError
  Pool.SessionError err -> PresenceSessionError (mfilter isSqlState (HasqlErrors.toSqlState err))
  where
    isSqlState code = T.length code == 5 && T.all (\c -> isAsciiUpper c || isDigit c) code

-- | Short, detail-free description of a failed presence query.
renderPresenceDbError :: PresenceDbError -> Text
renderPresenceDbError = \case
  PresencePoolAcquisitionTimeout -> "presence database error: connection pool acquisition timeout"
  PresenceConnectionError -> "presence database error: connection error"
  PresenceSessionError (Just code) -> "presence database error: session error (SQLSTATE " <> code <> ")"
  PresenceSessionError Nothing -> "presence database error: session error"
