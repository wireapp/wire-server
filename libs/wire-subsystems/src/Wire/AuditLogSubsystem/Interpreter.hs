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
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.AuditLogSubsystem.Interpreter
  ( runAuditLogWithConfig,
    discardAuditLog,
  )
where

import Imports
import Polysemy
import Wire.AuditLogSubsystem

-- | Applies the server-wide flag: while audit logging is off, every event is
-- discarded and the given interpreter is never used. This is the only place
-- that checks the flag.
runAuditLogWithConfig ::
  AuditLogConfig ->
  -- | The interpreter to use while audit logging is on.
  InterpreterFor AuditLog r ->
  InterpreterFor AuditLog r
runAuditLogWithConfig cfg enabledInterpreter
  | cfg.auditLogEnabled = enabledInterpreter
  | otherwise = discardAuditLog

-- | Discards every event.
discardAuditLog :: InterpreterFor AuditLog r
discardAuditLog = interpret $ \case
  EmitAudit _ -> pure ()
