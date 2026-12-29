{-# LANGUAGE TemplateHaskell #-}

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

-- | Audit logging (§76 BDSG): emitting audit events.
--
-- Services emit events through this effect, so the transport can change in
-- one place. Emitting is controlled by a server-wide flag ('AuditLogConfig'),
-- which is off by default; see "Wire.AuditLogSubsystem.Interpreter".
module Wire.AuditLogSubsystem
  ( -- * Effect
    AuditLog (..),
    emitAudit,

    -- * Config
    AuditLogConfig (..),
    defaultAuditLogConfig,
  )
where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:?))
import Imports
import Polysemy
import Wire.API.AuditLog.Event (AuditEvent)

data AuditLog m a where
  -- | Emit one audit event. Use @discharge@ instead of calling this directly,
  -- so that events are only built from triggers.
  EmitAudit :: AuditEvent -> AuditLog m ()

makeSem ''AuditLog

-- | Server-wide audit logging config. This is an operator setting, not a team
-- feature: team admins must not be able to switch it off.
--
-- The flag stays off in real environments until the audit consumer runs
-- there; otherwise audit jobs pile up.
newtype AuditLogConfig = AuditLogConfig
  { auditLogEnabled :: Bool
  }
  deriving stock (Eq, Show)

-- | Audit logging is off.
defaultAuditLogConfig :: AuditLogConfig
defaultAuditLogConfig = AuditLogConfig {auditLogEnabled = False}

-- | @{"enabled": true}@. A missing @enabled@ means off.
instance FromJSON AuditLogConfig where
  parseJSON = withObject "AuditLogConfig" $ \o ->
    AuditLogConfig <$> o .:? "enabled" .!= defaultAuditLogConfig.auditLogEnabled
