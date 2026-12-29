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

    -- * Triggers and discharge
    newTrigger,
    DischargeInfo (..),
    discharge,

    -- * Config
    AuditLogConfig (..),
    defaultAuditLogConfig,
  )
where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:?))
import Data.Id (RequestId)
import Data.Json.Util (toUTCTimeMillis)
import Imports
import Polysemy
import Wire.API.AuditLog.Actor
import Wire.API.AuditLog.Event
import Wire.API.AuditLog.Trigger
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.Sem.Random (Random)
import Wire.Sem.Random qualified as Random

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

--------------------------------------------------------------------------------
-- Triggers and discharge

-- | Builds a trigger with a fresh event ID. Call it once, at the handler
-- boundary, and never inside a transaction that may be retried: the event ID
-- must stay the same across retries, so the audit consumer can dedup.
newTrigger ::
  (Member Random r) =>
  ActorContext o ->
  RequestId ->
  -- | The parent event, if this event is caused by another one.
  Maybe AuditEventId ->
  Sem r (Trigger o e)
newTrigger actor rid parent = do
  eid <- AuditEventId <$> Random.uuid
  pure
    Trigger
      { triggerEventId = eid,
        triggerActor = actor,
        triggerRequestId = rid,
        triggerParent = parent
      }

-- | What is only known when the event happens.
data DischargeInfo (e :: EventKind) = DischargeInfo
  { -- | Whose data was touched.
    dischargeSubject :: Subject,
    dischargeDetails :: Details e,
    -- | The emitting service, e.g. @galley@.
    dischargeService :: Text,
    -- | Supplied by the caller; how instance and sequence number are assigned
    -- is not decided here.
    dischargeEmitter :: Emitter
  }
  deriving stock (Eq, Show)

-- | Turns a trigger into one audit event and emits it. Call it after the
-- change succeeded. Emits nothing if the actor is not logged (e.g. a user
-- acting on their own data).
discharge ::
  forall o e r.
  (KnownEventKind e, Member AuditLog r, Member Now r) =>
  Trigger o e ->
  DischargeInfo e ->
  Sem r ()
discharge trigger info =
  case classifyActor trigger.triggerActor info.dischargeSubject of
    NotLogged -> pure ()
    Logged actor -> do
      now <- Now.get
      emitAudit
        AuditEvent
          { auditEventId = trigger.triggerEventId,
            auditEventVersion = AuditV1,
            auditEventTimestamp = toUTCTimeMillis now,
            auditEventType = eventKindType @e,
            auditEventOutcome = OutcomeSuccess,
            auditEventDatapoint = eventKindDatapoint @e,
            auditEventSubject = info.dischargeSubject,
            auditEventActor = actor,
            auditEventSource = Source (actorContextComponent trigger.triggerActor) info.dischargeService,
            auditEventRequestId = trigger.triggerRequestId,
            auditEventEmitter = info.dischargeEmitter,
            auditEventChanges = detailsChanges info.dischargeDetails,
            auditEventDisclosure = Nothing,
            auditEventJustification = actorContextJustification trigger.triggerActor,
            auditEventFailure = Nothing,
            auditEventParentId = trigger.triggerParent
          }
