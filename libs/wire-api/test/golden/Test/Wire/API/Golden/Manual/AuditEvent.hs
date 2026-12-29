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

-- | Golden tests for the versioned audit event format. All values are
-- synthetic.
module Test.Wire.API.Golden.Manual.AuditEvent where

import Data.Id
import Data.Json.Util (UTCTimeMillis, readUTCTimeMillis)
import Data.UUID qualified as UUID
import Imports
import Wire.API.AuditLog.Event
import Wire.API.Team.Role (Role (..))

uuid :: String -> UUID.UUID
uuid = fromJust . UUID.fromString

teamId :: TeamId
teamId = Id $ uuid "00000000-0000-0000-0000-00000000a001"

subjectUserId :: UserId
subjectUserId = Id $ uuid "00000000-0000-0000-0000-00000000a002"

adminUserId :: UserId
adminUserId = Id $ uuid "00000000-0000-0000-0000-00000000a003"

timestamp :: UTCTimeMillis
timestamp = fromJust $ readUTCTimeMillis "2026-12-07T10:15:30.123Z"

baseEvent :: AuditEvent
baseEvent =
  AuditEvent
    { auditEventId = AuditEventId $ uuid "00000000-0000-0000-0000-00000000e001",
      auditEventVersion = AuditV1,
      auditEventTimestamp = timestamp,
      auditEventType = EventUpdate,
      auditEventOutcome = OutcomeSuccess,
      auditEventDatapoint = "team.member.role",
      auditEventSubject = SubjectUser subjectUserId (Just teamId),
      auditEventActor = Actor ActorTeamAdmin (Just (idToText adminUserId)),
      auditEventSource = Source SourcePublicApi "galley",
      auditEventRequestId = RequestId "golden-audit-request",
      auditEventEmitter = Emitter "galley-instance-1" 18234,
      auditEventChanges = Just [RoleChanged RoleMember RoleAdmin],
      auditEventDisclosure = Nothing,
      auditEventJustification = Nothing,
      auditEventFailure = Nothing,
      auditEventParentId = Nothing
    }

-- | UPDATE by a team admin: role change.
testObject_AuditEvent_1 :: AuditEvent
testObject_AuditEvent_1 = baseEvent

-- | DISCLOSURE through SCIM, caused by a parent event, subject is a team.
testObject_AuditEvent_2 :: AuditEvent
testObject_AuditEvent_2 =
  baseEvent
    { auditEventId = AuditEventId $ uuid "00000000-0000-0000-0000-00000000e002",
      auditEventType = EventDisclosure,
      auditEventDatapoint = "team.members",
      auditEventSubject = SubjectTeam teamId,
      auditEventActor = Actor ActorTeamAdmin (Just "00000000-0000-0000-0000-00000000b001"),
      auditEventSource = Source SourceScim "spar",
      auditEventEmitter = Emitter "spar-instance-1" 42,
      auditEventChanges = Nothing,
      auditEventDisclosure = Just (Disclosure "scim-client" "team.members"),
      auditEventParentId = Just (AuditEventId $ uuid "00000000-0000-0000-0000-00000000e001")
    }

-- | FAILED, through an internal endpoint (no actor ID).
testObject_AuditEvent_3 :: AuditEvent
testObject_AuditEvent_3 =
  baseEvent
    { auditEventId = AuditEventId $ uuid "00000000-0000-0000-0000-00000000e003",
      auditEventType = EventFailed,
      auditEventOutcome = OutcomeFailure,
      auditEventActor = Actor ActorInternalApi Nothing,
      auditEventSource = Source SourceInternalApi "galley",
      auditEventChanges = Nothing,
      auditEventFailure = Just (Failure "permission_denied")
    }

-- | READ by Wire support, with a justification.
testObject_AuditEvent_4 :: AuditEvent
testObject_AuditEvent_4 =
  baseEvent
    { auditEventId = AuditEventId $ uuid "00000000-0000-0000-0000-00000000e004",
      auditEventType = EventRead,
      auditEventDatapoint = "user.account",
      auditEventSubject = SubjectUser subjectUserId Nothing,
      auditEventActor = Actor ActorWireSupport (Just "operator-1"),
      auditEventSource = Source SourceStern "brig",
      auditEventChanges = Nothing,
      auditEventJustification = Just (Justification "support-ticket")
    }
