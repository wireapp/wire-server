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

module Test.Wire.API.AuditLog.Event (tests) where

import Data.Aeson (Value (..), eitherDecode, encode, object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Id
import Data.Json.Util (toUTCTimeMillis)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.UUID qualified as UUID
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import Wire.API.AuditLog.Event
import Wire.API.Team.Role (Role (..))

tests :: TestTree
tests =
  testGroup
    "AuditLog.Event"
    [ testCase "a valid event decodes" $
        decodeEvent (toJSON validEvent) @?= Right validEvent,
      testCase "audit_v other than 1 is rejected" $
        assertRejected (setField "audit_v" (Number 2) (toJSON validEvent)),
      testCase "UPDATE without changes is rejected" $
        assertRejected (setField "changes" Null (toJSON validEvent)),
      testCase "UPDATE with empty changes is rejected" $
        assertRejected (setField "changes" (toJSON ([] :: [Value])) (toJSON validEvent)),
      testCase "DISCLOSURE without disclosure is rejected" $
        assertRejected (toJSON validEvent {auditEventType = EventDisclosure}),
      testCase "FAILED without failure is rejected" $
        assertRejected (toJSON validEvent {auditEventType = EventFailed}),
      testCase "READ by wire_support without justification is rejected" $
        assertRejected
          ( toJSON
              validEvent
                { auditEventType = EventRead,
                  auditEventChanges = Nothing,
                  auditEventActor = Actor ActorWireSupport (Just "operator-1")
                }
          ),
      testCase "a role change is encoded as {field, before, after}" $
        toJSON (RoleChanged RoleMember RoleAdmin)
          @?= object ["field" .= ("role" :: Text), "before" .= ("member" :: Text), "after" .= ("admin" :: Text)],
      testCase "optional fields are encoded as null" $
        for_ ["disclosure", "justification", "failure", "parent_event_id"] $ \k ->
          lookupField k (toJSON validEvent) @?= Just Null,
      testProperty "generated events are valid" $ \(ev :: AuditEvent) ->
        validateAuditEvent ev == Right ev
    ]

validEvent :: AuditEvent
validEvent =
  AuditEvent
    { auditEventId = AuditEventId UUID.nil,
      auditEventVersion = AuditV1,
      auditEventTimestamp = toUTCTimeMillis (posixSecondsToUTCTime 0),
      auditEventType = EventUpdate,
      auditEventOutcome = OutcomeSuccess,
      auditEventDatapoint = "team.member.role",
      auditEventSubject = SubjectUser (Id UUID.nil) Nothing,
      auditEventActor = Actor ActorTeamAdmin (Just "actor-1"),
      auditEventSource = Source SourcePublicApi "galley",
      auditEventRequestId = RequestId "test-request",
      auditEventEmitter = Emitter "instance-1" 1,
      auditEventChanges = Just [RoleChanged RoleMember RoleAdmin],
      auditEventDisclosure = Nothing,
      auditEventJustification = Nothing,
      auditEventFailure = Nothing,
      auditEventParentId = Nothing
    }

decodeEvent :: Value -> Either String AuditEvent
decodeEvent = eitherDecode . encode

assertRejected :: Value -> Assertion
assertRejected v = case decodeEvent v of
  Left _ -> pure ()
  Right ev -> assertFailure $ "expected the event to be rejected, got: " <> show ev

setField :: Text -> Value -> Value -> Value
setField k x (Object o) = Object (KeyMap.insert (Key.fromText k) x o)
setField _ _ v = v

lookupField :: Text -> Value -> Maybe Value
lookupField k (Object o) = KeyMap.lookup (Key.fromText k) o
lookupField _ _ = Nothing
