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

module Wire.AuditLogSubsystemSpec (spec) where

import Data.Aeson (eitherDecode)
import Data.Id
import Data.Json.Util (toUTCTimeMillis)
import Data.UUID qualified as UUID
import Imports
import Polysemy
import Polysemy.State
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck ((===))
import Text.Printf (printf)
import Wire.API.AuditLog.Event
import Wire.API.AuditLog.Trigger
import Wire.API.Team.Role (Role (..))
import Wire.AuditLogSubsystem
import Wire.AuditLogSubsystem.Interpreter
import Wire.MockInterpreters.AuditLog (inMemoryAuditLogInterpreter)
import Wire.MockInterpreters.Now (defaultTime, interpretNowConst)
import Wire.MockInterpreters.Random (runRandomPure)
import Wire.Sem.Now (Now)
import Wire.Sem.Random (Random)

spec :: Spec
spec = describe "AuditLogSubsystem" $ do
  describe "server-wide flag" $ do
    prop "on: every event is emitted once, in order" $ \(evs :: [AuditEvent]) ->
      emitted (AuditLogConfig True) (traverse_ emitAudit evs) === evs

    prop "off: nothing is emitted" $ \(evs :: [AuditEvent]) ->
      emitted (AuditLogConfig False) (traverse_ emitAudit evs) === []

    prop "default config: nothing is emitted" $ \(evs :: [AuditEvent]) ->
      emitted defaultAuditLogConfig (traverse_ emitAudit evs) === []

  describe "config" $ do
    it "is off by default" $
      defaultAuditLogConfig.auditLogEnabled `shouldBe` False

    it "is off when 'enabled' is missing" $
      eitherDecode "{}" `shouldBe` Right defaultAuditLogConfig

    it "can be switched on" $
      eitherDecode "{\"enabled\": true}" `shouldBe` Right (AuditLogConfig True)

    it "can be switched off explicitly" $
      eitherDecode "{\"enabled\": false}" `shouldBe` Right (AuditLogConfig False)

  describe "discharge" $ do
    it "one trigger produces exactly one event that carries the trigger's data" $ do
      let (evs, trg) = withAuditLog auditOn $ do
            t <- newTrigger (ApiCaller admin (Just RoleAdmin)) requestId (Just parentId)
            discharge t (roleChange member)
            pure t
      evs
        `shouldBe` [ AuditEvent
                       { auditEventId = trg.triggerEventId,
                         auditEventVersion = AuditV1,
                         auditEventTimestamp = toUTCTimeMillis defaultTime,
                         auditEventType = EventUpdate,
                         auditEventOutcome = OutcomeSuccess,
                         auditEventDatapoint = "team.member.role",
                         auditEventSubject = member,
                         auditEventActor = Actor ActorTeamAdmin (Just (idToText admin)),
                         auditEventSource = Source SourcePublicApi "galley",
                         auditEventRequestId = requestId,
                         auditEventEmitter = emitter,
                         auditEventChanges = Just [RoleChanged RoleMember RoleAdmin],
                         auditEventDisclosure = Nothing,
                         auditEventJustification = Nothing,
                         auditEventFailure = Nothing,
                         auditEventParentId = Just parentId
                       }
                   ]
      map validateAuditEvent evs `shouldBe` map Right evs

    it "a user acting on themselves produces no event" $ do
      let (evs, ()) = withAuditLog auditOn $ do
            t <- newTrigger (ApiCaller admin (Just RoleAdmin)) requestId Nothing
            discharge t (roleChange (SubjectUser admin (Just team)))
      evs `shouldBe` []

    it "a SCIM trigger produces a team_admin event with source scim" $ do
      let (evs, ()) = withAuditLog auditOn $ do
            t <- newTrigger (ScimCaller team scimToken) requestId Nothing
            discharge t (roleChange member)
      map (.auditEventActor) evs `shouldBe` [Actor ActorTeamAdmin (Just (idToText scimToken))]
      map (.auditEventSource) evs `shouldBe` [Source SourceScim "galley"]

    it "an internal trigger produces an internal_api event with the request ID" $ do
      let (evs, ()) = withAuditLog auditOn $ do
            t <- newTrigger InternalCaller requestId Nothing
            discharge t (roleChange member)
      map (.auditEventActor) evs `shouldBe` [Actor ActorInternalApi Nothing]
      map (.auditEventRequestId) evs `shouldBe` [requestId]

    it "a Wire support trigger carries the justification" $ do
      let j = Justification "support-ticket"
          (evs, ()) = withAuditLog auditOn $ do
            t <- newTrigger (SupportOperator "operator-1" j) requestId Nothing
            discharge t (roleChange member)
      map (.auditEventActor) evs `shouldBe` [Actor ActorWireSupport (Just "operator-1")]
      map (.auditEventJustification) evs `shouldBe` [Just j]

    it "a retried discharge of the same trigger keeps the event ID (dedup)" $ do
      let (evs, trg) = withAuditLog auditOn $ do
            t <- newTrigger (ApiCaller admin (Just RoleOwner)) requestId Nothing
            discharge t (roleChange member)
            discharge t (roleChange member)
            pure t
      map (.auditEventId) evs `shouldBe` [trg.triggerEventId, trg.triggerEventId]

    it "different triggers get different event IDs" $ do
      let (_, (t1, t2)) =
            withAuditLog auditOn $
              (,)
                <$> newTrigger @_ @_ @'TeamMemberRoleUpdated InternalCaller requestId Nothing
                <*> newTrigger @_ @_ @'TeamMemberRoleUpdated InternalCaller requestId Nothing
      t1.triggerEventId `shouldNotBe` t2.triggerEventId

    it "nothing is emitted while the flag is off" $ do
      let (evs, ()) = withAuditLog defaultAuditLogConfig $ do
            t <- newTrigger (ApiCaller admin (Just RoleAdmin)) requestId Nothing
            discharge t (roleChange member)
      evs `shouldBe` []

-- | Runs the action with the in-memory interpreter behind the flag, and
-- returns what was emitted.
emitted :: AuditLogConfig -> Sem '[AuditLog, State [AuditEvent]] () -> [AuditEvent]
emitted cfg =
  run
    . execState []
    . runAuditLogWithConfig cfg inMemoryAuditLogInterpreter

-- | Runs the action with a fixed clock, pure randomness and the in-memory
-- interpreter behind the flag. Returns what was emitted and the result.
withAuditLog ::
  AuditLogConfig ->
  Sem '[AuditLog, Now, Random, State [AuditEvent]] a ->
  ([AuditEvent], a)
withAuditLog cfg =
  run
    . runState []
    . runRandomPure
    . interpretNowConst defaultTime
    . runAuditLogWithConfig cfg inMemoryAuditLogInterpreter

auditOn :: AuditLogConfig
auditOn = AuditLogConfig True

-- Synthetic test data.

mkId :: Int -> Id a
mkId n = Id . fromJust . UUID.fromString $ "00000000-0000-0000-0000-" <> printf "%012d" n

admin :: UserId
admin = mkId 1

team :: TeamId
team = mkId 2

scimToken :: ScimTokenId
scimToken = mkId 3

member :: Subject
member = SubjectUser (mkId 4) (Just team)

parentId :: AuditEventId
parentId = AuditEventId . fromJust $ UUID.fromString "00000000-0000-0000-0000-000000000005"

requestId :: RequestId
requestId = RequestId "test-request"

emitter :: Emitter
emitter = Emitter "galley-test-instance" 7

roleChange :: Subject -> DischargeInfo 'TeamMemberRoleUpdated
roleChange subject =
  DischargeInfo
    { dischargeSubject = subject,
      dischargeDetails = RoleChangeDetails RoleMember RoleAdmin,
      dischargeService = "galley",
      dischargeEmitter = emitter
    }
