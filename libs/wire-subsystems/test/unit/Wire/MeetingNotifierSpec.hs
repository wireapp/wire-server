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

module Wire.MeetingNotifierSpec (spec) where

import Data.Aeson (Result (..), Value (Object), fromJSON)
import Data.Default (def)
import Data.Domain (Domain (..))
import Data.Id
import Data.Qualified (Qualified (..))
import Data.Range (unsafeRange)
import Data.Time.Calendar (Day (ModifiedJulianDay))
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Imports
import Polysemy
import Polysemy.Async (Async, asyncToIOFinal)
import Polysemy.State
import Polysemy.TinyLog (TinyLog)
import Test.Hspec
import Wire.API.Event.Meeting qualified as MeetingEvent
import Wire.API.Meeting qualified as API
import Wire.API.Push.V2 qualified as PushV2
import Wire.API.Team.Feature (AllTeamFeatures, npProject)
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.CodeStore (CodeStore)
import Wire.FeaturesConfigSubsystem (FeaturesConfigSubsystem (GetFeatureForTeam))
import Wire.Licensing.Effect (Licensing)
import Wire.Licensing.License (fullLicense)
import Wire.Licensing.Mock (runLicenseMocked)
import Wire.MeetingNotifier
import Wire.MeetingNotifier.Interpreter
import Wire.MeetingsStore qualified as Store
import Wire.MockInterpreters.Now (interpretNowConst)
import Wire.MockInterpreters.NotificationSubsystem (inMemoryNotificationSubsystemInterpreter)
import Wire.NotificationSubsystem
import Wire.Sem.Logger.TinyLog (discardTinyLogs)
import Wire.Sem.Now (Now)

spec :: Spec
spec = do
  describe "interpretMeetingNotifier" $ do
    it "pushes a member-add event for each alive meeting" $ do
      let now = UTCTime (ModifiedJulianDay 60000) 0
          actor = Id $ read "00000000-0000-0000-0000-000000000001"
          addedUser = Id $ read "00000000-0000-0000-0000-000000000002"
          convId = Id $ read "00000000-0000-0000-0000-000000000003"
          meetingId = Id $ read "00000000-0000-0000-0000-000000000004"
          domain = Domain "local.example.com"
          meeting = storedMeeting meetingId convId now (addUTCTime 60 now)
          expectedEvent =
            MeetingEvent.Event
              { evtType = MeetingEvent.MemberAdd,
                evtMeeting = Qualified meetingId domain,
                evtConv = Qualified convId domain,
                evtFrom = MeetingEvent.EventFromUser (Qualified actor domain),
                evtTime = now,
                evtTeam = Nothing
              }

      pushes <-
        runMeetingNotifier now [meeting] $
          notifyMeetingMembersAdded
            (Qualified actor domain)
            (Qualified convId domain)
            Nothing
            [addedUser]

      length pushes `shouldBe` 1
      let push = head pushes
      push.recipients `shouldBe` [userRecipient addedUser]
      push.route `shouldBe` PushV2.RouteAny
      case fromJSON (Object push.json) :: Result MeetingEvent.Event of
        Error err -> expectationFailure err
        Success event -> event `shouldBe` expectedEvent

    it "does not push when no alive meeting exists" $ do
      let now = UTCTime (ModifiedJulianDay 60000) 0
          actor = Id $ read "00000000-0000-0000-0000-000000000001"
          addedUser = Id $ read "00000000-0000-0000-0000-000000000002"
          convId = Id $ read "00000000-0000-0000-0000-000000000003"
          domain = Domain "local.example.com"

      pushes <-
        runMeetingNotifier now [] $
          notifyMeetingMembersAdded
            (Qualified actor domain)
            (Qualified convId domain)
            Nothing
            [addedUser]

      pushes `shouldBe` []

    it "does not push when the alive meeting belongs to a different conversation" $ do
      let now = UTCTime (ModifiedJulianDay 60000) 0
          actor = Id $ read "00000000-0000-0000-0000-000000000001"
          addedUser = Id $ read "00000000-0000-0000-0000-000000000002"
          convId = Id $ read "00000000-0000-0000-0000-000000000003"
          otherConvId = Id $ read "00000000-0000-0000-0000-000000000005"
          meetingId = Id $ read "00000000-0000-0000-0000-000000000004"
          domain = Domain "local.example.com"
          meeting = storedMeeting meetingId otherConvId now (addUTCTime 60 now)

      pushes <-
        runMeetingNotifier now [meeting] $
          notifyMeetingMembersAdded
            (Qualified actor domain)
            (Qualified convId domain)
            Nothing
            [addedUser]

      pushes `shouldBe` []

    it "pushes a meeting-delete event to each removed member for each alive meeting" $ do
      let now = UTCTime (ModifiedJulianDay 60000) 0
          actor = Id $ read "00000000-0000-0000-0000-000000000001"
          removedUser = Id $ read "00000000-0000-0000-0000-000000000002"
          convId = Id $ read "00000000-0000-0000-0000-000000000003"
          meetingId = Id $ read "00000000-0000-0000-0000-000000000004"
          domain = Domain "local.example.com"
          meeting = storedMeeting meetingId convId now (addUTCTime 60 now)
          expectedEvent =
            MeetingEvent.Event
              { evtType = MeetingEvent.Delete,
                evtMeeting = Qualified meetingId domain,
                evtConv = Qualified convId domain,
                evtFrom = MeetingEvent.EventFromUser (Qualified actor domain),
                evtTime = now,
                evtTeam = Nothing
              }

      pushes <-
        runMeetingNotifier now [meeting] $
          notifyMeetingMembersRemoved
            (Qualified actor domain)
            (Qualified convId domain)
            Nothing
            [removedUser]

      length pushes `shouldBe` 1
      let push = head pushes
      push.recipients `shouldBe` [userRecipient removedUser]
      push.route `shouldBe` PushV2.RouteAny
      case fromJSON (Object push.json) :: Result MeetingEvent.Event of
        Error err -> expectationFailure err
        Success event -> event `shouldBe` expectedEvent

    it "does not push removal when no alive meeting exists" $ do
      let now = UTCTime (ModifiedJulianDay 60000) 0
          actor = Id $ read "00000000-0000-0000-0000-000000000001"
          removedUser = Id $ read "00000000-0000-0000-0000-000000000002"
          convId = Id $ read "00000000-0000-0000-0000-000000000003"
          domain = Domain "local.example.com"

      pushes <-
        runMeetingNotifier now [] $
          notifyMeetingMembersRemoved
            (Qualified actor domain)
            (Qualified convId domain)
            Nothing
            [removedUser]

      pushes `shouldBe` []

runMeetingNotifier ::
  UTCTime ->
  [Store.StoredMeeting] ->
  Sem
    '[ MeetingNotifier,
       Store.MeetingsStore,
       NotificationSubsystem,
       Now,
       TinyLog,
       CodeStore,
       BrigAPIAccess,
       Licensing,
       FeaturesConfigSubsystem,
       State AllTeamFeatures,
       Async,
       State [Push],
       Embed IO,
       Final IO
     ]
    () ->
  IO [Push]
runMeetingNotifier now meetings =
  runFinal @IO
    . embedToFinal @IO
    . execState ([] :: [Push])
    . asyncToIOFinal
    . evalState (def :: AllTeamFeatures)
    . featuresConfigSubsystemPure
    . runLicenseMocked fullLicense
    . errorBrigAPIAccess
    . errorCodeStore
    . discardTinyLogs
    . interpretNowConst now
    . inMemoryNotificationSubsystemInterpreter
    . interpretMeetingsStore meetings
    . interpretMeetingNotifier False

-- | Brig, the code store and team features are only read on the email path
-- of member-add, which is disabled in this spec (meeting emails off).
errorBrigAPIAccess :: InterpreterFor BrigAPIAccess r
errorBrigAPIAccess = interpret (\_ -> error "BrigAPIAccess: not implemented in this spec")

errorCodeStore :: InterpreterFor CodeStore r
errorCodeStore = interpret (\_ -> error "CodeStore: not implemented in this spec")

-- | Every team has the default team features.
featuresConfigSubsystemPure :: (Member (State AllTeamFeatures) r) => InterpreterFor FeaturesConfigSubsystem r
featuresConfigSubsystemPure = interpret $ \case
  GetFeatureForTeam _tid -> gets npProject
  _ -> error "FeaturesConfigSubsystem: not implemented in this spec"

interpretMeetingsStore ::
  [Store.StoredMeeting] ->
  InterpreterFor Store.MeetingsStore r
interpretMeetingsStore meetings = interpret $ \case
  Store.ListMeetingsByConversation convId _ ->
    pure (filter ((== convId) . Store.conversationId) meetings)
  _ -> error "unexpected meetings store operation"

storedMeeting ::
  MeetingId ->
  ConvId ->
  UTCTime ->
  UTCTime ->
  Store.StoredMeeting
storedMeeting meetingId convId startTime endTime =
  Store.StoredMeeting
    { Store.id = meetingId,
      Store.title = unsafeRange "Meeting",
      Store.creator = Id $ read "00000000-0000-0000-0000-000000000001",
      Store.startTime = startTime,
      Store.endTime = endTime,
      Store.tzid = API.defaultLegacyTimeZone,
      Store.meetingType = API.Scheduled,
      Store.externallyManagedBy = Nothing,
      Store.externallyCalendarEventId = Nothing,
      Store.externallyCalendarId = Nothing,
      Store.recurrence = Nothing,
      Store.conversationId = convId,
      Store.invitedEmails = [],
      Store.trial = False,
      Store.createdAt = startTime,
      Store.updatedAt = startTime
    }
