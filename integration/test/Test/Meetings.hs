{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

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

module Test.Meetings where

import qualified API.BrigInternal as BrigI
import API.Common (defPassword)
import API.Galley
import qualified API.GalleyInternal as I
import qualified API.Nginz as Nginz
import Control.Lens (has, (.~))
import Control.Monad.Codensity (Codensity (runCodensity))
import Control.Monad.Reader (ask, asks)
import qualified Data.Aeson as A
import qualified Data.Aeson.Lens as AL (key, _Bool)
import qualified Data.ByteString.Base64.URL as B64
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock
import qualified Data.Time.Format as Time
import Data.Time.Format.ISO8601 (iso8601ParseM)
import MLS.Util
import Notifications (isConvCreateMeetingNotif, isConvDeleteMeetingNotif, isConvLeaveNotif, isMeetingCreateNotif, isMeetingDeleteNotif, isMeetingMemberAddNotif, isMeetingUpdateNotif, isMemberJoinNotif, isWelcomeNotif)
import SetupHelpers
import System.Environment (lookupEnv)
import System.Process (readProcess)
import System.Timeout (timeout)
import Test.OAuth (generateAccessToken)
import Testlib.PG (execSql, execSqlExpectingError)
import Testlib.Prelude
import Testlib.ResourcePool (acquireResources)
import Text.Regex.TDFA ((=~))
import UnliftIO.Concurrent (threadDelay)

-- | Password protecting meeting join links in this module's tests.
meetingLinkPassword :: String
meetingLinkPassword = "supersecret8"

testMeetingCreate :: (HasCallStack) => App ()
testMeetingCreate = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  ownerId <- owner %. "id" >>= asString
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime ["alice@example.com", "bob@example.com"]

  meeting <-
    withWebSocket owner $ \ws -> do
      resp <- postMeetings owner newMeeting
      assertSuccess resp
      void $ awaitMatch isConvCreateMeetingNotif ws
      m <- getJSON 201 resp
      -- the creator's other client connection (this websocket) now receives meeting.create
      void $ awaitMatch isMeetingCreateNotif ws
      pure m

  meeting %. "title" `shouldMatch` ("Team Standup" :: String)
  meeting %. "qualified_creator" %. "id" `shouldMatch` ownerId
  meeting %. "invited_emails" `shouldMatch` (["alice@example.com", "bob@example.com"] :: [String])

  -- The full conversation is returned alongside the legacy field
  assertConversationMatchesLegacy meeting

  meeting %. "conversation" %. "access" `shouldMatchSet` ["invite", "code"]
  roles <- meeting %. "conversation" %. "access_role" & asList >>= traverse asString
  roles `shouldMatchSet` ["team_member", "non_team_member", "guest", "service"]

  -- Meeting conversations never get Cells (Wire Drive), neither in the
  -- create response nor in the stored conversation.
  meeting %. "conversation" %. "cells_state" `shouldMatch` "disabled"
  convQid <- meeting %. "conversation" %. "qualified_id"
  conv <- getConversation owner convQid >>= getJSON 200
  conv %. "cells_state" `shouldMatch` "disabled"

  -- Verify fetching the meeting
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  r2 <- getMeeting owner domain meetingId
  assertSuccess r2

  fetchedMeeting <- getJSON 200 r2
  fetchedMeeting %. "title" `shouldMatch` ("Team Standup" :: String)

-- Regression: meeting conversations must grant InviteAccess so that MLS
-- commits adding participants succeed. Without InviteAccess, Galley rejects
-- the join in performConversationJoin (ensureAccess conv InviteAccess) with
-- 403 access-denied.
testMeetingMLSAddParticipant :: (HasCallStack) => App ()
testMeetingMLSAddParticipant = do
  (alice, _tid, [bob]) <- createTeam OwnDomain 2
  alice1 <- createMLSClient def alice
  bob1 <- createMLSClient def bob
  _ <- uploadNewKeyPackage def bob1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "MLS Meeting" startTime endTime []

  meeting <- postMeetings alice newMeeting >>= getJSON 201
  convQid <- meeting %. "qualified_conversation"

  conv <- getConversation alice convQid >>= getJSON 200
  convId <- objConvId conv
  createGroup def alice1 convId

  memberAddNotif <-
    withWebSocket bob $ \ws -> do
      void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
      let isMeetingAddSequenceNotif notif = do
            isMemberJoin <- isMemberJoinNotif notif
            isMeetingMemberAdd <- isMeetingMemberAddNotif notif
            isWelcome <- isWelcomeNotif notif
            pure $ isMemberJoin || isMeetingMemberAdd || isWelcome
      sequenceNotifs <- replicateM 3 (awaitMatch isMeetingAddSequenceNotif ws)
      sequenceTypes <- for sequenceNotifs $ \notif -> notif %. "payload.0.type" >>= asString
      sequenceTypes
        `shouldMatchSet` [ "conversation.member-join",
                           "meeting.member-add",
                           "conversation.mls-welcome"
                         ]
      case [n | (t, n) <- zip sequenceTypes sequenceNotifs, t == "meeting.member-add"] of
        (notif : _) -> pure notif
        [] -> assertFailure "expected a meeting.member-add notification in the add sequence"

  assertMeetingNotif memberAddNotif (meeting %. "qualified_id")
  memberAddNotif %. "payload.0.qualified_conversation" `shouldMatch` convQid

  bindResponse (getConversation alice convQid) $ \res -> do
    res.status `shouldMatchInt` 200
    (length <$> (res.json %. "members.others" & asList)) `shouldMatchInt` 1
    res.json %. "members.others.0.qualified_id" `shouldMatch` objQidObject bob

-- | Kicking a member from a meeting conversation must emit a
-- @meeting.delete@ event targeted at the removed member so their clients drop
-- the meeting view. Remaining members must not receive it.
testMeetingMLSRemoveParticipantEmitsMeetingDelete :: (HasCallStack) => App ()
testMeetingMLSRemoveParticipantEmitsMeetingDelete = do
  (alice, _tid, [bob]) <- createTeam OwnDomain 2
  aliceC <- createMLSClient def alice
  bobC <- createMLSClient def bob
  _ <- uploadNewKeyPackage def bobC
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
  meeting <- postMeetings alice (defaultMeetingJson "MLS Meeting" startTime endTime []) >>= getJSON 201
  convQid <- meeting %. "qualified_conversation"
  conv <- getConversation alice convQid >>= getJSON 200
  convId <- objConvId conv
  createGroup def aliceC convId
  void $ createAddCommit aliceC convId [bob] >>= sendAndConsumeCommitBundle
  withWebSockets [alice, bob] $ \[aliceWs, bobWs] -> do
    void $ createRemoveCommit aliceC convId [bobC] >>= sendAndConsumeCommitBundle
    deleteNotif <- awaitMatch isMeetingDeleteNotif bobWs
    assertMeetingNotif deleteNotif (meeting %. "qualified_id")
    deleteNotif %. "payload.0.qualified_conversation" `shouldMatch` convQid
    void $ awaitMatch isConvLeaveNotif aliceWs
    assertNoEvent 2 aliceWs

-- | Helper to extract meetingId and domain from a meeting JSON object
getMeetingIdAndDomain :: (HasCallStack) => Value -> App (String, String)
getMeetingIdAndDomain meeting = do
  meetingId <- meeting %. "qualified_id" %. "id" >>= asString
  domain <- meeting %. "qualified_id" %. "domain" >>= asString
  pure (meetingId, domain)

-- | On create/update responses, the full @conversation@ object is returned
-- alongside the legacy @qualified_conversation@ field. This asserts that both
-- refer to the same conversation.
assertConversationMatchesLegacy :: (HasCallStack) => Value -> App ()
assertConversationMatchesLegacy meeting = do
  convId <- meeting %. "conversation" %. "qualified_id"
  legacyConvId <- meeting %. "qualified_conversation"
  convId `shouldMatch` legacyConvId

-- | Assert a meeting lifecycle notification carries the meeting's qualified id flat
-- at payload.0.qualified_id and has NO "data" wrapper (proves the no-nesting
-- contract).
assertMeetingNotif ::
  (HasCallStack, MakesValue notif, MakesValue qid) =>
  notif ->
  qid ->
  App ()
assertMeetingNotif notif qid = do
  notif %. "payload.0.qualified_id" `shouldMatch` qid
  assertFieldMissing notif "payload.0.data"

-- | Helper to create a default new meeting JSON object
defaultMeetingJson :: String -> UTCTime -> UTCTime -> [String] -> Value
defaultMeetingJson title startTime endTime invitedEmails =
  object
    [ "title" .= title,
      "start_time" .= startTime,
      "end_time" .= endTime,
      "tzid" .= ("Europe/Berlin" :: String),
      "type" .= ("scheduled" :: String),
      "invited_emails" .= invitedEmails
    ]

-- | Legacy (V15/V16) meeting JSON: carries @end_time@ and no @tzid@ (V17 adds
-- @tzid@). Used to exercise the legacy endpoints in interop tests.
defaultMeetingJsonLegacy :: String -> UTCTime -> UTCTime -> [String] -> Value
defaultMeetingJsonLegacy title startTime endTime invitedEmails =
  object
    [ "title" .= title,
      "start_time" .= startTime,
      "end_time" .= endTime,
      "invited_emails" .= invitedEmails
    ]

-- | Create a meeting with default times relative to now (starts in one hour,
-- one hour long, no invitees, title \"Team Standup\") and return the 201 body.
createDefaultMeeting :: (HasCallStack, MakesValue user) => user -> App Value
createDefaultMeeting user = do
  now <- liftIO getCurrentTime
  postMeetings user (defaultMeetingJson "Team Standup" (addUTCTime 3600 now) (addUTCTime 7200 now) []) >>= getJSON 201

testMeetingGetNotFound :: (HasCallStack) => App ()
testMeetingGetNotFound = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  fakeMeetingId <- randomId

  getMeeting owner "example.com" fakeMeetingId >>= assertLabel 404 "meeting-not-found"

-- Test that disabled MeetingsConfig feature blocks creation
testMeetingsConfigDisabledBlocksCreate :: (HasCallStack) => App ()
testMeetingsConfigDisabledBlocksCreate = do
  (owner, tid, _members) <- createTeam OwnDomain 1

  setMeetingsStatus owner tid "disabled"

  -- Try to create a meeting - should fail
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime []

  postMeetings owner newMeeting >>= assertLabel 403 "invalid-op"

-- | Read endpoints (@GET /meetings/list@, @GET /meetings/{domain}/{id}@) hide
-- the meetings of a team with the @meetings@ feature disabled, from everyone
-- including the creator (list -> @200 []@, get -> @404 meeting-not-found@).
-- Write endpoints (@POST /meetings@) return @403 invalid-op@. Re-enabling the
-- feature makes the meeting visible again.
testMeetingsReadsWhenDisabled :: (HasCallStack) => App ()
testMeetingsReadsWhenDisabled = do
  (owner, tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "test meeting" startTime endTime []

  -- Enabled (default): create a meeting to use as the read target later.
  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting

  setMeetingsStatus owner tid "disabled"
  getMeetingsList owner >>= getJSON 200 >>= meetingIds >>= shouldBeEmpty
  getMeeting owner domain meetingId >>= assertLabel 404 "meeting-not-found"
  postMeetings owner newMeeting >>= assertLabel 403 "invalid-op"

  setMeetingsStatus owner tid "enabled"
  getMeetingsList owner >>= getJSON 200 >>= meetingIds >>= (`shouldMatch` [meetingId])
  getMeeting owner domain meetingId >>= assertStatus 200

-- | once the meeting's owning team disables meetings, its join link no longer
-- resolves (code-check and join -> @404 meeting-not-found@) for a user of
-- a team with meetings enabled. Re-enabling restores the link.
testMeetingOwnerTeamDisabledBlocksJoin :: (HasCallStack) => App ()
testMeetingOwnerTeamDisabledBlocksJoin = withLicensedBackend $ \dom -> do
  (ownerA, tidA, _) <- createTeam dom 1
  (ownerB, _tidB, _) <- createTeam dom 1
  setMeetingsPremium ownerA tidA "enabled" (True, False, False)
  meeting <- createDefaultMeeting ownerA
  (_, domain) <- getMeetingIdAndDomain meeting
  (key, code) <- linkKeyAndCode <$> (meeting %. "link" >>= asString)

  setMeetingsStatus ownerA tidA "disabled"
  getMeetingCodeCheck ownerB domain key code Nothing >>= assertLabel 404 "meeting-not-found"
  postMeetingJoin ownerB domain key code Nothing >>= assertLabel 404 "meeting-not-found"

  setMeetingsStatus ownerA tidA "enabled"
  getMeetingCodeCheck ownerB domain key code Nothing >>= assertStatus 200
  postMeetingJoin ownerB domain key code Nothing >>= assertStatus 200

-- | a user whose team has the @meetings@ feature disabled can list and fetch a
-- meeting of another team once added to its conversation, but still cannot
-- create meetings.
testMeetingListCrossTeamWhenDisabled :: (HasCallStack) => App ()
testMeetingListCrossTeamWhenDisabled = do
  (ownerA, tidA, _) <- createTeam OwnDomain 1
  (ownerB, tidB, _) <- createTeam OwnDomain 1
  setMeetingsStatus ownerB tidB "disabled"
  connectTwoUsers ownerA ownerB

  meeting <- createDefaultMeeting ownerA
  (meetingId, domain) <- getMeetingIdAndDomain meeting

  -- Not yet a member: nothing visible.
  getMeetingsList ownerB >>= getJSON 200 >>= meetingIds >>= shouldBeEmpty
  getMeeting ownerB domain meetingId >>= assertLabel 404 "meeting-not-found"

  -- Meeting conversations are MLS: add owner B through an MLS commit.
  aClient <- createMLSClient def ownerA
  bClient <- createMLSClient def ownerB
  void $ uploadNewKeyPackage def bClient
  convId <- meeting %. "qualified_conversation" >>= getConversation ownerA >>= getJSON 200 >>= objConvId
  createGroup def aClient convId
  void $ createAddCommit aClient convId [ownerB] >>= sendAndConsumeCommitBundle

  getMeetingsList ownerB >>= getJSON 200 >>= meetingIds >>= (`shouldMatch` [meetingId])
  getMeeting ownerB domain meetingId >>= assertStatus 200

  -- The owning team disabling meetings hides it from the other team's member.
  setMeetingsStatus ownerA tidA "disabled"
  getMeetingsList ownerB >>= getJSON 200 >>= meetingIds >>= shouldBeEmpty
  getMeeting ownerB domain meetingId >>= assertLabel 404 "meeting-not-found"
  setMeetingsStatus ownerA tidA "enabled"
  getMeetingsList ownerB >>= getJSON 200 >>= meetingIds >>= (`shouldMatch` [meetingId])

  now <- liftIO getCurrentTime
  postMeetings ownerB (defaultMeetingJson "Team B meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) [])
    >>= assertLabel 403 "invalid-op"

-- | Set the @meetings@ feature status (@"enabled"@ / @"disabled"@) of a team.
setMeetingsStatus :: (HasCallStack, MakesValue user) => user -> String -> String -> App ()
setMeetingsStatus owner tid status =
  I.setTeamFeatureConfig owner tid "meetings" (object ["status" .= status, "lockStatus" .= "unlocked"])
    >>= assertStatus 200

-- | Unlock and configure the @meetingsPremium@ feature flag for a team.
setMeetingsPremium :: (HasCallStack, MakesValue user) => user -> String -> String -> (Bool, Bool, Bool) -> App ()
setMeetingsPremium owner tid status (invitationLinks, emailsSending, calendarsIntegration) = do
  I.setTeamFeatureLockStatus owner tid "meetingsPremium" "unlocked"
  I.setTeamFeatureConfig
    owner
    tid
    "meetingsPremium"
    ( object
        [ "status" .= status,
          "config"
            .= object
              [ "invitation_links" .= invitationLinks,
                "emails_sending" .= emailsSending,
                "calendars_integration" .= calendarsIntegration
              ]
        ]
    )
    >>= assertStatus 200

-- | The meeting ids of a @GET /meetings/list@ response body.
meetingIds :: (HasCallStack) => Value -> App [String]
meetingIds body = body & asList >>= traverse (\m -> m %. "qualified_id" %. "id" >>= asString)

-- Test that creating a meeting with a start time in the past is rejected
testMeetingCreatePastStartTime :: (HasCallStack) => App ()
testMeetingCreatePastStartTime = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime (negate 3600) now
      endTime = addUTCTime 3600 now
      newMeeting = defaultMeetingJson "Past Meeting" startTime endTime []

  postMeetings owner newMeeting >>= assertLabel 403 "invalid-op"

testMeetingRecurrence :: (HasCallStack) => App ()
testMeetingRecurrence = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      recurrenceUntil = Time.formatTime Time.defaultTimeLocale "%FT%TZ" $ addUTCTime (30 * nominalDay) now -- format to avoid rounding expectation mismatch
      recurrence =
        object
          [ "frequency" .= "daily",
            "interval" .= (1 :: Int),
            "until" .= recurrenceUntil
          ]
      newMeeting =
        object
          [ "title" .= "Daily Standup with Recurrence",
            "start_time" .= startTime,
            "end_time" .= endTime,
            "tzid" .= ("Europe/Berlin" :: String),
            "type" .= ("scheduled" :: String),
            "recurrence" .= recurrence,
            "invited_emails" .= ["charlie@example.com"]
          ]

  r1 <- postMeetings owner newMeeting
  assertSuccess r1

  meeting <- getJSON 201 r1
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let updatedRecurrence =
        object
          [ "frequency" .= "weekly",
            "interval" .= (2 :: Int)
          ]
      updatedMeeting =
        object
          [ "title" .= "Updated Standup",
            "start_date" .= startTime,
            "end_date" .= endTime,
            "recurrence" .= updatedRecurrence
          ]

  r2 <- withWebSocket owner $ \ws -> do
    resp <- putMeeting owner domain meetingId updatedMeeting
    assertSuccess resp
    -- the creator's other client connection (this websocket) now receives meeting.update
    void $ awaitMatch isMeetingUpdateNotif ws
    pure resp

  updated <- getJSON 200 r2
  updated %. "title" `shouldMatch` ("Updated Standup" :: String)
  recurrence' <- updated %. "recurrence"
  recurrence' %. "frequency" `shouldMatch` "weekly"
  recurrence' %. "interval" `shouldMatchInt` 2

  -- The full conversation is still returned on update
  assertConversationMatchesLegacy updated

testMeetingUpdateNotFound :: (HasCallStack) => App ()
testMeetingUpdateNotFound = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  fakeMeetingId <- randomId
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      update =
        object
          [ "title" .= "Updated",
            "start_date" .= startTime,
            "end_date" .= endTime
          ]

  putMeeting owner "example.com" fakeMeetingId update >>= assertStatus 404

testMeetingUpdateUnauthorized :: (HasCallStack) => App ()
testMeetingUpdateUnauthorized = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  (otherUser, _, _membersOther) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime []

  r1 <- postMeetings owner newMeeting
  assertSuccess r1

  meeting <- getJSON 201 r1
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let update =
        object
          [ "title" .= "Hijacked",
            "start_date" .= startTime,
            "end_date" .= endTime
          ]

  putMeeting otherUser domain meetingId update >>= assertStatus 404

-- | WPB-28272: PUT /meetings/{domain}/{id} accepts an optional @tzid@ and
-- updates the stored time zone; omitting it (as legacy clients do) keeps the
-- stored value; an invalid tzid is rejected at decode time.
testMeetingUpdateTzid :: (HasCallStack) => App ()
testMeetingUpdateTzid = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let newMeeting = defaultMeetingJson "Tzid Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []
  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  meeting %. "tzid" `shouldMatch` ("Europe/Berlin" :: String)

  updated <- putMeeting owner domain meetingId (object ["tzid" .= ("America/New_York" :: String)]) >>= getJSON 200
  updated %. "tzid" `shouldMatch` ("America/New_York" :: String)
  updated %. "title" `shouldMatch` ("Tzid Meeting" :: String)

  fetched <- getMeeting owner domain meetingId >>= getJSON 200
  fetched %. "tzid" `shouldMatch` ("America/New_York" :: String)

  putMeeting owner domain meetingId (object ["title" .= ("Renamed" :: String)]) >>= assertStatus 200
  fetched2 <- getMeeting owner domain meetingId >>= getJSON 200
  fetched2 %. "tzid" `shouldMatch` ("America/New_York" :: String)
  fetched2 %. "title" `shouldMatch` ("Renamed" :: String)

  putMeeting owner domain meetingId (object ["tzid" .= ("not-a-zone" :: String)]) >>= assertLabel 400 "bad-request"

testMeetingListEmpty :: (HasCallStack) => App ()
testMeetingListEmpty = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  resp <- getMeetingsList owner
  assertSuccess resp
  meetings <- resp.json & asList
  length (meetings :: [Value]) `shouldMatchInt` 0

testMeetingListNoMeetings :: (HasCallStack) => App ()
testMeetingListNoMeetings = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  _ <- createTeam OwnDomain 1
  resp <- getMeetingsList owner
  assertSuccess resp
  meetings <- resp.json & asList
  length (meetings :: [Value]) `shouldMatchInt` 0

testMeetingListMultiple :: (HasCallStack) => App ()
testMeetingListMultiple = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let firstMeeting = defaultMeetingJson "First Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []
      secondMeeting = defaultMeetingJson "Second Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []
      thirdMeeting = defaultMeetingJson "Third Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []
  r1 <- postMeetings owner firstMeeting
  assertSuccess r1
  m1 <- getJSON 201 r1
  (id1, _) <- getMeetingIdAndDomain m1

  r2 <- postMeetings owner secondMeeting
  assertSuccess r2
  m2 <- getJSON 201 r2
  (id2, _) <- getMeetingIdAndDomain m2

  r3 <- postMeetings owner thirdMeeting
  assertSuccess r3
  m3 <- getJSON 201 r3
  (id3, _) <- getMeetingIdAndDomain m3

  resp <- getMeetingsList owner
  assertSuccess resp
  meetings <- resp.json & asList
  length (meetings :: [Value]) `shouldMatchInt` 3

  titles <- forM meetings $ \m -> m %. "title" >>= asString
  let expectedTitles = ["First Meeting", "Second Meeting", "Third Meeting"]
  (all (`elem` titles) expectedTitles) `shouldMatch` True

  fetchedIds <- forM meetings $ \m -> m %. "qualified_id" %. "id" >>= asString
  let expectedIds = [id1, id2, id3]
  (all (`elem` fetchedIds) expectedIds) `shouldMatch` True

testMeetingListPagination :: (HasCallStack) => App ()
testMeetingListPagination = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime

  -- The internal page size is 1000, so we create 1001 meetings to test pagination.
  -- This ensures `hasMore = True` is triggered and multiple pages are fetched.
  forM_ [(1 :: Int) .. 1001] $ \i -> do
    let meeting = defaultMeetingJson ("Meeting " <> show i) (addUTCTime 3600 now) (addUTCTime 7200 now) []
    postMeetings owner meeting >>= assertStatus 201

  resp <- getMeetingsList owner
  assertSuccess resp
  meetings <- resp.json & asList
  length (meetings :: [Value]) `shouldMatchInt` 1001

testMeetingAddInvitation :: (HasCallStack) => App ()
testMeetingAddInvitation = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime ["alice@example.com"]
  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let invitation = object ["emails" .= ["bob@example.com"]]
  postMeetingInvitation owner domain meetingId invitation >>= assertStatus 200
  updated <- getMeeting owner domain meetingId >>= getJSON 200
  updated %. "invited_emails" `shouldMatch` ["alice@example.com", "bob@example.com"]

testMeetingAddInvitationNotFound :: (HasCallStack) => App ()
testMeetingAddInvitationNotFound = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  fakeMeetingId <- randomId
  let invitation = object ["emails" .= ["bob@example.com"]]
  postMeetingInvitation owner "example.com" fakeMeetingId invitation >>= assertStatus 404

testMeetingRemoveInvitation :: (HasCallStack) => App ()
testMeetingRemoveInvitation = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime ["alice@example.com", "bob@example.com"]

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let removeInvitation = object ["emails" .= ["alice@example.com"]]

  deleteMeetingInvitation owner domain meetingId removeInvitation >>= assertStatus 200

  updated <- getMeeting owner domain meetingId >>= getJSON 200
  updated %. "invited_emails" `shouldMatch` ["bob@example.com"]

testMeetingRemoveInvitationNotFound :: (HasCallStack) => App ()
testMeetingRemoveInvitationNotFound = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  fakeMeetingId <- randomId
  let removeInvitation = object ["emails" .= ["alice@example.com"]]

  deleteMeetingInvitation owner "example.com" fakeMeetingId removeInvitation >>= assertStatus 404

testMeetingReplaceInvitation :: (HasCallStack) => App ()
testMeetingReplaceInvitation = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime ["alice@example.com", "bob@example.com"]

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let invitation = object ["emails" .= ["charlie@example.com"]]
  putMeetingInvitation owner domain meetingId invitation >>= assertStatus 200
  updated <- getMeeting owner domain meetingId >>= getJSON 200
  updated %. "invited_emails" `shouldMatch` ["charlie@example.com"]

testMeetingReplaceInvitationEmpty :: (HasCallStack) => App ()
testMeetingReplaceInvitationEmpty = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime ["alice@example.com", "bob@example.com"]

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let invitation = object ["emails" .= ([] :: [String])]
  putMeetingInvitation owner domain meetingId invitation >>= assertStatus 200
  updated <- getMeeting owner domain meetingId >>= getJSON 200
  updated %. "invited_emails" `shouldMatch` ([] :: [String])

testMeetingReplaceInvitationNotFound :: (HasCallStack) => App ()
testMeetingReplaceInvitationNotFound = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  fakeMeetingId <- randomId
  let invitation = object ["emails" .= ["bob@example.com"]]
  putMeetingInvitation owner "example.com" fakeMeetingId invitation >>= assertStatus 404

testMeetingReplaceInvitationUnauthorized :: (HasCallStack) => App ()
testMeetingReplaceInvitationUnauthorized = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  (otherUser, _, _) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime ["alice@example.com"]

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let invitation = object ["emails" .= ["eve@example.com"]]
  putMeetingInvitation otherUser domain meetingId invitation >>= assertStatus 404

testMeetingDelete :: (HasCallStack) => App ()
testMeetingDelete = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      recurrenceUntil = addUTCTime (30 * 24 * 3600) now
      recurrence =
        object
          [ "frequency" .= "daily",
            "interval" .= (1 :: Int),
            "until" .= recurrenceUntil
          ]
      newMeeting =
        object
          [ "title" .= "Team Standup",
            "start_time" .= startTime,
            "end_time" .= endTime,
            "type" .= ("scheduled" :: String),
            "tzid" .= ("Europe/Berlin" :: String),
            "invited_emails" .= ([] :: [String]),
            "recurrence" .= recurrence
          ]
  r1 <- postMeetings owner newMeeting
  assertSuccess r1
  meeting <- getJSON 201 r1
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  withWebSocket owner $ \ws -> do
    deleteMeeting owner domain meetingId >>= assertStatus 200
    -- meeting.delete is sent before the conversation is deleted (WPB-29046):
    -- await both notifications and assert their arrival order.
    [firstDel, secondDel] <-
      awaitNMatches
        2
        (\n -> isMeetingDeleteNotif n ||~ isConvDeleteMeetingNotif n)
        ws
    assertBool "expected meeting.delete before conversation.delete-meeting" =<< isMeetingDeleteNotif firstDel
    assertBool "expected conversation.delete-meeting after meeting.delete" =<< isConvDeleteMeetingNotif secondDel
  getMeeting owner domain meetingId >>= assertStatus 404

-- | WPB-27907: meeting lifecycle events are delivered to all conversation
-- members; only the originating client connection is excluded (no redundant
-- echo), while the initiator's other client connections and all other members
-- receive them. This test covers the non-initiator member path: a member who
-- joined the meeting conversation after creation receives 'meeting.update' and
-- 'meeting.delete'. The originating-client-connection exclusion is covered in
-- 'testMeetingOriginatingConnectionExcluded'; the multi-member recipient set
-- is covered at the unit level in "Wire.MeetingsSubsystem.InterpreterSpec".
testMeetingLifecycleEventsDeliveredToMembers :: (HasCallStack) => App ()
testMeetingLifecycleEventsDeliveredToMembers = do
  (owner, _tid, [participant]) <- createTeam OwnDomain 2
  ownerClient <- createMLSClient def owner
  participantClient <- createMLSClient def participant
  _ <- uploadNewKeyPackage def participantClient
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Lifecycle Meeting" startTime endTime []

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting

  -- Add the second team member to the meeting conversation via MLS, so that
  -- they are among the recipients of subsequent lifecycle events.
  convQid <- meeting %. "qualified_conversation"
  conv <- getConversation owner convQid >>= getJSON 200
  convId <- objConvId conv
  createGroup def ownerClient convId
  void $ createAddCommit ownerClient convId [participant] >>= sendAndConsumeCommitBundle

  -- The non-initiator member receives 'meeting.update'; the originating-
  -- client-connection exclusion is asserted in 'testMeetingOriginatingConnectionExcluded'.
  updateNotif <-
    withWebSocket participant $ \ws -> do
      putMeeting owner domain meetingId (object ["title" .= "Updated Lifecycle Meeting"]) >>= assertSuccess
      awaitMatch isMeetingUpdateNotif ws
  assertMeetingNotif updateNotif (meeting %. "qualified_id")

  -- The non-initiator member receives 'meeting.delete'. The subsequent
  -- 'conversation.delete-meeting' event is expected and skipped by 'awaitMatch'.
  deleteNotif <-
    withWebSocket participant $ \ws -> do
      deleteMeeting owner domain meetingId >>= assertStatus 200
      awaitMatch isMeetingDeleteNotif ws
  assertMeetingNotif deleteNotif (meeting %. "qualified_id")

testMeetingOriginatingConnectionExcluded :: (HasCallStack) => App ()
testMeetingOriginatingConnectionExcluded = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let newMeeting = defaultMeetingJson "Origin Conn" (addUTCTime 3600 now) (addUTCTime 7200 now) []
  withWebSocket (owner, "conn") $ \wsOrigin ->
    withWebSocket owner $ \wsOther -> do
      _ <- postMeetings owner newMeeting >>= assertSuccess
      void $ awaitMatch isMeetingCreateNotif wsOther
      -- The originating client connection still receives conversation.create-meeting
      -- (the conversation event is not client-connection-excluded), but it must NOT
      -- receive meeting.create (excluded via the request's client connection "conn").
      void $ awaitMatch isConvCreateMeetingNotif wsOrigin
      assertNoEvent 1 wsOrigin

testMeetingDeleteNotFound :: (HasCallStack) => App ()
testMeetingDeleteNotFound = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  fakeMeetingId <- randomId
  deleteMeeting owner "example.com" fakeMeetingId >>= assertStatus 404

-- | WPB-29362: every meeting row references its join code row through
-- @meetings_join_code_fkey@ (meetings.id to conversation_codes.conversation),
-- so the code cannot be deleted while the meeting exists. Deleting the
-- meeting through the API (meeting row first, then its code) still succeeds
-- and removes the code.
testMeetingJoinCodeForeignKey :: (HasCallStack) => App ()
testMeetingJoinCodeForeignKey = withLicensedBackendR $ \backend dom -> do
  (owner, _tid, _members) <- createTeam dom 1
  now <- liftIO getCurrentTime
  let newMeeting = defaultMeetingJson "Join Code FK" (addUTCTime 3600 now) (addUTCTime 7200 now) []
  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  link <- meeting %. "link" >>= asString
  -- The id is interpolated into SQL below: accept only a UUID.
  assertBool ("unexpected meeting id: " <> meetingId) (meetingId =~ ("^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}$" :: String))
  let deleteCodeSql = Text.pack ("DELETE FROM conversation_codes WHERE conversation = '" <> meetingId <> "'")
      duplicateCodeSql =
        Text.pack
          $ "INSERT INTO conversation_codes (key, conversation, value, expires_at, target) VALUES ('duplicate-"
          <> meetingId
          <> "', '"
          <> meetingId
          <> "', 'duplicate', now() + interval '1 hour', 'meeting')"

  execSqlExpectingError backend "meetings_join_code_fkey" deleteCodeSql
  -- The code row survived, so the link is unchanged.
  fetched <- getMeeting owner domain meetingId >>= getJSON 200
  fetched %. "link" `shouldMatch` link
  -- A second code row for the same meeting id is rejected as well.
  execSqlExpectingError backend "conversation_codes_conversation_key" duplicateCodeSql

  deleteMeeting owner domain meetingId >>= assertStatus 200
  getMeeting owner domain meetingId >>= assertStatus 404
  -- The code row is gone: a row for the same id no longer conflicts. Clean
  -- it up again (no meeting references it).
  execSql backend duplicateCodeSql
  execSql backend deleteCodeSql

testMeetingDeleteUnauthorized :: (HasCallStack) => App ()
testMeetingDeleteUnauthorized = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  (otherUser, _, _membersOther) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Team Standup" startTime endTime []
  r1 <- postMeetings owner newMeeting
  assertSuccess r1
  meeting <- getJSON 201 r1
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  deleteMeeting otherUser domain meetingId >>= assertStatus 404

testMeetingCleanup :: (HasCallStack) => App ()
testMeetingCleanup = do
  env <- ask
  timedOutResult <- liftIO $ timeout (2 * 60 * 1_000_000) $ runAppWithEnv env $ do
    -- 2 minutes timeout
    (owner, _tid, _members) <- createTeam OwnDomain 1
    now <- liftIO getCurrentTime
    -- Create a meeting that starts now and ends 1s later.
    -- Configured retention is 0.0014 hours (~5 seconds).
    -- cutoffTime will be now' - 5s.
    -- We need end_date < cutoffTime.
    -- If we wait 7 seconds, now' = now + 7s.
    -- cutoffTime = now + 7s - 5s = now + 2s.
    -- end_date (now + 1s) < cutoffTime (now + 2s).
    let startTime = now
        endTime = addUTCTime 1 now
        newMeeting = defaultMeetingJson "Cleanup Test" startTime endTime []

    r1 <- postMeetings owner newMeeting
    assertSuccess r1
    meeting <- getJSON 201 r1
    (meetingId, domain) <- getMeetingIdAndDomain meeting

    -- Wait 7 seconds to ensure meeting is old enough
    liftIO $ threadDelay 7_000_000

    -- Wait for cleanup job to run
    waitForCleanupJob OwnDomain

    -- Check it's gone
    getMeeting owner domain meetingId >>= assertStatus 404

  case timedOutResult of
    Just () -> pure ()
    Nothing -> assertFailure "testMeetingCleanup timed out after 2 minutes"

waitForCleanupJob :: (HasCallStack, MakesValue domain) => domain -> App ()
waitForCleanupJob domain = do
  initialMetrics <- getMetricsBody domain
  let initialCount = getRunCount initialMetrics

  waitForIncrease domain initialCount
  where
    getMetricsBody d = do
      getMetrics d BackgroundWorker `bindResponse` \resp -> do
        resp.status `shouldMatchInt` 200
        pure $ Text.unpack $ Text.decodeUtf8 resp.body

    getRunCount metrics =
      let (_, _, _, matches) :: (String, String, String, [String]) =
            metrics =~ "wire_meetings_cleanup_runs_total ([0-9]+(\\.[0-9]+)?)"
       in case matches of
            [val, _] -> floor @_ @Integer (read @Double val)
            _ -> 0

    waitForIncrease d oldVal = do
      metrics <- getMetricsBody d
      let newVal = getRunCount metrics
      -- We wait until it increases.
      -- Note: if oldVal was 0 (metric didn't exist), getting 0 again means it hasn't run.
      -- If it runs, it should become >= 1.
      -- But wait, if matches is empty, we return 0.
      -- If the metric appears, it will be >= 1 (initialized at 0? Counter starts at 0).
      -- If it runs, it increments.
      when (newVal <= oldVal) $ do
        liftIO $ threadDelay 1_000_000 -- Wait 1s
        waitForIncrease d oldVal

testMeetingExpiration :: (HasCallStack) => App ()
testMeetingExpiration = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = now
      -- meetingValidityPeriodSeconds is configured to 5 seconds in galley.integration.yaml
      endTime = addUTCTime 1 now
      newMeeting = defaultMeetingJson "Expiring Meeting" startTime endTime []

  r1 <- postMeetings owner newMeeting
  assertSuccess r1
  meeting <- getJSON 201 r1
  (meetingId, domain) <- getMeetingIdAndDomain meeting

  -- Check it is accessible immediately (endTime = now+1, well within the 5s validity)
  getMeeting owner domain meetingId >>= assertStatus 200

  -- Wait 7 seconds so endTime (now+1) is past the validity cutoff (now+7-5 = now+2)
  liftIO $ threadDelay 7_000_000

  -- Check it is expired
  getMeeting owner domain meetingId >>= assertStatus 404

-- A recurring meeting whose original time slot has passed but whose
-- recurrence window is still open must remain visible in the list (and via
-- get-meeting) after the meeting validity period elapses.
testMeetingListRecurringNotExpired :: (HasCallStack) => App ()
testMeetingListRecurringNotExpired = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  -- startTime = now, endTime = now+1: the slot only becomes "past" after the
  -- threadDelay below; the recurrence window stays open for 30 days.
  -- meetingValidityPeriodSeconds is 5s in galley.integration.yaml.
  let startTime = now
      endTime = addUTCTime 1 now
      recurrenceUntil = Time.formatTime Time.defaultTimeLocale "%FT%TZ" $ addUTCTime (30 * nominalDay) now
      recurrence =
        object
          [ "frequency" .= "daily",
            "interval" .= (1 :: Int),
            "until" .= recurrenceUntil
          ]
      newMeeting =
        object
          [ "title" .= "Recurring Past Meeting",
            "start_time" .= startTime,
            "type" .= ("scheduled" :: String),
            "end_time" .= endTime,
            "tzid" .= ("Europe/Berlin" :: String),
            "recurrence" .= recurrence,
            "invited_emails" .= ([] :: [String])
          ]

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting

  -- Wait 7s beyond the validity period so a non-recurring meeting would expire.
  liftIO $ threadDelay 7_000_000

  -- Still accessible directly.
  getMeeting owner domain meetingId >>= assertStatus 200

  -- Still listed.
  resp <- getMeetingsList owner
  assertSuccess resp
  meetings <- resp.json & asList
  length meetings `shouldMatchInt` 1

-- | A meeting created via the V19 shape (@end_time + tzid + type@) is visible
-- to legacy clients (< V17) with an @end_time@; V19 reads carry @end_time@ too.
testMeetingInteropNewToLegacy :: (HasCallStack) => App ()
testMeetingInteropNewToLegacy = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 3600 startTime
      newMeeting = defaultMeetingJson "Interop New" startTime endTime []
  meeting <- postMeetings owner newMeeting >>= getJSON 201
  -- V19 read shape: carries end_time + tzid.
  startV17 <- meeting %. "start_time" >>= asString
  endV17 <- meeting %. "end_time" >>= asString
  startT <- assertJust ("could not parse start_time: " <> startV17) $ iso8601ParseM @Maybe @UTCTime startV17
  endT <- assertJust ("could not parse end_time: " <> endV17) $ iso8601ParseM @Maybe @UTCTime endV17
  -- end_time - start_time == 3600s regardless of client/server clock skew; both
  -- come back from Postgres at microsecond precision.
  endT `shouldMatch` addUTCTime 3600 startT
  tzid <- meeting %. "tzid" >>= asString
  tzid `shouldMatch` ("Europe/Berlin" :: String)
  -- A meeting whose end is 1h after start (formerly sent as "1h") still reads
  -- back with end_time = start_time + 3600s on the legacy path.
  let startTime2 = addUTCTime 7200 now
      endTime2 = addUTCTime 3600 startTime2
      newMeeting2 = defaultMeetingJson "Interop New (1h)" startTime2 endTime2 []
  meeting2 <- postMeetings owner newMeeting2 >>= getJSON 201
  (meetingId2, domain2) <- getMeetingIdAndDomain meeting2
  legacy2 <- getMeetingV 16 owner domain2 meetingId2 >>= getJSON 200
  start2Str <- legacy2 %. "start_time" >>= asString
  end2Str <- legacy2 %. "end_time" >>= asString
  start2T <- assertJust ("could not parse start_time: " <> start2Str) $ iso8601ParseM @Maybe @UTCTime start2Str
  end2T <- assertJust ("could not parse end_time: " <> end2Str) $ iso8601ParseM @Maybe @UTCTime end2Str
  end2T `shouldMatch` addUTCTime 3600 start2T

-- | A meeting created via the legacy shape (@end_time@) is visible to V19
-- clients with @end_time@ and the injected default @tzid@ (Europe/Berlin).
testMeetingInteropLegacyToNew :: (HasCallStack) => App ()
testMeetingInteropLegacyToNew = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJsonLegacy "Interop Legacy" startTime endTime []
  meeting <- postMeetingsV 16 owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  -- V19 read shape: end_time is present, tzid is the injected default.
  modern <- getMeeting owner domain meetingId >>= getJSON 200
  startStr <- modern %. "start_time" >>= asString
  endStr <- modern %. "end_time" >>= asString
  startT <- assertJust ("could not parse start_time: " <> startStr) $ iso8601ParseM @Maybe @UTCTime startStr
  endT <- assertJust ("could not parse end_time: " <> endStr) $ iso8601ParseM @Maybe @UTCTime endStr
  endT `shouldMatch` addUTCTime 3600 startT
  tzid <- modern %. "tzid" >>= asString
  tzid `shouldMatch` ("Europe/Berlin" :: String)

-- | The V19 meeting object exposes a @type@ field
-- (@immediate@ or @scheduled@); type is required on create and not updatable.
testMeetingType :: (HasCallStack) => App ()
testMeetingType = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting =
        object
          [ "title" .= ("Typed Meeting" :: String),
            "start_time" .= startTime,
            "end_time" .= endTime,
            "tzid" .= ("Europe/Berlin" :: String),
            "type" .= ("immediate" :: String),
            "invited_emails" .= ([] :: [String])
          ]
  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  fetched <- getMeeting owner domain meetingId >>= getJSON 200
  mtype <- fetched %. "type" >>= asString
  mtype `shouldMatch` ("immediate" :: String)

  -- The type is set at creation and cannot be changed (WPB-29119): an
  -- update carrying only @type@ decodes to an empty update and is rejected.
  putMeeting owner domain meetingId (object ["type" .= ("scheduled" :: String)]) >>= assertLabel 403 "invalid-op"
  unchanged <- getMeeting owner domain meetingId >>= getJSON 200
  unchangedType <- unchanged %. "type" >>= asString
  unchangedType `shouldMatch` ("immediate" :: String)

  -- V18-pinned reads carry no @type@ field.
  legacy <- getMeetingV 18 owner domain meetingId >>= getJSON 200
  assertFieldMissing legacy "type"

  -- An unknown type is rejected at decode time.
  let badMeeting =
        object
          [ "title" .= ("Typed Meeting" :: String),
            "start_time" .= startTime,
            "end_time" .= endTime,
            "tzid" .= ("Europe/Berlin" :: String),
            "type" .= ("urgent" :: String),
            "invited_emails" .= ([] :: [String])
          ]
  postMeetings owner badMeeting >>= assertStatus 400

-- | WPB-29361: the V19 meeting object always exposes a @link@ join link
-- carrying the meeting's join code as @key@/@code@ query parameters. Creating
-- a meeting in a mode that cannot produce a link (cassandra-only code store,
-- or no join-link URI configured for the domain) fails with 500
-- @link-unavailable@. Legacy endpoint shapes (V16/V18) never carry @link@.
testMeetingLink :: (HasCallStack) => App ()
testMeetingLink = do
  -- The code store must be able to hold meeting codes (they are
  -- Postgres-only, so dualwrite serves links too) and a join-link URI must be
  -- configured for the user's domain; otherwise meeting creation fails.
  cfg <- readServiceConfig Galley
  codeStorage <- cfg %. "postgresMigration.conversationCodes" >>= asString
  -- Mirror 'MeetingsSubsystem.Interpreter.codeURIBase': single-ingress
  -- 'conversationCodeURI' first, then the per-domain 'multiIngress' entry;
  -- a Null value counts as unset.
  mBase <- do
    mSingle <- lookupField cfg "settings.conversationCodeURI" >>= maybe (pure Nothing) asStringM
    case mSingle of
      Just uri -> pure (Just uri)
      Nothing -> do
        mMulti <- lookupField cfg "settings.multiIngress"
        ownDomain <- asString OwnDomain
        maybe (pure Nothing) (`lookupField` ownDomain) mMulti >>= maybe (pure Nothing) asStringM
  let supportsMeetingCodes = codeStorage /= "cassandra"
      meetingBase b =
        let normalized = if "/" `isSuffixOf` b then init b else b
         in if "/conversation-join" `isSuffixOf` normalized
              then take (length normalized - length ("/conversation-join" :: String)) normalized <> "/meeting-join"
              else normalized

  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Linked Meeting" startTime endTime []
  case (mBase, supportsMeetingCodes) of
    (Just baseURI, True) -> do
      meeting <- postMeetings owner newMeeting >>= getJSON 201
      (meetingId, domain) <- getMeetingIdAndDomain meeting
      link <- meeting %. "link" >>= asString
      -- Mirror 'API.mkMeetingLink', which rewrites the base's
      -- @conversation-join@ suffix to @meeting-join@ and appends the code key,
      -- the live join-code value and the domain as query parameters.
      let expected = meetingBase baseURI <> "/\\?key=[A-Za-z0-9_-]{20}&code=[A-Za-z0-9_-]{6,20}&domain=" <> domain
      assertBool ("unexpected meeting link: " <> link) (link =~ expected)

      fetched <- getMeeting owner domain meetingId >>= getJSON 200
      fetchedLink <- fetched %. "link" >>= asString
      assertBool ("unexpected fetched meeting link: " <> fetchedLink) (fetchedLink =~ expected)

      listResp <- getMeetingsList owner
      assertSuccess listResp
      meetingsList <- listResp.json & asList
      listedLink <- head meetingsList %. "link" >>= asString
      assertBool ("unexpected listed meeting link: " <> listedLink) (listedLink =~ expected)

      -- V17/V18-pinned reads carry no @link@ field.
      legacy <- getMeetingV 18 owner domain meetingId >>= getJSON 200
      assertFieldMissing legacy "link"
      legacyV16 <- getMeetingV 16 owner domain meetingId >>= getJSON 200
      assertFieldMissing legacyV16 "link"

      deleteMeeting owner domain meetingId >>= assertStatus 200
      getMeeting owner domain meetingId >>= assertStatus 404
    _ -> do
      -- Either no join-link URI is configured for the user's domain, or the
      -- code store cannot hold meeting codes; creation fails closed.
      postMeetings owner newMeeting >>= assertLabel 500 "link-unavailable"

-- | WPB-29361: in multi-ingress mode a meeting created by a user whose domain
-- has no configured join-link URI cannot get a link, so creation fails closed
-- with 500 @link-unavailable@ (the old fallback would have fabricated one).
-- Holds regardless of code-storage mode.
testMeetingLinkMultiIngress :: (HasCallStack) => App ()
testMeetingLinkMultiIngress =
  withModifiedBackend
    ( def
        { galleyCfg = \conf ->
            conf
              & setField "settings.conversationCodeURI" Null
              & setField
                "settings.multiIngress"
                (object ["red.example.com" .= ("https://red.example.com/conversation-join/" :: String)])
        }
    )
    $ \domain -> do
      (owner, _tid, _members) <- createTeam domain 1
      now <- liftIO getCurrentTime
      let newMeeting = defaultMeetingJson "Multi Ingress Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []
      -- The dynamic backend's domain is not in the multiIngress map.
      postMeetings owner newMeeting >>= assertLabel 500 "link-unavailable"

-- | A meeting created via the V18 shape (no @type@) is readable via V19 and
-- carries the stored default type @scheduled@.
testMeetingInteropV18ToV19 :: (HasCallStack) => App ()
testMeetingInteropV18ToV19 = do
  (owner, _tid, _members) <- createTeam OwnDomain 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting =
        object
          [ "title" .= ("Interop V18" :: String),
            "start_time" .= startTime,
            "end_time" .= endTime,
            "tzid" .= ("Europe/Berlin" :: String),
            "invited_emails" .= ([] :: [String])
          ]
  meeting <- postMeetingsV 18 owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  modern <- getMeeting owner domain meetingId >>= getJSON 200
  mtype <- modern %. "type" >>= asString
  mtype `shouldMatch` ("scheduled" :: String)

-- | WPB-28216: refreshing a meeting's join link recreates the join code
-- (rotating the code embedded in the @link@ URL), revokes the meeting
-- conversation's guest link, and enforces creator-only access.
testMeetingLinkRefresh :: (HasCallStack) => App ()
testMeetingLinkRefresh = withLicensedBackend $ \dom -> do
  (owner, tid, _members) <- createTeam dom 1
  setMeetingsPremium owner tid "enabled" (True, False, False)
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Refresh Integration" startTime endTime []

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  titleBefore <- meeting %. "title" >>= asString
  linkBefore <- meeting %. "link" >>= asString

  conv <- meeting %. "conversation"

  -- Plant a guest link on the meeting conversation; refresh must revoke it.
  postConversationCode owner conv Nothing Nothing >>= assertSuccess
  getConversationCode owner conv Nothing >>= assertStatus 200

  refreshed <- postMeetingLinkRefresh owner domain meetingId (object []) >>= getJSON 200
  -- V19 MeetingWithConversation flattens the meeting fields to the top level.
  refreshedTitle <- refreshed %. "title" >>= asString
  refreshedTitle `shouldMatch` titleBefore
  linkAfter <- refreshed %. "link" >>= asString

  -- The refresh rotates the code carried by the link URL.
  linkAfter `shouldNotMatch` linkBefore
  let (keyBefore, codeBefore) = linkKeyAndCode linkBefore
      (keyAfter, codeAfter) = linkKeyAndCode linkAfter
  -- The stale (pre-refresh) link code no longer resolves: the key is
  -- stable across the refresh, the rotated code value is what kills it.
  postMeetingJoin owner domain keyBefore codeBefore Nothing >>= assertLabel 404 "meeting-not-found"
  postMeetingJoin owner domain keyAfter codeAfter Nothing >>= assertStatus 200

  -- The meeting conversation's guest link is revoked.
  getConversationCode owner conv Nothing >>= assertLabel 404 "no-conversation-code"

  -- Only the creator may refresh.
  (otherUser, _, _) <- createTeam dom 1
  postMeetingLinkRefresh otherUser domain meetingId (object []) >>= assertStatus 404

  -- Refreshing a deleted meeting yields 404.
  deleteMeeting owner domain meetingId >>= assertStatus 200
  postMeetingLinkRefresh owner domain meetingId (object []) >>= assertStatus 404

  -- A too-short password is rejected by the request schema (min length 8).
  meeting2 <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId2, domain2) <- getMeetingIdAndDomain meeting2
  postMeetingLinkRefresh owner domain2 meetingId2 (object ["password" .= ("short7" :: String)]) >>= assertStatus 400

-- | Run the dynamic backend with a licence whose meetings flags are the given
-- triple @(invitation_links, emails_sending, calendars_integration)@: the CLI's
-- example payload is patched with the requested flags, so tests can exercise
-- flag combinations independently (e.g. join links licensed while email
-- sending is off). Also exposes the backend resource (e.g. for
-- 'Testlib.PG.execSql', which needs the backend's Postgres dbname).
withLicensedBackendFlagsR :: (HasCallStack) => Bool -> Bool -> Bool -> (BackendResource -> String -> App a) -> App a
withLicensedBackendFlagsR invitationLinks emailsSending calendarsIntegration k = do
  resourcePool <- asks (.resourcePool)
  runCodensity (acquireResources 1 resourcePool) $ \[backend] -> do
    let dom = backend.berDomain
    payload <- licensedPayloadFor dom (invitationLinks, emailsSending, calendarsIntegration)
    let overrides =
          def
            { galleyCfg = setField "settings.license" payload
            }
    runCodensity (startDynamicBackend backend overrides) $ \_ -> k backend dom

-- | Licensed backend with all meetings flags enabled.
withLicensedBackend :: (HasCallStack) => (String -> App a) -> App a
withLicensedBackend = withLicensedBackendFlags True True True

-- | As 'withLicensedBackendFlags', but also exposes the backend resource (e.g.
-- for 'Testlib.PG.execSql', which needs the backend's Postgres dbname).
withLicensedBackendR :: (HasCallStack) => (BackendResource -> String -> App a) -> App a
withLicensedBackendR = withLicensedBackendFlagsR True True True

-- | Run the body against a dynamic backend whose galley is licensed with the
-- given meetings flags.
withLicensedBackendFlags ::
  (HasCallStack) => Bool -> Bool -> Bool -> (String -> App a) -> App a
withLicensedBackendFlags invitationLinks emailsSending calendarsIntegration k =
  withLicensedBackendFlagsR invitationLinks emailsSending calendarsIntegration (\_ dom -> k dom)

-- | Produce a base64url licence payload from the licensing CLI's example,
-- with the three meetings flags overwritten by the given triple.
licensedPayloadFor :: String -> (Bool, Bool, Bool) -> App Text.Text
licensedPayloadFor dom (invitationLinks, emailsSending, calendarsIntegration) = do
  cli <- liftIO (fromMaybe "wire-licensing" <$> lookupEnv "WIRE_LICENSING_CLI")
  token <- liftIO (readProcess cli ["example", "full", "--domain", dom] "")
  value <- case A.decode' @A.Value (LBS.fromStrict (B64.decodeLenient (Text.encodeUtf8 (Text.strip (Text.pack token))))) of
    Just v -> pure v
    Nothing -> fail "failed to decode license payload as JSON"
  let meetingsFlag name = AL.key (fromString "license_content") . AL.key (fromString "meetings") . AL.key (fromString name)
      patched =
        value
          & meetingsFlag "invitation_links" . AL._Bool .~ invitationLinks
          & meetingsFlag "emails_sending" . AL._Bool .~ emailsSending
          & meetingsFlag "calendars_integration" . AL._Bool .~ calendarsIntegration
  -- Fail loudly if the CLI payload shape drifted and the meetings flags are
  -- missing, instead of silently deploying an unpatched license. Setting a
  -- flag to its current value is a legitimate no-op (`example full` enables
  -- all flags), so comparing the patched payload for inequality would misfire.
  unless
    ( has (meetingsFlag "invitation_links" . AL._Bool) value
        && has (meetingsFlag "emails_sending" . AL._Bool) value
        && has (meetingsFlag "calendars_integration" . AL._Bool) value
    )
    (fail "license payload shape drift: license_content.meetings flags missing or not boolean")
  pure (Text.decodeUtf8 (B64.encode (LBS.toStrict (A.encode patched))))

-- | Run on a dynamic backend (fully licensed or not) whose galley lists a
-- freshly registered OAuth client in @settings.meetings.calendarOAuthClients@.
-- The continuation gets the domain, that calendar client and another
-- registered OAuth app. Brig assigns client ids at registration, so the
-- backend is started twice on the same resource (its databases persist
-- across starts): once to register the clients, once with galley trusting
-- the calendar one.
withCalendarBackend :: (HasCallStack) => Bool -> (String -> String -> String -> App a) -> App a
withCalendarBackend licensed k = do
  resourcePool <- asks (.resourcePool)
  runCodensity (acquireResources 1 resourcePool) $ \[backend] -> do
    let dom = backend.berDomain
    (calendarCid, otherCid) <-
      runCodensity (startDynamicBackend backend def) $ \_ ->
        (,) <$> registerOAuthClient dom "google-calendar" <*> registerOAuthClient dom "other-app"
    license <-
      if licensed
        then setField "settings.license" <$> licensedPayloadFor dom (True, True, True)
        else pure pure
    let overrides =
          def
            { galleyCfg =
                license
                  >=> setField "settings.meetings.calendarOAuthClients" [calendarCid]
            }
    runCodensity (startDynamicBackend backend overrides) $ \_ -> k dom calendarCid otherCid
  where
    registerOAuthClient dom name =
      BrigI.createOAuthClient dom name calendarRedirectUri >>= getJSON 200 >>= (%. "client_id") >>= asString

calendarRedirectUri :: String
calendarRedirectUri = "https://example.com"

-- | An access token for the given OAuth client with the meeting scopes.
meetingsAccessToken :: (HasCallStack, MakesValue user) => user -> String -> App String
meetingsAccessToken user cid =
  generateAccessToken user cid ["write-only:meetings", "delete-only:meetings"] calendarRedirectUri
    >>= (%. "access_token")
    >>= asString

-- | Extract the (key, code) query parameters from a meeting join link URL
-- (@…/meeting-join/?key=\<key\>&code=\<code\>&domain=…@). The URL contains
-- exactly one @?@ and the three known parameters; missing parts yield @\"\"@.
linkKeyAndCode :: String -> (String, String)
linkKeyAndCode link = (lookupParam "key=", lookupParam "code=")
  where
    query = drop 1 (dropWhile (/= '?') link)
    params = splitOnChar '&' query
    splitOnChar sep = foldr step [[]]
      where
        step c acc@(x : xs)
          | c == sep = [] : acc
          | otherwise = (c : x) : xs
        step _ [] = []
    lookupParam p = case filter (p `isPrefixOf`) params of
      (x : _) -> drop (length p) x
      [] -> ""

-- | WPB-28216: @POST /meeting/{domain}/{key}/{code}/join@ joins a meeting
-- through its join link for any authenticated local user (re-joining is an
-- idempotent no-op) and enforces the optional password.
-- The code value is the rotating capability: stale values (superseded by a
-- refresh) yield 404.
testMeetingJoinByLink :: (HasCallStack) => App ()
testMeetingJoinByLink = withLicensedBackend $ \dom -> do
  (owner, tid, [bob]) <- createTeam dom 2
  setMeetingsPremium owner tid "enabled" (True, False, False)
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      newMeeting = defaultMeetingJson "Join Integration" startTime endTime []

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  link <- meeting %. "link" >>= asString

  -- A non-creator can resolve a passwordless link.
  title <- meeting %. "title" >>= asString
  let (oldKey, oldCode) = linkKeyAndCode link
  joined <- postMeetingJoin bob domain oldKey oldCode Nothing >>= getJSON 200
  joinedTitle <- joined %. "title" >>= asString
  joinedTitle `shouldMatch` title
  -- Password-protect the link via refresh; this rotates the code value.
  refreshed <- postMeetingLinkRefresh owner domain meetingId (object ["password" .= meetingLinkPassword]) >>= getJSON 200
  newLink <- refreshed %. "link" >>= asString
  let (newKey, newCode) = linkKeyAndCode newLink

  -- The stale (pre-refresh) code no longer resolves.
  postMeetingJoin bob domain oldKey oldCode Nothing >>= assertLabel 404 "meeting-not-found"
  postMeetingJoin bob domain newKey newCode Nothing >>= assertLabel 403 "invalid-meeting-password"
  postMeetingJoin bob domain newKey newCode (Just "wrongpass1") >>= assertLabel 403 "invalid-meeting-password"
  ok <- postMeetingJoin bob domain newKey newCode (Just meetingLinkPassword)
  assertStatus 200 ok

  -- Clearing the password makes the link passwordless again.
  clearedLink <- postMeetingLinkRefresh owner domain meetingId (object ["password" .= Null]) >>= getJSON 200 >>= (%. "link") >>= asString
  let (clearedKey, clearedCode) = linkKeyAndCode clearedLink
  postMeetingJoin bob domain clearedKey clearedCode Nothing >>= assertStatus 200

  -- A deleted meeting has no resolvable link.
  deleteMeeting owner domain meetingId >>= assertStatus 200
  postMeetingJoin bob domain clearedKey clearedCode Nothing >>= assertLabel 404 "meeting-not-found"

-- | WPB-28989: @GET /meeting/{domain}/{key}/{code}/code-check@ checks a
-- meeting join link unauthenticated (metadata only) and
-- @POST /meeting/{domain}/{key}/{code}/join@ joins the meeting's
-- conversation. No creator or conversation membership is required;
-- password-protected links require the matching password on both verbs.
testMeetingLinkJoin :: (HasCallStack) => App ()
testMeetingLinkJoin = withLicensedBackend $ \dom -> do
  -- Meeting join codes live in the Postgres code store only. In
  -- cassandra-only mode meeting creation fails closed with 500
  -- @link-unavailable@: assert that instead of the positive path below.
  codeStorage <- readServiceConfig Galley %. "postgresMigration.conversationCodes" >>= asString
  let isCassandraCodeStore = codeStorage == "cassandra"

  (alice, tid, [bob]) <- createTeam dom 2
  setMeetingsPremium alice tid "enabled" (True, False, False)
  now <- liftIO getCurrentTime
  let newMeeting = defaultMeetingJson "Link Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []
  when isCassandraCodeStore $ do
    -- Creation fails closed: no code store, no link.
    postMeetings alice newMeeting >>= assertLabel 500 "link-unavailable"
    -- Fail closed with format-valid but unknown key/code (Key is exactly 20
    -- base64url chars, Value 6-20): nothing resolves.
    domain <- objDomain alice
    let key = replicate 20 'A'
        code = replicate 12 'A'
    getMeetingCodeCheck bob domain key code Nothing >>= assertLabel 404 "meeting-not-found"
    postMeetingJoin bob domain key code Nothing >>= assertLabel 404 "meeting-not-found"

  unless isCassandraCodeStore $ do
    meeting <- postMeetings alice newMeeting >>= getJSON 201
    (meetingId, domain) <- getMeetingIdAndDomain meeting
    link <- meeting %. "link" >>= asString
    do
      let (key, code) = linkKeyAndCode link
      title <- meeting %. "title" >>= asString

      -- GET resolves the link read-only for a user who is neither creator
      -- nor member: no membership change.
      -- Unauthenticated metadata preview: title, time, recurrence.
      fetched <- getMeetingCodeCheck bob domain key code Nothing >>= getJSON 200
      fetched %. "title" `shouldMatch` title
      fetched %. "start_time" `shouldMatch` (meeting %. "start_time")
      fetched %. "end_time" `shouldMatch` (meeting %. "end_time")
      fetched %. "tzid" `shouldMatch` (meeting %. "tzid")
      -- no identity leakage: the preview carries no conversation or id
      assertFieldMissing fetched "conversation"
      assertFieldMissing fetched "qualified_id"
      convQid <- meeting %. "conversation" %. "qualified_id"
      convBefore <- getConversation alice convQid >>= getJSON 200
      othersBefore <- convBefore %. "members.others" & asList
      othersBefore `shouldMatchSet` ([] :: [Value])

      -- POST joins the meeting conversation and returns meeting + conversation
      joined <- postMeetingJoin bob domain key code Nothing >>= getJSON 200
      joined %. "qualified_id" %. "id" `shouldMatch` meetingId
      assertConversationMatchesLegacy joined

      -- Bob is now a member of the meeting conversation: his own view shows
      -- himself as member (members.self), and alice's view shows him in others.
      joinedConvQid <- joined %. "conversation" %. "qualified_id"
      convAsBob <- getConversation bob joinedConvQid >>= getJSON 200
      convAsBob %. "members" %. "self" %. "qualified_id" `shouldMatch` objQidObject bob
      convAsAlice <- getConversation alice joinedConvQid >>= getJSON 200
      others <- convAsAlice %. "members.others" & asList
      bobQid <- objQidObject bob
      otherIds <- for others (%. "qualified_id")
      otherIds `shouldMatchSet` [bobQid]

      -- Password matrix: the password gates resolving and joining.
      refreshed <- postMeetingLinkRefresh alice domain meetingId (object ["password" .= meetingLinkPassword]) >>= getJSON 200
      newLink <- refreshed %. "link" >>= asString
      let (newKey, newCode) = linkKeyAndCode newLink
      -- GET without the password is rejected.
      getMeetingCodeCheck bob domain newKey newCode Nothing >>= assertLabel 403 "invalid-meeting-password"
      -- GET with a wrong password is rejected.
      getMeetingCodeCheck bob domain newKey newCode (Just "wrongsecret8") >>= assertLabel 403 "invalid-meeting-password"
      -- GET with the correct password resolves.
      getMeetingCodeCheck bob domain newKey newCode (Just meetingLinkPassword) >>= assertStatus 200
      -- POST without the password is rejected.
      postMeetingJoin bob domain newKey newCode Nothing >>= assertLabel 403 "invalid-meeting-password"
      -- POST with the correct password joins (idempotent for the member).
      postMeetingJoin bob domain newKey newCode (Just meetingLinkPassword) >>= assertStatus 200
      -- The stale (pre-refresh) code value no longer resolves.
      getMeetingCodeCheck bob domain key code Nothing >>= assertLabel 404 "meeting-not-found"

-- | A temporary guest (brig ephemeral account created via the anonymous
-- @POST /register@ flow, what the webapp's "Join as Temporary Guest" uses)
-- can resolve a meeting join link and join the meeting conversation without
-- being a team member. Refreshing the link rotates the code so the stale
-- value stops working, while an already-joined guest keeps their membership.
testMeetingLinkTempGuest :: (HasCallStack) => App ()
testMeetingLinkTempGuest = withLicensedBackend $ \dom -> do
  -- Meeting join codes live in the Postgres code store only: a cassandra-only
  -- code store cannot hold them, so meeting creation fails closed with 500
  -- @link-unavailable@. Assert that instead of the positive path below; the
  -- unknown-key/code 404s are covered by 'testMeetingLinkJoinNotFound' in
  -- every mode.
  codeStorage <- readServiceConfig Galley %. "postgresMigration.conversationCodes" >>= asString
  let isCassandraCodeStore = codeStorage == "cassandra"

  (owner, tid, _) <- createTeam dom 1
  setMeetingsPremium owner tid "enabled" (True, False, False)

  when isCassandraCodeStore $ do
    -- Creation fails closed: no code store, no link.
    now <- liftIO getCurrentTime
    postMeetings owner (defaultMeetingJson "Team Standup" (addUTCTime 3600 now) (addUTCTime 7200 now) [])
      >>= assertLabel 500 "link-unavailable"

  unless isCassandraCodeStore $ do
    meeting <- createDefaultMeeting owner
    (meetingId, domain) <- getMeetingIdAndDomain meeting
    mLink <- lookupField meeting "link" >>= maybe (pure Nothing) asStringM
    link <- case mLink of
      Nothing -> assertFailure "meeting response has no join link (join-link URI configured for this backend?)"
      Just l -> pure l
    let (key, code) = linkKeyAndCode link
    title <- meeting %. "title" >>= asString

    -- The temporary guest is an ephemeral account: no email/phone/SSO,
    -- expiring after the server session token timeout (24h in prod; the
    -- integration environment overrides it to a few seconds).
    guest <- ephemeralUser dom
    expiresAtStr <- guest %. "expires_at" >>= asString
    expiresAt <-
      assertJust ("could not parse expires_at: " <> expiresAtStr)
        $ iso8601ParseM @Maybe @UTCTime expiresAtStr
    sessionTokenTimeout <- asInt $ readServiceConfig Brig %. "zauth.authSettings.sessionTokenTimeout"
    sampledAt <- liftIO getCurrentTime
    -- expires_at is stamped by brig at registration time, so the observed
    -- remaining time is the configured timeout minus the elapsed calls.
    -- The band absorbs the registration round-trip and the ordering of
    -- the two clock reads; a tight symmetric window would flake.
    let timeoutSeconds = fromIntegral (sessionTokenTimeout :: Int) :: Double
        ttlSeconds = realToFrac (diffUTCTime expiresAt sampledAt) :: Double
    unless (ttlSeconds > timeoutSeconds - 10 && ttlSeconds <= timeoutSeconds + 1)
      $ assertFailure
        ( "expected ephemeral expiry ~sessionTokenTimeout ("
            <> show sessionTokenTimeout
            <> "s), got "
            <> show ttlSeconds
            <> "s"
        )

    -- Unauthenticated metadata preview works for the guest before joining.
    fetched <- getMeetingCodeCheck guest domain key code Nothing >>= getJSON 200
    fetched %. "title" `shouldMatch` title
    fetched %. "start_time" `shouldMatch` (meeting %. "start_time")
    fetched %. "end_time" `shouldMatch` (meeting %. "end_time")

    -- The guest joins the meeting conversation (MLS) and thereby the call.
    joined <- postMeetingJoin guest domain key code Nothing >>= getJSON 200
    joined %. "qualified_id" %. "id" `shouldMatch` meetingId
    -- Pin the join response's membership view: members.others lists the
    -- pre-existing members (the owner) and never the joiner —
    -- Wire.StoredConversation.conversationView filters the viewer out of
    -- others.
    ownerQid <- objQidObject owner
    joinedOthers <- joined %. "conversation" %. "members" %. "others" & asList
    joinedOtherIds <- for joinedOthers (%. "qualified_id")
    joinedOtherIds `shouldMatchSet` [ownerQid]

    -- Membership: the guest's own view shows members.self, and the
    -- owner's view lists the guest in members.others.
    joinedConvQid <- joined %. "conversation" %. "qualified_id"
    convAsGuest <- getConversation guest joinedConvQid >>= getJSON 200
    convAsGuest %. "members" %. "self" %. "qualified_id" `shouldMatch` objQidObject guest
    convAsOwner <- getConversation owner joinedConvQid >>= getJSON 200
    others <- convAsOwner %. "members.others" & asList
    guestQid <- objQidObject guest
    otherIds <- for others (%. "qualified_id")
    otherIds `shouldMatchSet` [guestQid]

    -- Refreshing the link rotates the code: the stale value stops
    -- granting access, while the joined guest keeps their membership.
    refreshed <- postMeetingLinkRefresh owner domain meetingId (object ["password" .= meetingLinkPassword]) >>= getJSON 200
    newLink <- refreshed %. "link" >>= asString
    let (newKey, newCode) = linkKeyAndCode newLink
    postMeetingJoin guest domain key code Nothing >>= assertLabel 404 "meeting-not-found"
    -- Rotation wins over password validity: the correct password cannot
    -- resurrect the stale code value.
    postMeetingJoin guest domain key code (Just meetingLinkPassword) >>= assertLabel 404 "meeting-not-found"

    -- A second temporary guest joins via the refreshed link+password.
    guest2 <- ephemeralUser dom
    postMeetingJoin guest2 domain newKey newCode Nothing >>= assertLabel 403 "invalid-meeting-password"
    postMeetingJoin guest2 domain newKey newCode (Just meetingLinkPassword) >>= assertStatus 200

    -- The first guest remains a conversation member after the refresh.
    convAsOwnerAfter <- getConversation owner joinedConvQid >>= getJSON 200
    othersAfter <- convAsOwnerAfter %. "members.others" & asList
    otherIdsAfter <- for othersAfter (%. "qualified_id")
    guest2Qid <- objQidObject guest2
    otherIdsAfter `shouldMatchSet` [guestQid, guest2Qid]

-- | Access-role updates on meeting conversations are rejected: the roles are
-- owned by the meetings subsystem (the stored 'GuestAccessRole' is what lets
-- temporary guests join, see WPB-27191), and a client rewrite via
-- @PUT \/conversations\/{cnv}\/access@ would strip that role.
testMeetingAccessUpdateRejected :: (HasCallStack) => App ()
testMeetingAccessUpdateRejected = do
  (owner, _tid, _) <- createTeam OwnDomain 1
  meeting <- createDefaultMeeting owner
  convQid <- meeting %. "conversation" %. "qualified_id"

  let update =
        [ "access" .= ["invite", "code"],
          "access_role" .= ["team_member", "non_team_member", "service"]
        ]
  updateAccess owner convQid update >>= assertLabel 403 "invalid-op"

  -- Roles unchanged: guest is still admitted (no partial write happened).
  conv <- getConversation owner convQid >>= getJSON 200
  roles <- conv %. "access_role" & asList >>= traverse asString
  roles `shouldMatchSet` ["team_member", "non_team_member", "guest", "service"]

-- | @POST /meetings@ accepts an optional @password@ that
-- password-protects the join link/code at creation time; short passwords are
-- rejected at decode time.
testMeetingCreatePassword :: (HasCallStack) => App ()
testMeetingCreatePassword = withLicensedBackend $ \dom -> do
  (owner, tid, [bob]) <- createTeam dom 2
  setMeetingsPremium owner tid "enabled" (True, False, False)
  domain <- objDomain owner
  now <- liftIO getCurrentTime
  let newMeeting =
        object
          [ "title" .= ("Password Created Meeting" :: String),
            "start_time" .= addUTCTime 3600 now,
            "end_time" .= addUTCTime 7200 now,
            "tzid" .= ("Europe/Berlin" :: String),
            "type" .= ("scheduled" :: String),
            "invited_emails" .= ([] :: [String]),
            "password" .= meetingLinkPassword
          ]

  -- A too-short password is rejected by the request schema.
  shortPwMeeting <- setField "password" ("short7" :: String) newMeeting
  postMeetings owner shortPwMeeting >>= assertStatus 400

  meeting <- postMeetings owner newMeeting >>= getJSON 201
  link <- meeting %. "link" >>= asString
  do
    meeting %. "has_password" `shouldMatch` True
    let (key, code) = linkKeyAndCode link
    -- POST join without / wrong password is rejected; correct password joins.
    postMeetingJoin bob domain key code Nothing >>= assertLabel 403 "invalid-meeting-password"
    postMeetingJoin bob domain key code (Just "wrongpass1") >>= assertLabel 403 "invalid-meeting-password"
    postMeetingJoin bob domain key code (Just meetingLinkPassword) >>= assertStatus 200
    -- GET code-check enforces the same password.
    getMeetingCodeCheck bob domain key code Nothing >>= assertLabel 403 "invalid-meeting-password"
    getMeetingCodeCheck bob domain key code (Just meetingLinkPassword) >>= assertStatus 200

testMeetingLinkJoinNotFound :: (HasCallStack) => App ()
testMeetingLinkJoinNotFound = withLicensedBackend $ \dom -> do
  (alice, _tid, _members) <- createTeam dom 1
  domain <- objDomain alice
  -- Format-valid but unknown credentials (Key: exactly 20 base64url chars,
  -- Value: 6-20); no code row exists for the key, so both verbs 404.
  let key = replicate 20 'A'
      code = replicate 12 'A'
  getMeetingCodeCheck alice domain key code Nothing >>= assertLabel 404 "meeting-not-found"
  postMeetingJoin alice domain key code Nothing >>= assertLabel 404 "meeting-not-found"

-- | WPB-30742: on an unlicensed deployment (the default static backend),
-- @meetingsPremium@ is clamped to disabled, so resolving a real meeting's
-- join link returns 403 id-feature-error, while unknown keys return
-- 404 meeting-not-found. Meeting creation is NOT gated.
testMeetingJoinByLinkUnlicensed :: (HasCallStack) => App ()
testMeetingJoinByLinkUnlicensed = do
  (owner, _tid, [bob]) <- createTeam OwnDomain 2
  now <- liftIO getCurrentTime
  meeting <-
    postMeetings owner (defaultMeetingJson "Paywalled Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) [])
      >>= getJSON 201
  (_, domain) <- getMeetingIdAndDomain meeting
  mLink <- lookupField meeting "link" >>= maybe (pure Nothing) asStringM
  let unkKey = replicate 20 'A'
      unkCode = replicate 12 'A'
      (key, code) = maybe (unkKey, unkCode) linkKeyAndCode mLink
  -- The meeting was created fine (201 above), but both link verbs are gated:
  getMeetingCodeCheck bob domain key code Nothing >>= assertLabel 403 "id-feature-error"
  postMeetingJoin bob domain key code Nothing >>= assertLabel 403 "id-feature-error"
  -- Format-valid unknown keys return 404 meeting-not-found.
  getMeetingCodeCheck bob domain unkKey unkCode Nothing >>= assertLabel 404 "meeting-not-found"
  postMeetingJoin bob domain unkKey unkCode Nothing >>= assertLabel 404 "meeting-not-found"

-- | WPB-30742: join-by-link is gated per owning team via @meetingsPremium@.
testMeetingJoinByLinkPerTeamFeatureFlag :: (HasCallStack) => App ()
testMeetingJoinByLinkPerTeamFeatureFlag = withLicensedBackend $ \dom -> do
  (ownerA, tidA, [memberA]) <- createTeam dom 2
  (ownerB, tidB, _) <- createTeam dom 1
  setMeetingsPremium ownerA tidA "enabled" (True, False, False)
  setMeetingsPremium ownerB tidB "enabled" (False, True, True)

  meetingA <- createDefaultMeeting ownerA
  (_, domainA) <- getMeetingIdAndDomain meetingA
  (keyA, codeA) <- linkKeyAndCode <$> (meetingA %. "link" >>= asString)

  meetingB <- createDefaultMeeting ownerB
  (_, domainB) <- getMeetingIdAndDomain meetingB
  (keyB, codeB) <- linkKeyAndCode <$> (meetingB %. "link" >>= asString)

  getMeetingCodeCheck memberA domainA keyA codeA Nothing >>= assertStatus 200
  postMeetingJoin memberA domainA keyA codeA Nothing >>= assertStatus 200

  getMeetingCodeCheck memberA domainB keyB codeB Nothing >>= assertLabel 403 "id-feature-error"
  postMeetingJoin memberA domainB keyB codeB Nothing >>= assertLabel 403 "id-feature-error"

  -- Disabling Team A's invitation_links immediately blocks its join link.
  setMeetingsPremium ownerA tidA "enabled" (False, False, False)
  getMeetingCodeCheck memberA domainA keyA codeA Nothing >>= assertLabel 403 "id-feature-error"
  postMeetingJoin memberA domainA keyA codeA Nothing >>= assertLabel 403 "id-feature-error"

-- | WPB-30742: externally-managed calendar meeting creation is gated per
-- creator's team via @meetingsPremium.calendars_integration@.
testMeetingCalendarPerTeamFeatureFlag :: (HasCallStack) => App ()
testMeetingCalendarPerTeamFeatureFlag = withCalendarBackend True $ \dom calendarCid _ -> do
  (ownerA, tidA, _) <- createTeam dom 1
  (ownerB, _tidB, _) <- createTeam dom 1
  setMeetingsPremium ownerA tidA "enabled" (False, False, True)

  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
  calendarMeeting <-
    setField "externally_calendar_id" ("cal-1" :: String)
      =<< setField "externally_calendar_event_id" ("evt-1" :: String)
      =<< setField
        "externally_managed_by"
        ("google_calendar" :: String)
        (defaultMeetingJson "Per-Team Calendar Meeting" startTime endTime [])

  tokenA <- meetingsAccessToken ownerA calendarCid
  tokenB <- meetingsAccessToken ownerB calendarCid
  postMeetingsOAuth ownerA tokenA calendarMeeting >>= assertStatus 201
  postMeetingsOAuth ownerB tokenB calendarMeeting >>= assertLabel 403 "id-feature-error"

-- | WPB-30011: on a deployment whose license does not cover calendar
-- integration, calendar-managed meeting creation returns 403
-- id-feature-error even for the calendar OAuth client with both calendar
-- fields present.
testMeetingCalendarPaywalled :: (HasCallStack) => App ()
testMeetingCalendarPaywalled = withCalendarBackend False $ \dom calendarCid _ -> do
  (owner, _tid, _members) <- createTeam dom 1
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
  token <- meetingsAccessToken owner calendarCid
  forM_ ["google_calendar", "outlook"] $ \mgr -> do
    body <-
      setField "externally_managed_by" mgr
        =<< setField "externally_calendar_id" ("cal-1" :: String)
        =<< setField
          "externally_calendar_event_id"
          ("evt-1" :: String)
          (defaultMeetingJson "Paywalled Calendar Meeting" startTime endTime [])
    postMeetingsOAuth owner token body >>= assertLabel 403 "id-feature-error"

-- | Google-Calendar add-on flows: the calendar integration (an OAuth access
-- token issued to the OAuth client listed in galley's
-- @settings.meetings.calendarOAuthClients@) creates a @google_calendar@-managed
-- meeting and can update it, while Wire clients (ZAuth with a connection) get
-- @403 externally-managed-by-calendar@ on every mutation of it and other OAuth
-- apps @400 invalid-op@, even when they present the calendar's client id
-- themselves: nginz sets @Z-OAuth-Client@ from the verified token only.
-- @wire@-managed meetings keep the previous behavior for Wire clients and
-- other OAuth apps, and are off limits to the calendar integration.
testMeetingGoogleCalendarManaged :: (HasCallStack) => App ()
testMeetingGoogleCalendarManaged = withCalendarBackend True $ \dom calendarCid otherCid -> do
  (owner, tid, _members) <- createTeam dom 1
  setMeetingsPremium owner tid "enabled" (False, False, True)
  now <- liftIO getCurrentTime
  let startTime = addUTCTime 3600 now
      endTime = addUTCTime 7200 now
      -- What an impostor would add to pass for the calendar integration.
      spoofedCalendar = [("Z-OAuth-Client", calendarCid), ("Z-Client", "Calendar")]

  calendarToken <- meetingsAccessToken owner calendarCid
  otherToken <- meetingsAccessToken owner otherCid
  zauthToken <- Nginz.login dom (owner %. "email") defPassword >>= getJSON 200 >>= (%. "access_token") & asString

  -- The calendar integration creates a calendar-managed meeting: 201, field echoed.
  calendarMeeting <-
    setField "externally_calendar_id" ("cal-1" :: String)
      =<< setField "externally_calendar_event_id" ("evt-1" :: String)
      =<< setField
        "externally_managed_by"
        ("google_calendar" :: String)
        (defaultMeetingJson "Calendar Meeting" startTime endTime [])
  created <- postMeetingsOAuth owner calendarToken calendarMeeting
  assertSuccess created
  meeting <- getJSON 201 created
  meeting %. "externally_managed_by" `shouldMatch` ("google_calendar" :: String)
  (meetingId, domain) <- getMeetingIdAndDomain meeting
  let meetingPath = joinHttpPath ["meetings", domain, meetingId]

  -- The calendar integration can update it.
  putMeetingOAuth owner calendarToken domain meetingId (object ["title" .= ("Rescheduled by Calendar" :: String)]) >>= assertSuccess

  -- Wire clients (ZAuth with a connection) may not mutate it, spoofed
  -- headers or not.
  putMeeting owner domain meetingId (object ["title" .= ("Hacked" :: String)]) >>= assertLabel 403 "externally-managed-by-calendar"
  meetingBearerRequest "PUT" owner zauthToken spoofedCalendar meetingPath (Just (object ["title" .= ("Spoofed" :: String)]))
    >>= assertLabel 403 "externally-managed-by-calendar"
  postMeetingLinkRefresh owner domain meetingId (object []) >>= assertLabel 403 "externally-managed-by-calendar"
  postMeetingInvitation owner domain meetingId (object ["emails" .= (["someone@example.com" :: String])]) >>= assertLabel 403 "externally-managed-by-calendar"
  deleteMeeting owner domain meetingId >>= assertLabel 403 "externally-managed-by-calendar"

  -- Neither may another OAuth app the user granted the meeting scopes, not
  -- even claiming the calendar's client id: nginz overwrites Z-OAuth-Client
  -- with the client the token was issued to.
  putMeetingOAuth owner otherToken domain meetingId (object ["title" .= ("Hijacked" :: String)]) >>= assertLabel 400 "invalid-op"
  meetingBearerRequest "PUT" owner otherToken spoofedCalendar meetingPath (Just (object ["title" .= ("Spoofed" :: String)]))
    >>= assertLabel 400 "invalid-op"
  meetingBearerRequest "DELETE" owner otherToken spoofedCalendar meetingPath Nothing
    >>= assertLabel 400 "invalid-op"

  -- A wire-managed meeting (default for cookie sessions) keeps the old rules:
  -- the owner mutates it with a session ...
  wireCreated <- postMeetings owner (defaultMeetingJson "Wire Meeting" startTime endTime [])
  assertSuccess wireCreated
  wireMeeting <- getJSON 201 wireCreated
  (wireId, wireDomain) <- getMeetingIdAndDomain wireMeeting
  putMeeting owner wireDomain wireId (object ["title" .= ("Updated by Wire" :: String)]) >>= assertSuccess
  deleteMeeting owner wireDomain wireId >>= assertSuccess

  -- ... and so can another OAuth app; the calendar integration may not
  -- touch it (400 invalid-op).
  wireCreated2 <- postMeetings owner (defaultMeetingJson "Wire Meeting 2" startTime endTime [])
  wireMeeting2 <- getJSON 201 wireCreated2
  (wireId2, wireDomain2) <- getMeetingIdAndDomain wireMeeting2
  let wireMeetingPath = joinHttpPath ["meetings", wireDomain2, wireId2]
  putMeetingOAuth owner otherToken wireDomain2 wireId2 (object ["title" .= ("Updated by another app" :: String)]) >>= assertSuccess
  putMeetingOAuth owner calendarToken wireDomain2 wireId2 (object ["title" .= ("Hijacked" :: String)]) >>= assertLabel 400 "invalid-op"

  -- nginz drops a Wire client's own Z-OAuth-Client: were it forwarded,
  -- galley would take the caller for the calendar integration and answer
  -- 400 invalid-op as above.
  meetingBearerRequest "PUT" owner zauthToken spoofedCalendar wireMeetingPath (Just (object ["title" .= ("Wire client with spoofed header" :: String)]))
    >>= assertSuccess

  -- Calendar-managed creates by another OAuth app: 400 invalid-op, with or
  -- without the calendar's client id claimed in the headers.
  postMeetingsOAuth owner otherToken calendarMeeting >>= assertLabel 400 "invalid-op"
  meetingBearerRequest "POST" owner otherToken spoofedCalendar "/meetings" (Just calendarMeeting)
    >>= assertLabel 400 "invalid-op"

  -- Wire-session creates must not carry calendar fields: 400 invalid-op.
  wireWithCalendarField <-
    setField
      "externally_calendar_event_id"
      ("evt-from-wire" :: String)
      (defaultMeetingJson "Wire with calendar field" startTime endTime [])
  postMeetings owner wireWithCalendarField >>= assertLabel 400 "invalid-op"

  -- ... nor create a google_calendar-managed meeting through a Wire session
  -- (403 externally-managed-by-calendar takes precedence).
  calendarViaWire <- setField "externally_managed_by" ("google_calendar" :: String) (defaultMeetingJson "Calendar via Wire" startTime endTime [])
  postMeetings owner calendarViaWire >>= assertLabel 403 "externally-managed-by-calendar"

  -- An outlook-managed meeting behaves like a google_calendar one: 201 with
  -- externally_managed_by echoed.
  outlookMeeting <- setField "externally_managed_by" ("outlook" :: String) (defaultMeetingJson "Outlook Meeting" startTime endTime [])
  outlookWithCalendar <-
    setField "externally_calendar_id" ("outlook-cal-1" :: String)
      =<< setField
        "externally_calendar_event_id"
        ("outlook-evt-1" :: String)
        outlookMeeting
  outlookCreated <- postMeetingsOAuth owner calendarToken outlookWithCalendar
  assertSuccess outlookCreated
  outlookJson <- getJSON 201 outlookCreated
  outlookJson %. "externally_managed_by" `shouldMatch` ("outlook" :: String)

  -- Finally the calendar integration deletes its own meeting.
  deleteMeetingOAuth owner calendarToken domain meetingId >>= assertSuccess

-- | Send a meeting request through nginz with a bearer token (OAuth or zauth)
-- and extra request headers. Going through nginz exercises the OAuth scope
-- check and nginz setting @Z-OAuth-Client@ from the verified token.
meetingBearerRequest :: (HasCallStack, MakesValue user) => String -> user -> String -> [(String, String)] -> String -> Maybe Value -> App Response
meetingBearerRequest method user token headers path mBody = do
  req <- rawBaseNginzRequest user Versioned path
  submit method
    . maybe id addJSON mBody
    $ foldr (uncurry addHeader) req (("Authorization", "Bearer " <> token) : headers)

postMeetingsOAuth :: (HasCallStack, MakesValue user) => user -> String -> Value -> App Response
postMeetingsOAuth user token body = meetingBearerRequest "POST" user token [] "/meetings" (Just body)

putMeetingOAuth :: (HasCallStack, MakesValue user) => user -> String -> String -> String -> Value -> App Response
putMeetingOAuth user token domain meetingId body =
  meetingBearerRequest "PUT" user token [] (joinHttpPath ["meetings", domain, meetingId]) (Just body)

deleteMeetingOAuth :: (HasCallStack, MakesValue user) => user -> String -> String -> String -> App Response
deleteMeetingOAuth user token domain meetingId =
  meetingBearerRequest "DELETE" user token [] (joinHttpPath ["meetings", domain, meetingId]) Nothing
