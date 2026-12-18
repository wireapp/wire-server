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

-- | WPB-29361: the meeting join-code backfill migration gives every meeting
-- without a live join code one (without touching existing codes), so that
-- every meeting can render its mandatory @link@. Since WPB-29362, a foreign
-- key ties every meeting to its code row, so a meeting without any code row
-- is unrepresentable.
module Test.Migration.MeetingLinks where

import API.Galley
import qualified Crypto.Hash as Crypto
import Crypto.Hash.Algorithms (SHA256 (SHA256))
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as B64URL
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time.Clock
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDV4
import SetupHelpers
import Test.Meetings (defaultMeetingJson, getMeetingIdAndDomain, linkKeyAndCode, setMeetingsPremium, withLicensedBackendR)
import Testlib.PG (execSql, execSqlExpectingError)
import Testlib.Prelude
import Text.Regex.TDFA ((=~))

-- | Mirror of
-- libs/wire-subsystems/postgres-migrations/20261019090000-meeting-join-code-backfill.sql;
-- the integration image has no repo checkout, so the statement is duplicated
-- here.
backfillSql :: String
backfillSql =
  "INSERT INTO conversation_codes (key, conversation, password, value, expires_at, target)\n\
  \SELECT\n\
  \  k.key,\n\
  \  m.id,\n\
  \  NULL,\n\
  \  translate(encode(substring(decode(replace(gen_random_uuid()::text, '-', ''), 'hex') FROM 1 FOR 15), 'base64'), '+/', '-_'),\n\
  \  now() + make_interval(secs => 2147483647),\n\
  \  'meeting'\n\
  \FROM meetings m\n\
  \CROSS JOIN LATERAL (\n\
  \  SELECT translate(encode(substring(sha256(('meeting:' || m.id::text)::bytea) FROM 1 FOR 15), 'base64'), '+/', '-_') AS key\n\
  \) k\n\
  \WHERE NOT EXISTS (\n\
  \  SELECT 1 FROM conversation_codes live\n\
  \  WHERE live.key = k.key AND live.expires_at > now()\n\
  \)\n\
  \ON CONFLICT (key) DO UPDATE\n\
  \SET conversation = EXCLUDED.conversation,\n\
  \    password = EXCLUDED.password,\n\
  \    value = EXCLUDED.value,\n\
  \    expires_at = EXCLUDED.expires_at,\n\
  \    target = EXCLUDED.target\n\
  \WHERE conversation_codes.expires_at <= now();"

testMeetingJoinCodeBackfill :: (HasCallStack) => App ()
testMeetingJoinCodeBackfill = withLicensedBackendR $ \backend dom -> do
  (owner, tid, [bob]) <- createTeam dom 2
  setMeetingsPremium owner tid "enabled" (True, False, False)
  now <- liftIO getCurrentTime
  let newMeeting = defaultMeetingJson "Backfill Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) []

  -- (1) Meeting A is created through the API and has a code and a link.
  meetingA <- postMeetings owner newMeeting >>= getJSON 201
  (meetingAId, domain) <- getMeetingIdAndDomain meetingA
  linkA <- meetingA %. "link" >>= asString

  -- (2) A legacy meeting row without any conversation_codes row can no longer
  -- be planted: meetings_join_code_fkey (WPB-29362) rejects it.
  creatorId <- owner %. "id" >>= asString
  convAId <- meetingA %. "conversation" %. "qualified_id" %. "id" >>= asString
  meetingBId <- T.unpack . UUID.toText <$> liftIO UUIDV4.nextRandom
  execSqlExpectingError backend "meetings_join_code_fkey" (insertMeetingSql meetingBId "Legacy Backfill Meeting" creatorId convAId)

  -- (2b) Plant a legacy meeting C whose conversation_codes row (under its
  -- deterministic key) has *expired*. Lookups filter expired rows, so C has
  -- no live link; the backfill must REPLACE the stale row (ON CONFLICT ...
  -- WHERE expires_at <= now()) instead of treating the key as occupied
  -- forever. The code row is inserted first and, like every meeting code
  -- row, references the meeting id, as meetings_join_code_fkey requires.
  meetingCId <- T.unpack . UUID.toText <$> liftIO UUIDV4.nextRandom
  execSql backend
    . T.pack
    $ "INSERT INTO conversation_codes (key, conversation, password, value, expires_at, target)"
    <> " VALUES ('"
    <> meetingJoinCodeKey meetingCId
    <> "', '"
    <> meetingCId
    <> "', NULL, 'stale-expired-value', now() - interval '1 hour', 'meeting')"
  execSql backend (insertMeetingSql meetingCId "Expired Backfill Meeting" creatorId convAId)

  -- (3) Run the backfill (first pass); A's link stays byte-identical.
  execSql backend (T.pack backfillSql)
  fetchedLinkA <- fetchLink owner meetingAId
  assertBool "backfill must not touch an existing meeting's link" (fetchedLinkA == linkA)

  -- (4) C's expired code row was replaced: C gained a link whose key is the
  -- same deterministic key, but whose code is a fresh value.
  linkC <- fetchLink owner meetingCId
  let expected = "meeting-join/\\?key=[A-Za-z0-9_-]{20}&code=[A-Za-z0-9_-]{6,20}&domain=" <> domain
  assertBool ("unexpected backfilled meeting link: " <> linkC) (linkC =~ expected)
  let (keyC, codeC) = linkKeyAndCode linkC
  assertBool "backfill must reuse the meeting's stable key" (keyC == meetingJoinCodeKey meetingCId)
  assertBool "backfill must replace the expired code value" (codeC /= "stale-expired-value")
  getMeetingCodeCheck bob domain keyC codeC Nothing >>= assertStatus 200
  postMeetingJoin bob domain keyC codeC Nothing >>= assertStatus 200

  -- (5) Idempotence: a second pass must change nothing — C's link (replaced
  -- in the first pass) and A's link are byte-identical.
  execSql backend (T.pack backfillSql)
  linkC' <- fetchLink owner meetingCId
  assertBool "backfill must not rotate a replaced code" (linkC' == linkC)
  fetchedLinkA' <- fetchLink owner meetingAId
  assertBool "backfill must not touch an existing meeting's link" (fetchedLinkA' == linkA)

-- | Plant a meeting row directly; it shares the given conversation so joins
-- resolve. Ids are fresh or server-issued UUIDs; titles are literals.
insertMeetingSql :: String -> String -> String -> String -> T.Text
insertMeetingSql mid title creatorId convId =
  T.pack
    $ "INSERT INTO meetings (id, title, creator, start_time, end_time, tzid, mtype,"
    <> " conversation_id, invited_emails, trial, created_at, updated_at)"
    <> " VALUES ('"
    <> mid
    <> "', '"
    <> title
    <> "', '"
    <> creatorId
    <> "',"
    <> " now() + interval '1 hour', now() + interval '2 hours', 'Europe/Berlin', 'scheduled',"
    <> " '"
    <> convId
    <> "', '{}', false, now(), now())"

-- | List the owner's meetings and return the link of the given meeting.
fetchLink :: (HasCallStack) => Value -> String -> App String
fetchLink owner mid = do
  listResp <- getMeetingsList owner
  assertSuccess listResp
  meetings <- listResp.json & asList
  ms <- findMeetingById mid meetings
  case ms of
    Nothing -> assertFailure ("meeting " <> mid <> " missing from meetings list")
    Just m -> m %. "link" >>= asString

findMeetingById :: (HasCallStack) => String -> [Value] -> App (Maybe Value)
findMeetingById mid meetings = do
  ids <- mapM (\m -> m %. "qualified_id" %. "id" >>= asString) meetings
  pure (fmap fst (find ((== mid) . snd) (zip meetings ids)))

-- | The deterministic meeting join-code key, mirroring
-- 'Wire.CodeStore.Code.mkKeyId' (base64url of the first 15 bytes of
-- SHA256("meeting:" <> meetingId)).
meetingJoinCodeKey :: (HasCallStack) => String -> String
meetingJoinCodeKey mid =
  T.unpack
    . decodeUtf8
    . B64URL.encode
    . BS.take 15
    . BA.convert
    $ Crypto.hashWith SHA256 (BSC.append (BSC.pack "meeting:") (encodeUtf8 (T.pack mid)))
