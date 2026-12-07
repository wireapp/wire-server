-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Test.FeatureFlags.MeetingPremium where

import qualified API.Galley as Public
import SetupHelpers (createTeam)
import Test.FeatureFlags.Util
import Testlib.Prelude

testPatchMeetingPremium :: (HasCallStack) => App ()
testPatchMeetingPremium = withAPIVersion 16 $ checkPatch OwnDomain "meetingsPremium" disabledLocked

testMeetingPremium :: (HasCallStack) => APIAccess -> App ()
testMeetingPremium access =
  withAPIVersion 16
    $ mkFeatureTests "meetingsPremium"
    & addUpdate enabled
    & runFeatureTests OwnDomain access

-- | WPB-26771: the public meetingsPremium endpoints are gated at v17 (404)
-- while remaining available through v16. Only the v16 GET is asserted here:
-- v16 PUT success is covered by 'testMeetingPremium' (whose runFeatureTests
-- unlocks the feature first), and a public PUT in this test would 409
-- feature-locked against the default enabled+locked state.
testMeetingPremiumRemovedAtV17 :: (HasCallStack) => App ()
testMeetingPremiumRemovedAtV17 = do
  (owner, tid, _) <- createTeam OwnDomain 0
  let p = joinHttpPath ["teams", tid, "features", "meetingsPremium"]
      body = object ["status" .= "enabled", "lockStatus" .= "locked"]
  bindResponse (baseRequest owner Galley (ExplicitVersion 17) p >>= submit "GET") $ \resp -> do
    resp.status `shouldMatchInt` 404
  bindResponse (baseRequest owner Galley (ExplicitVersion 17) p <&> addJSON body >>= submit "PUT") $ \resp -> do
    resp.status `shouldMatchInt` 404
  bindResponse (baseRequest owner Galley (ExplicitVersion 16) p >>= submit "GET") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "status" `shouldMatch` "enabled"
    resp.json %. "lockStatus" `shouldMatch` "locked"

-- | WPB-26771 / WPB-30702: the aggregate list endpoints 'GET /feature-configs'
-- and 'GET /teams/:tid/features' keep listing the (default enabled+locked)
-- meetingsPremium entry through v19, even though the dedicated meetingsPremium
-- endpoints 404 from v17. From v20 on, the aggregates omit it (see
-- 'testMeetingPremiumOmittedAtV20').
testMeetingPremiumListedAtV17 :: (HasCallStack) => App ()
testMeetingPremiumListedAtV17 = checkMeetingPremiumListedAt 17

-- | Like 'testMeetingPremiumListedAtV17', at v19: the last version listing it.
testMeetingPremiumListedAtV19 :: (HasCallStack) => App ()
testMeetingPremiumListedAtV19 = checkMeetingPremiumListedAt 19

-- | WPB-30702: from v20 on, both aggregate endpoints omit meetingsPremium.
testMeetingPremiumOmittedAtV20 :: (HasCallStack) => App ()
testMeetingPremiumOmittedAtV20 = do
  (owner, tid, _) <- createTeam OwnDomain 0
  Public.getTeamFeatures owner tid `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json `assertFieldMissing` "meetingsPremium"
  Public.getFeatureConfigs owner `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json `assertFieldMissing` "meetingsPremium"

-- | Asserts that both aggregate endpoints list meetingsPremium as enabled and
-- locked at the given API version.
checkMeetingPremiumListedAt :: (HasCallStack) => Int -> App ()
checkMeetingPremiumListedAt version = do
  (owner, tid, _) <- createTeam OwnDomain 0
  let assertMeetingPremium resp = do
        resp.status `shouldMatchInt` 200
        mp <- resp.json %. "meetingsPremium"
        mp %. "status" `shouldMatch` "enabled"
        mp %. "lockStatus" `shouldMatch` "locked"
      teamFeatures = joinHttpPath ["teams", tid, "features"]
  bindResponse (baseRequest owner Galley (ExplicitVersion version) "/feature-configs" >>= submit "GET") assertMeetingPremium
  bindResponse (baseRequest owner Galley (ExplicitVersion version) teamFeatures >>= submit "GET") assertMeetingPremium
