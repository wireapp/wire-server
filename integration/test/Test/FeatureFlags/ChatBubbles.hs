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

module Test.FeatureFlags.ChatBubbles where

import qualified API.Galley as Public
import qualified API.GalleyInternal as Internal
import SetupHelpers
import Test.FeatureFlags.Util
import Testlib.Prelude

-- | The public chatBubbles endpoints are available until `V19`.
testChatBubblesInternal :: (HasCallStack) => App ()
testChatBubblesInternal = withAPIVersion 19 $ do
  (alice, tid, _) <- createTeam OwnDomain 0
  Internal.setTeamFeatureLockStatus alice tid "chatBubbles" "unlocked"
  withWebSocket alice $ \ws -> do
    setFlag InternalAPI ws tid "chatBubbles" enabled
    setFlag InternalAPI ws tid "chatBubbles" disabled
  Internal.setTeamFeatureLockStatus alice tid "chatBubbles" "locked"
  setFeature InternalAPI alice tid "chatBubbles" enabled `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "feature-locked"
  -- the feature does not have a public PUT endpoint
  setFeature PublicAPI alice tid "chatBubbles" enabled `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 404
    resp.json %. "label" `shouldMatch` "no-endpoint"

testPatchChatBubbles :: (HasCallStack) => App ()
testPatchChatBubbles =
  withAPIVersion 19
    $ checkPatch OwnDomain "chatBubbles" disabled

testChatBubblesRemovedInV20 :: (HasCallStack) => App ()
testChatBubblesRemovedInV20 = do
  (alice, tid, _) <- createTeam OwnDomain 0
  Public.getTeamFeature alice tid "chatBubbles" `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404
  Public.getTeamFeatures alice tid `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json `assertFieldMissing` "chatBubbles"
  Public.getFeatureConfigs alice `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json `assertFieldMissing` "chatBubbles"
