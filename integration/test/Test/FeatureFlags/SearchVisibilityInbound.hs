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

module Test.FeatureFlags.SearchVisibilityInbound where

import qualified API.Galley as Public
import qualified API.GalleyInternal as Internal
import SetupHelpers
import Test.FeatureFlags.Util
import Testlib.Prelude

testSearchVisibilityInboundInternal :: (HasCallStack) => APIAccess -> App ()
testSearchVisibilityInboundInternal access = do
  let featureName = "searchVisibilityInbound"
  (alice, tid, _) <- createTeam OwnDomain 2
  eve <- randomUser OwnDomain def
  assertForbidden =<< Public.getTeamFeature eve tid featureName
  checkFeature featureName alice tid disabled

  void $ withWebSocket alice $ \ws -> do
    setFlag access ws tid featureName enabled
    setFlag access ws tid featureName disabled

-- | Instance-wide inbound defaults in the object format with a locked
-- feature: teams without their own setting inherit enabled+locked; team
-- admins cannot disable the feature (409 'feature-locked'), the internal
-- feature PUT also guards the lock, and the internal PATCH remains the
-- operator's way of changing a locked feature.
testSearchVisibilityInboundDefaultsLockInherited :: (HasCallStack) => App ()
testSearchVisibilityInboundDefaultsLockInherited = do
  withModifiedBackend
    def
      { galleyCfg =
          setField
            "settings.featureFlags.searchVisibilityInbound"
            (object ["defaults" .= object ["status" .= "enabled", "lockStatus" .= "locked"]])
      }
    $ \domain -> do
      (owner, tid, _) <- createTeam domain 2
      -- a new team inherits enabled+locked from the defaults
      checkFeature "searchVisibilityInbound" owner tid enabledLocked
      Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "disabled"])
        `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 409
          resp.json %. "label" `shouldMatch` "feature-locked"
      Internal.setTeamFeatureConfig domain tid "searchVisibilityInbound" (object ["status" .= "disabled"])
        `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 409
          resp.json %. "label" `shouldMatch` "feature-locked"
      Internal.patchTeamFeature domain tid "searchVisibilityInbound" (object ["status" .= "disabled"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 200

-- | The historic inbound defaults format without a @lockStatus@: teams
-- without their own setting inherit enabled+unlocked, and team admins keep
-- control of the feature.
testSearchVisibilityInboundDefaultsWithoutLockStatus :: (HasCallStack) => App ()
testSearchVisibilityInboundDefaultsWithoutLockStatus = do
  withModifiedBackend
    def
      { galleyCfg =
          setField
            "settings.featureFlags.searchVisibilityInbound"
            (object ["defaults" .= object ["status" .= "enabled"]])
      }
    $ \domain -> do
      (owner, tid, _) <- createTeam domain 2
      checkFeature "searchVisibilityInbound" owner tid enabled
      Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "disabled"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 200
      checkFeature "searchVisibilityInbound" owner tid disabled

-- | The internal lock status endpoint
-- (@PUT /i/teams/{tid}/features/searchVisibilityInbound/{lockStatus}@) locks
-- and unlocks the feature for a team, like for the other lockable features.
testSearchVisibilityInboundLockStatusEndpoint :: (HasCallStack) => App ()
testSearchVisibilityInboundLockStatusEndpoint = do
  (owner, tid, _) <- createTeam OwnDomain 2
  Internal.setTeamFeatureLockStatus OwnDomain tid "searchVisibilityInbound" "locked"
  Public.getTeamFeature owner tid "searchVisibilityInbound" `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "lockStatus" `shouldMatch` "locked"
  Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "enabled"])
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "label" `shouldMatch` "feature-locked"
  Internal.setTeamFeatureLockStatus OwnDomain tid "searchVisibilityInbound" "unlocked"
  Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "enabled"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibilityInbound" owner tid enabled
