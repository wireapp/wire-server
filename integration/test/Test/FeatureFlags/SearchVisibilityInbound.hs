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

import qualified API.Brig as BrigP
import qualified API.BrigInternal as BrigI
import qualified API.Galley as Public
import qualified API.GalleyInternal as Internal
import SetupHelpers
import Test.FeatureFlags.Util
import Testlib.Prelude

-- | The feature as returned by the API, with the default config
-- (@visibility = handle-and-name@).
inbound :: String -> String -> Value
inbound lockStatus status =
  object
    [ "lockStatus" .= lockStatus,
      "status" .= status,
      "ttl" .= "unlimited",
      "config" .= object ["visibility" .= "handle-and-name"]
    ]

testSearchVisibilityInboundInternal :: (HasCallStack) => APIAccess -> App ()
testSearchVisibilityInboundInternal access = do
  let featureName = "searchVisibilityInbound"
  (alice, tid, _) <- createTeam OwnDomain 2
  eve <- randomUser OwnDomain def
  assertForbidden =<< Public.getTeamFeature eve tid featureName
  checkFeature featureName alice tid (inbound "unlocked" "disabled")

  void $ withWebSocket alice $ \ws -> do
    setFlag access ws tid featureName (inbound "unlocked" "enabled")
    setFlag access ws tid featureName (inbound "unlocked" "disabled")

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
      checkFeature "searchVisibilityInbound" owner tid (inbound "locked" "enabled")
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
      -- the status is stored, but the lock keeps the team on the default
      checkFeature "searchVisibilityInbound" owner tid (inbound "locked" "enabled")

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
      checkFeature "searchVisibilityInbound" owner tid (inbound "unlocked" "enabled")
      Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "disabled"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 200
      checkFeature "searchVisibilityInbound" owner tid (inbound "unlocked" "disabled")

-- | The operator locks and unlocks the feature for a team with the internal
-- PATCH endpoint.
testSearchVisibilityInboundLockWithPatch :: (HasCallStack) => App ()
testSearchVisibilityInboundLockWithPatch = do
  (owner, tid, _) <- createTeam OwnDomain 2
  Internal.patchTeamFeature OwnDomain tid "searchVisibilityInbound" (object ["lockStatus" .= "locked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibilityInbound" owner tid (inbound "locked" "disabled")
  Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "enabled"])
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "label" `shouldMatch` "feature-locked"
  Internal.patchTeamFeature OwnDomain tid "searchVisibilityInbound" (object ["lockStatus" .= "unlocked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Public.setTeamFeatureConfig owner tid "searchVisibilityInbound" (object ["status" .= "enabled"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibilityInbound" owner tid (inbound "unlocked" "enabled")

-- | Locking the feature with the internal PATCH makes the team fall back to
-- the instance default (disabled): the search index must follow, so members
-- of other teams no longer find the team members by name.
testSearchVisibilityInboundLockUpdatesSearchIndex :: (HasCallStack) => App ()
testSearchVisibilityInboundLockUpdatesSearchIndex = do
  (owner, tid, [mem]) <- createTeam OwnDomain 2
  (searcher, _, _) <- createTeam OwnDomain 1
  memberId <- mem %. "id" & asString
  -- The index update in brig is an update-by-query: it only sees documents
  -- that are already refreshed, so the new team members must be visible first.
  BrigI.refreshIndex OwnDomain
  let assertFound expected = do
        BrigI.refreshIndex OwnDomain
        BrigP.searchContacts searcher (mem %. "name") OwnDomain `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 200
          docs <- resp.json %. "documents" >>= asList
          foundIds <- for docs objId
          assertBool
            ("member found in search results should be: " <> show expected)
            ((memberId `elem` foundIds) == expected)

  -- team status enabled: members are found from other teams
  Internal.patchTeamFeature OwnDomain tid "searchVisibilityInbound" (object ["status" .= "enabled"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  assertFound True

  -- lock: the effective status falls back to the default (disabled)
  Internal.patchTeamFeature OwnDomain tid "searchVisibilityInbound" (object ["lockStatus" .= "locked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibilityInbound" owner tid (inbound "locked" "disabled")
  assertFound False

  -- unlock: the team's own status (enabled) applies again
  Internal.patchTeamFeature OwnDomain tid "searchVisibilityInbound" (object ["lockStatus" .= "unlocked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  assertFound True
