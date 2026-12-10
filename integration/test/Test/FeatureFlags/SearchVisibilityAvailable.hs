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

module Test.FeatureFlags.SearchVisibilityAvailable where

import qualified API.Galley as Public
import qualified API.GalleyInternal as Internal
import SetupHelpers
import Test.FeatureFlags.Util
import Testlib.Prelude

testPatchSearchVisibility :: (HasCallStack) => App ()
testPatchSearchVisibility = checkPatch OwnDomain "searchVisibility" enabled

testSearchVisibilityDisabledByDefault :: (HasCallStack) => App ()
testSearchVisibilityDisabledByDefault = do
  withModifiedBackend def {galleyCfg = setField "settings.featureFlags.teamSearchVisibility" "disabled-by-default"} $ \domain -> do
    (owner, tid, m : _) <- createTeam domain 2
    -- Test default
    checkFeature "searchVisibility" m tid disabled
    assertSuccess =<< Internal.setTeamFeatureStatus owner tid "searchVisibility" "enabled"
    checkFeature "searchVisibility" owner tid enabled
    assertSuccess =<< Internal.setTeamFeatureStatus owner tid "searchVisibility" "disabled"
    checkFeature "searchVisibility" owner tid disabled

testSearchVisibilityEnabledByDefault :: (HasCallStack) => App ()
testSearchVisibilityEnabledByDefault = do
  withModifiedBackend def {galleyCfg = setField "settings.featureFlags.teamSearchVisibility" "enabled-by-default"} $ \domain -> do
    (owner, tid, m : _) <- createTeam domain 2
    nonMember <- randomUser domain def
    assertForbidden =<< Public.getTeamFeature nonMember tid "searchVisibility"
    -- Test default
    checkFeature "searchVisibility" m tid enabled
    assertSuccess =<< Internal.setTeamFeatureStatus owner tid "searchVisibility" "disabled"
    checkFeature "searchVisibility" owner tid disabled
    assertSuccess =<< Internal.setTeamFeatureStatus owner tid "searchVisibility" "enabled"
    checkFeature "searchVisibility" owner tid enabled

-- | A team admin cannot change the team search visibility while the feature
-- is locked for the team: 409 'feature-locked', and the value does not change.
testSearchVisibilityValueLockedFeature :: (HasCallStack) => App ()
testSearchVisibilityValueLockedFeature = do
  (owner, tid, _) <- createTeam OwnDomain 2
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["status" .= "enabled", "lockStatus" .= "locked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "label" `shouldMatch` "feature-locked"
  Public.getTeamSearchVisibility owner tid
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json `shouldMatch` object ["search_visibility" .= "standard"]

-- | Without a lock, the team admin can change the value (unchanged behaviour).
testSearchVisibilityValueUnlockedFeature :: (HasCallStack) => App ()
testSearchVisibilityValueUnlockedFeature = do
  (owner, tid, _) <- createTeam OwnDomain 2
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["status" .= "enabled"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 204
  Public.getTeamSearchVisibility owner tid
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json `shouldMatch` object ["search_visibility" .= "no-name-outside-team"]

-- | The internal value endpoint bypasses the lock, but keeps the enabled
-- check: with the instance default @disabled-by-default@ (galley integration
-- yaml) a locked team falls back to the default status, so the internal PUT
-- fails with 403 'team-search-visibility-not-enabled'.
testSearchVisibilityValueLockedDisabledFeature :: (HasCallStack) => App ()
testSearchVisibilityValueLockedDisabledFeature = do
  (_, tid, _) <- createTeam OwnDomain 2
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["status" .= "enabled", "lockStatus" .= "locked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Internal.setTeamSearchVisibility OwnDomain tid (object ["search_visibility" .= "no-name-outside-team"])
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 403
      resp.json %. "label" `shouldMatch` "team-search-visibility-not-enabled"

-- | Instance-wide defaults in the object format with a locked feature: teams
-- without their own setting inherit the lock; the internal value endpoint
-- keeps working as the operator's escape hatch.
testSearchVisibilityDefaultsLockInherited :: (HasCallStack) => App ()
testSearchVisibilityDefaultsLockInherited = do
  withModifiedBackend
    def
      { galleyCfg =
          setField
            "settings.featureFlags.searchVisibility"
            (object ["defaults" .= object ["status" .= "enabled", "lockStatus" .= "locked"]])
      }
    $ \domain -> do
      (owner, tid, _) <- createTeam domain 2
      -- a new team inherits enabled+locked from the defaults
      checkFeature "searchVisibility" owner tid enabledLocked
      Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
        `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 409
          resp.json %. "label" `shouldMatch` "feature-locked"
      Internal.setTeamSearchVisibility domain tid (object ["search_visibility" .= "no-name-outside-team"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 204
      Internal.getTeamSearchVisibility domain tid
        `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 200
          resp.json `shouldMatch` object ["search_visibility" .= "no-name-outside-team"]

-- | A per-team lock status overrides the locked instance-wide default: the
-- operator can unlock (and enable) a single team with the internal PATCH, and
-- the team admin then gets back control of the value.
testSearchVisibilityDefaultsLockOverriddenPerTeam :: (HasCallStack) => App ()
testSearchVisibilityDefaultsLockOverriddenPerTeam = do
  withModifiedBackend
    def
      { galleyCfg =
          setField
            "settings.featureFlags.searchVisibility"
            (object ["defaults" .= object ["status" .= "enabled", "lockStatus" .= "locked"]])
      }
    $ \domain -> do
      (owner, tid, _) <- createTeam domain 2
      checkFeature "searchVisibility" owner tid enabledLocked
      Internal.patchTeamFeature domain tid "searchVisibility" (object ["lockStatus" .= "unlocked", "status" .= "enabled"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 200
      checkFeature "searchVisibility" owner tid enabled
      Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 204
      -- locking the team again restores the 409
      Internal.patchTeamFeature domain tid "searchVisibility" (object ["lockStatus" .= "locked"])
        `bindResponse` \resp -> resp.status `shouldMatchInt` 200
      Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "standard"])
        `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 409
          resp.json %. "label" `shouldMatch` "feature-locked"

-- | The legacy config key with the historic string still works (unlocked).
testSearchVisibilityValueWithLegacyDefaults :: (HasCallStack) => App ()
testSearchVisibilityValueWithLegacyDefaults = do
  withModifiedBackend def {galleyCfg = setField "settings.featureFlags.teamSearchVisibility" "enabled-by-default"} $ \domain -> do
    (owner, tid, _) <- createTeam domain 2
    checkFeature "searchVisibility" owner tid enabled
    Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
      `bindResponse` \resp -> resp.status `shouldMatchInt` 204

-- | The canonical config key with the historic string: both the public and the
-- internal value endpoint enforce the enabled check (403).
testSearchVisibilityCanonicalLegacyStringDisabled :: (HasCallStack) => App ()
testSearchVisibilityCanonicalLegacyStringDisabled = do
  withModifiedBackend def {galleyCfg = setField "settings.featureFlags.searchVisibility" "disabled-by-default"} $ \domain -> do
    (owner, tid, _) <- createTeam domain 2
    checkFeature "searchVisibility" owner tid disabled
    Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
      `bindResponse` \resp -> do
        resp.status `shouldMatchInt` 403
        resp.json %. "label" `shouldMatch` "team-search-visibility-not-enabled"
    Internal.setTeamSearchVisibility domain tid (object ["search_visibility" .= "no-name-outside-team"])
      `bindResponse` \resp -> do
        resp.status `shouldMatchInt` 403
        resp.json %. "label" `shouldMatch` "team-search-visibility-not-enabled"

-- | The operator locks and unlocks the feature for a team with the internal
-- PATCH endpoint.
testSearchVisibilityLockWithPatch :: (HasCallStack) => App ()
testSearchVisibilityLockWithPatch = do
  (owner, tid, _) <- createTeam OwnDomain 2
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["status" .= "enabled"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["lockStatus" .= "locked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Public.getTeamFeature owner tid "searchVisibility" `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "lockStatus" `shouldMatch` "locked"
  Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "label" `shouldMatch` "feature-locked"
  -- after the unlock, the team gets back its own (enabled) status
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["lockStatus" .= "unlocked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibility" owner tid enabled
  Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 204

-- | Locking the feature with the internal PATCH makes the team fall back to
-- the instance default (disabled): the team search visibility is reset to
-- standard, and stays standard after the unlock.
testSearchVisibilityLockResetsTeamValue :: (HasCallStack) => App ()
testSearchVisibilityLockResetsTeamValue = do
  (owner, tid, _) <- createTeam OwnDomain 2
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["status" .= "enabled"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  Public.setTeamSearchVisibility owner tid (object ["search_visibility" .= "no-name-outside-team"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 204

  -- lock: the effective status falls back to the default (disabled)
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["lockStatus" .= "locked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibility" owner tid disabledLocked
  Internal.getTeamSearchVisibility OwnDomain tid `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json `shouldMatch` object ["search_visibility" .= "standard"]

  -- unlock: the feature is enabled again, but the value stays standard
  Internal.patchTeamFeature OwnDomain tid "searchVisibility" (object ["lockStatus" .= "unlocked"])
    `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  checkFeature "searchVisibility" owner tid enabled
  Internal.getTeamSearchVisibility OwnDomain tid `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json `shouldMatch` object ["search_visibility" .= "standard"]
