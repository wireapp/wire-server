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
import qualified API.Common as API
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

--------------------------------------------------------------------------------
-- visibility = none: handle lookups

-- | Set the team's inbound visibility with the internal PUT: 'Nothing' disables
-- the feature, @Just v@ enables it with @config.visibility = v@.
setInbound :: (HasCallStack, MakesValue domain, MakesValue tid) => domain -> tid -> Maybe String -> App ()
setInbound domain tid mVis =
  Internal.setTeamFeatureConfig domain tid "searchVisibilityInbound" payload >>= assertSuccess
  where
    payload = case mVis of
      Nothing -> object ["status" .= "disabled"]
      Just vis -> object ["status" .= "enabled", "config" .= object ["visibility" .= vis]]

-- | Can @searcher@ resolve @target@'s exact handle?  Checks every handle
-- lookup path: @GET /users/by-handle@, @POST /list-users@ with handles and the
-- exact-handle branch of @GET /search/contacts@.
assertHandleResolves ::
  (HasCallStack, MakesValue searcher, MakesValue target, MakesValue domain) =>
  searcher ->
  target ->
  domain ->
  String ->
  Bool ->
  App ()
assertHandleResolves searcher target domain handle expected = do
  targetId <- objId target
  let check what found =
        assertBool
          (what <> ": handle should resolve: " <> show expected)
          (found == expected)
  BrigP.getUserByHandleQualified searcher domain handle `bindResponse` \resp ->
    check "GET /users/by-handle" (resp.status == 200)
  -- list-users and search only exist on the searcher's backend
  searcherDomain <- objDomain searcher
  targetDomain <- objDomain domain
  when (searcherDomain == targetDomain)
    $ BrigP.listUsersByHandles searcher domain [handle]
    `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 200
      found <- resp.json %. "found" >>= asList >>= traverse objId
      check "POST /list-users" (targetId `elem` found)
  BrigI.refreshIndex domain
  BrigP.searchContacts searcher handle domain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    found <- resp.json %. "documents" >>= asList >>= traverse objId
    check "GET /search/contacts (exact handle)" (targetId `elem` found)

-- | @none@ hides the handle from other teams and from teamless users, never
-- from the team itself.  The setting is inbound only: the searcher's own
-- @none@ does not restrict what the searcher finds.
testSearchVisibilityInboundNoneHidesHandle :: (HasCallStack) => App ()
testSearchVisibilityInboundNoneHidesHandle = do
  (searcher, searcherTid, _) <- createTeam OwnDomain 1
  (target, tid, [teammate]) <- createTeam OwnDomain 2
  teamless <- randomUser OwnDomain def
  handle <- API.randomHandle
  BrigP.putHandle target handle >>= assertSuccess

  setInbound OwnDomain tid (Just "none")
  assertHandleResolves searcher target OwnDomain handle False
  assertHandleResolves teamless target OwnDomain handle False
  assertHandleResolves teammate target OwnDomain handle True

  -- handle-only and disabled: the handle resolves across teams
  for_ [Just "handle-only", Just "handle-and-name", Nothing] $ \vis -> do
    setInbound OwnDomain tid vis
    assertHandleResolves searcher target OwnDomain handle True

  -- inbound only: the searcher's own none does not matter
  setInbound OwnDomain searcherTid (Just "none")
  assertHandleResolves searcher target OwnDomain handle True

-- | The availability checks (@HEAD /handles/{h}@, @POST /handles@) are not
-- affected by @none@: handles are unique across all teams, so reporting a
-- hidden handle as free would not hide it (@PUT /self/handle@ fails with
-- @handle-exists@) and would only mislead the user picking a handle.
testSearchVisibilityInboundNoneHandleAvailability :: (HasCallStack) => App ()
testSearchVisibilityInboundNoneHandleAvailability = do
  (searcher, _, _) <- createTeam OwnDomain 1
  (target, tid, _) <- createTeam OwnDomain 1
  handle <- API.randomHandle
  BrigP.putHandle target handle >>= assertSuccess
  setInbound OwnDomain tid (Just "none")

  BrigP.checkHandle searcher handle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200
  BrigP.checkHandles searcher [handle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    free <- resp.json & asList
    length free `shouldMatchInt` 0
  BrigP.putHandle searcher handle `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "handle-exists"

-- | Federated handle lookups: only the target's team counts, as on the same
-- backend.
testSearchVisibilityInboundNoneFederated :: (HasCallStack) => App ()
testSearchVisibilityInboundNoneFederated = do
  ownDomain <- asString OwnDomain
  otherDomain <- asString OtherDomain
  void $ BrigI.createFedConn OwnDomain (BrigI.FedConn otherDomain "full_search" Nothing)
  void $ BrigI.createFedConn OtherDomain (BrigI.FedConn ownDomain "full_search" Nothing)

  (searcher, _, _) <- createTeam OwnDomain 1
  (target, tid, _) <- createTeam OtherDomain 1
  handle <- API.randomHandle
  BrigP.putHandle target handle >>= assertSuccess

  setInbound OtherDomain tid (Just "none")
  assertHandleResolves searcher target OtherDomain handle False

  setInbound OtherDomain tid (Just "handle-only")
  assertHandleResolves searcher target OtherDomain handle True

-- | Changing only @config.visibility@ (the status stays enabled) re-indexes the
-- team: with @handle-and-name@ other teams find the members by name, with
-- @none@ or @handle-only@ they do not.
testSearchVisibilityInboundVisibilityChangeReindexes :: (HasCallStack) => App ()
testSearchVisibilityInboundVisibilityChangeReindexes = do
  (_, tid, [mem]) <- createTeam OwnDomain 2
  (searcher, _, _) <- createTeam OwnDomain 1
  memberId <- mem %. "id" & asString
  -- The index update in brig is an update-by-query: it only sees documents
  -- that are already refreshed, so the new team members must be visible first.
  BrigI.refreshIndex OwnDomain
  let assertFoundByName expected = do
        BrigI.refreshIndex OwnDomain
        BrigP.searchContacts searcher (mem %. "name") OwnDomain `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 200
          foundIds <- resp.json %. "documents" >>= asList >>= traverse objId
          assertBool
            ("member found by name should be: " <> show expected)
            ((memberId `elem` foundIds) == expected)

  setInbound OwnDomain tid (Just "handle-and-name")
  assertFoundByName True
  setInbound OwnDomain tid (Just "none")
  assertFoundByName False
  setInbound OwnDomain tid (Just "handle-and-name")
  assertFoundByName True
  setInbound OwnDomain tid (Just "handle-only")
  assertFoundByName False

-- | Known limitation, documented in searchability.md: @config@ is optional, so
-- a @PUT@ with only a @status@ (e.g. from a client that does not know
-- @config@) resets the visibility to the default @handle-and-name@.  Clients
-- must always send @config@.
testSearchVisibilityInboundPutWithoutConfigResetsVisibility :: (HasCallStack) => App ()
testSearchVisibilityInboundPutWithoutConfigResetsVisibility = do
  (owner, tid, _) <- createTeam OwnDomain 1
  let featureName = "searchVisibilityInbound"
      assertVisibility vis =
        Public.getTeamFeature owner tid featureName `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 200
          resp.json %. "config.visibility" `shouldMatch` vis
  Public.setTeamFeatureConfig owner tid featureName (object ["status" .= "enabled", "config" .= object ["visibility" .= "none"]])
    >>= assertSuccess
  assertVisibility "none"
  Public.setTeamFeatureConfig owner tid featureName (object ["status" .= "enabled"])
    >>= assertSuccess
  assertVisibility "handle-and-name"
