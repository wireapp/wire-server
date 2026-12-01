{-# OPTIONS -Wno-ambiguous-fields #-}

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

-- | An unlocked, enabled feature setting with the given visibility.
inboundEnabled :: String -> Value
inboundEnabled vis =
  object
    [ "lockStatus" .= "unlocked",
      "status" .= "enabled",
      "ttl" .= "unlimited",
      "config" .= object ["visibility" .= vis]
    ]

-- | The disabled feature setting (the config keeps its default visibility).
inboundDisabled :: Value
inboundDisabled =
  object
    [ "lockStatus" .= "unlocked",
      "status" .= "disabled",
      "ttl" .= "unlimited",
      "config" .= object ["visibility" .= ("handle-and-name" :: String)]
    ]

testSearchVisibilityInbound :: (HasCallStack) => APIAccess -> App ()
testSearchVisibilityInbound access =
  mkFeatureTests "searchVisibilityInbound"
    & addUpdate (inboundEnabled "handle-and-name")
    & addUpdate (inboundEnabled "handle-only")
    & addUpdate (inboundEnabled "none")
    & addInvalidUpdate
      ( object
          [ "lockStatus" .= "unlocked",
            "status" .= "enabled",
            "ttl" .= "unlimited",
            "config" .= object ["visibility" .= ("nonsense" :: String)]
          ]
      )
    & runFeatureTests OwnDomain access

testPatchSearchVisibilityInbound :: (HasCallStack) => App ()
testPatchSearchVisibilityInbound = do
  checkPatch OwnDomain "searchVisibilityInbound" inboundDisabled
  checkPatch OwnDomain "searchVisibilityInbound" $ object ["status" .= ("enabled" :: String)]
  checkPatch OwnDomain "searchVisibilityInbound" $ object ["status" .= ("disabled" :: String)]
  checkPatch OwnDomain "searchVisibilityInbound"
    $ object ["config" .= object ["visibility" .= ("none" :: String)]]
  checkPatch OwnDomain "searchVisibilityInbound"
    $ object
      [ "status" .= ("enabled" :: String),
        "config" .= object ["visibility" .= ("handle-only" :: String)]
      ]

-- | A status-only patch does not clobber the config.
testPatchSearchVisibilityInboundStatusOnlyKeepsConfig :: (HasCallStack) => App ()
testPatchSearchVisibilityInboundStatusOnlyKeepsConfig = do
  (alice, tid, _) <- createTeam OwnDomain 2
  let featureName = "searchVisibilityInbound"
      noneCfg = object ["visibility" .= ("none" :: String)]
  void
    $ Internal.patchTeamFeature OwnDomain tid featureName (object ["status" .= ("enabled" :: String), "config" .= noneCfg])
    >>= getJSON 200
  void
    $ Internal.patchTeamFeature OwnDomain tid featureName (object ["status" .= ("enabled" :: String)])
    >>= getJSON 200
  checkFeature featureName alice tid
    $ object
      [ "lockStatus" .= "unlocked",
        "status" .= "enabled",
        "ttl" .= "unlimited",
        "config" .= noneCfg
      ]

-- | Regression: @enabled + handle-and-name@ -> @enabled + none@ removes the
-- team from cross-team search by name (reindex) AND blocks
-- @\/users\/by-handle@ for other teams.
testSearchVisibilityInboundNoneBlocksHandles :: (HasCallStack) => App ()
testSearchVisibilityInboundNoneBlocksHandles = do
  (_, _, [alice]) <- createTeam OwnDomain 2
  (ownerB, targetTid, [bob]) <- createTeam OwnDomain 2
  bobId <- objId bob

  -- enabled + handle-and-name: bob is findable cross-team by name and handle
  assertSuccess
    =<< Internal.setTeamFeatureConfig OwnDomain targetTid "searchVisibilityInbound" (inboundEnabled "handle-and-name")
  let nameUpd :: BrigP.PutSelf
      nameUpd = def {BrigP.name = Just "chappie-inbound"}
  BrigP.putSelf bob nameUpd >>= assertSuccess
  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess
  BrigI.refreshIndex OwnDomain

  bindResponse (BrigP.searchContacts alice "chappie-inbound" OwnDomain) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    foundIds <- for docs objId
    assertBool "alice must find bob by name (handle-and-name)" $ bobId `elem` foundIds
  bindResponse (BrigP.getUserByHandleQualified alice OwnDomain bobHandle) $ \resp ->
    resp.status `shouldMatchInt` 200

  -- switch to enabled + none: out of cross-team name search, and exact
  -- handle resolution is blocked for other teams
  assertSuccess
    =<< Internal.setTeamFeatureConfig OwnDomain targetTid "searchVisibilityInbound" (inboundEnabled "none")
  BrigI.refreshIndex OwnDomain

  bindResponse (BrigP.searchContacts alice "chappie-inbound" OwnDomain) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    foundIds <- for docs objId
    assertBool "alice must not find bob by name (none)" $ bobId `notElem` foundIds
  bindResponse (BrigP.getUserByHandleQualified alice OwnDomain bobHandle) $ \resp ->
    resp.status `shouldMatchInt` 404

  -- intra-team resolution is never blocked
  bindResponse (BrigP.getUserByHandleQualified ownerB OwnDomain bobHandle) $ \resp ->
    resp.status `shouldMatchInt` 200

testSearchVisibilityInboundInternal :: (HasCallStack) => APIAccess -> App ()
testSearchVisibilityInboundInternal access = do
  let featureName = "searchVisibilityInbound"
  (alice, tid, _) <- createTeam OwnDomain 2
  eve <- randomUser OwnDomain def
  assertForbidden =<< Public.getTeamFeature eve tid featureName
  checkFeature featureName alice tid inboundDisabled

  void $ withWebSocket alice $ \ws -> do
    setFlag access ws tid featureName (inboundEnabled "handle-and-name")
    setFlag access ws tid featureName (inboundEnabled "handle-only")
    setFlag access ws tid featureName (inboundEnabled "none")
    setFlag access ws tid featureName inboundDisabled
