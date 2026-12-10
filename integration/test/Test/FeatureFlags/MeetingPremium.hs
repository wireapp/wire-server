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
import qualified API.GalleyInternal as Internal
import Control.Monad.Codensity (runCodensity)
import Control.Monad.Reader (asks)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import SetupHelpers (createTeam, randomUser)
import Test.FeatureFlags.Util
import Test.Meetings (defaultMeetingJson, getMeetingIdAndDomain, licensedPayloadFor, linkKeyAndCode, withLicensedBackend, withLicensedBackendFlags)
import Testlib.Prelude
import Testlib.ResourcePool (acquireResources)

mpPayload :: String -> (Bool, Bool, Bool) -> Value
mpPayload status (inv, emails, cal) =
  object
    [ "status" .= status,
      "config"
        .= object
          [ "invitation_links" .= inv,
            "emails_sending" .= emails,
            "calendars_integration" .= cal
          ]
    ]

testMeetingPremium :: (HasCallStack) => APIAccess -> App ()
testMeetingPremium access =
  withLicensedBackend $ \dom ->
    mkFeatureTests "meetingsPremium"
      & addUpdate (mpPayload "enabled" (True, True, True))
      & addUpdate (mpPayload "enabled" (True, False, True))
      & addUpdate (mpPayload "disabled" (False, False, False))
      & addInvalidUpdate
        ( object
            [ "status" .= "enabled",
              "config"
                .= object
                  [ "invitation_links" .= ("yes" :: String),
                    "emails_sending" .= False,
                    "calendars_integration" .= False
                  ]
            ]
        )
      & runFeatureTests dom access

testPatchMeetingPremium :: (HasCallStack) => App ()
testPatchMeetingPremium =
  withLicensedBackend $ \dom -> do
    checkPatch dom "meetingsPremium"
      $ object ["lockStatus" .= "locked"]
    checkPatch dom "meetingsPremium"
      $ object ["status" .= "disabled"]
    checkPatch dom "meetingsPremium"
      $ object ["lockStatus" .= "locked", "status" .= "disabled"]
    checkPatch dom "meetingsPremium"
      $ object
        [ "lockStatus" .= "unlocked",
          "status" .= "enabled",
          "config"
            .= object
              [ "invitation_links" .= True,
                "emails_sending" .= False,
                "calendars_integration" .= True
              ]
        ]

testMeetingPremiumUnlicensedRejectsSet :: (HasCallStack) => App ()
testMeetingPremiumUnlicensedRejectsSet = do
  (owner, tid, m : _) <- createTeam OwnDomain 2
  defMp <- defAllFeatures %. "meetingsPremium"

  Public.getTeamFeature m tid "meetingsPremium" >>= getJSON 200 >>= (`shouldMatch` defMp)
  Internal.getTeamFeature OwnDomain tid "meetingsPremium" >>= getJSON 200 >>= (`shouldMatch` defMp)
  Public.getTeamFeatures m tid >>= getJSON 200 >>= (%. "meetingsPremium") >>= (`shouldMatch` defMp)
  Public.getFeatureConfigs m >>= getJSON 200 >>= (%. "meetingsPremium") >>= (`shouldMatch` defMp)

  Internal.setTeamFeatureLockStatus OwnDomain tid "meetingsPremium" "unlocked"

  let rejectedPayloads =
        [ mpPayload "enabled" (False, False, False),
          mpPayload "disabled" (True, False, False),
          mpPayload "disabled" (False, True, False),
          mpPayload "disabled" (False, False, True),
          mpPayload "enabled" (True, True, True)
        ]
  for_ rejectedPayloads $ \payload -> do
    Public.setTeamFeatureConfig owner tid "meetingsPremium" payload >>= assertLabel 403 "id-feature-error"
    Internal.setTeamFeatureConfig OwnDomain tid "meetingsPremium" payload >>= assertLabel 403 "id-feature-error"
    Internal.patchTeamFeature OwnDomain tid "meetingsPremium" payload >>= assertLabel 403 "id-feature-error"

  let disabledPayload = mpPayload "disabled" (False, False, False)
  Public.setTeamFeatureConfig owner tid "meetingsPremium" disabledPayload >>= assertStatus 200
  Internal.setTeamFeatureConfig OwnDomain tid "meetingsPremium" disabledPayload >>= assertStatus 200

assertMeetingsPremium :: (HasCallStack, MakesValue user) => user -> String -> String -> (Bool, Bool, Bool) -> App ()
assertMeetingsPremium user tid status (inv, emails, cal) = do
  feat <- Public.getTeamFeature user tid "meetingsPremium" >>= getJSON 200
  feat %. "status" `shouldMatch` status
  feat %. "config" %. "invitation_links" `shouldMatch` inv
  feat %. "config" %. "emails_sending" `shouldMatch` emails
  feat %. "config" %. "calendars_integration" `shouldMatch` cal

testMeetingPremiumPartialLicense :: (HasCallStack) => App ()
testMeetingPremiumPartialLicense =
  withLicensedBackendFlags True False True $ \dom -> do
    (owner, tid, _) <- createTeam dom 1
    Internal.setTeamFeatureLockStatus dom tid "meetingsPremium" "unlocked"

    let allowedPayload = mpPayload "enabled" (True, False, True)
        exceedingPayload = mpPayload "enabled" (True, True, True)

    Public.setTeamFeatureConfig owner tid "meetingsPremium" allowedPayload >>= assertStatus 200
    Internal.patchTeamFeature dom tid "meetingsPremium" allowedPayload >>= assertStatus 200

    Public.setTeamFeatureConfig owner tid "meetingsPremium" exceedingPayload >>= assertLabel 403 "id-feature-error"
    Internal.setTeamFeatureConfig dom tid "meetingsPremium" exceedingPayload >>= assertLabel 403 "id-feature-error"
    Internal.patchTeamFeature dom tid "meetingsPremium" exceedingPayload >>= assertLabel 403 "id-feature-error"

    assertMeetingsPremium owner tid "enabled" (True, False, True)

testMeetingPremiumGetClampedOnLicenseDowngrade :: (HasCallStack) => App ()
testMeetingPremiumGetClampedOnLicenseDowngrade = do
  resourcePool <- asks (.resourcePool)
  runCodensity (acquireResources 1 resourcePool) $ \[backend] -> do
    let dom = backend.berDomain
    fullPayload <- licensedPayloadFor dom (True, True, True)
    partialPayload <- licensedPayloadFor dom (True, False, False)

    (owner, tid) <-
      runCodensity (startDynamicBackend backend def {galleyCfg = setField "settings.license" fullPayload}) $ \_ -> do
        (owner, tid, _) <- createTeam dom 1
        Internal.setTeamFeatureLockStatus dom tid "meetingsPremium" "unlocked"
        Internal.setTeamFeatureConfig dom tid "meetingsPremium" (mpPayload "enabled" (True, True, True)) >>= assertStatus 200
        pure (owner, tid)

    runCodensity (startDynamicBackend backend def {galleyCfg = setField "settings.license" partialPayload}) $ \_ -> do
      assertMeetingsPremium owner tid "enabled" (True, False, False)

      -- Post-downgrade disable PATCH must succeed despite stale pre-downgrade DB attributes.
      Internal.patchTeamFeature dom tid "meetingsPremium" (object ["status" .= "disabled"]) >>= assertStatus 200
      -- Re-enable within partial license so phase 3 verifies clamping from enabled state.
      Internal.patchTeamFeature dom tid "meetingsPremium" (object ["status" .= "enabled"]) >>= assertStatus 200

    -- The PATCHes persisted the license-clamped state: a later license upgrade
    -- does not silently re-activate the pre-downgrade attributes.
    runCodensity (startDynamicBackend backend def {galleyCfg = setField "settings.license" fullPayload}) $ \_ ->
      assertMeetingsPremium owner tid "enabled" (True, False, False)

    runCodensity (startDynamicBackend backend def) $ \_ -> do
      assertMeetingsPremium owner tid "disabled" (False, False, False)

      -- Post-downgrade lock PATCH must also succeed.
      Internal.patchTeamFeature dom tid "meetingsPremium" (object ["lockStatus" .= "locked"]) >>= assertStatus 200

testMeetingPremiumPersonalUserAlwaysDenied :: (HasCallStack) => App ()
testMeetingPremiumPersonalUserAlwaysDenied =
  withLicensedBackend $ \dom -> do
    alice <- randomUser dom def
    bob <- randomUser dom def
    defMp <- defAllFeatures %. "meetingsPremium"

    Public.getFeatureConfigs alice >>= getJSON 200 >>= (%. "meetingsPremium") >>= (`shouldMatch` defMp)

    now <- liftIO getCurrentTime
    meeting <-
      Public.postMeetings alice (defaultMeetingJson "Personal Meeting" (addUTCTime 3600 now) (addUTCTime 7200 now) [])
        >>= getJSON 201
    (_, domain) <- getMeetingIdAndDomain meeting
    (key, code) <- linkKeyAndCode <$> (meeting %. "link" >>= asString)

    Public.getMeetingCodeCheck bob domain key code Nothing >>= assertLabel 403 "id-feature-error"
    Public.postMeetingJoin bob domain key code Nothing >>= assertLabel 403 "id-feature-error"
