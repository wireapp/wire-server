{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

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

module Wire.FeaturesConfigSubsystem.Types where

import Data.Aeson qualified as A
import Data.ByteString.Conversion (toByteString')
import Data.Default
import Data.Id (TeamId, UserId)
import Data.Map qualified as Map
import Data.SOP.Sing (SListI)
import Imports
import Polysemy
import Polysemy.Input
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as TinyLog
import System.Logger.Message qualified as Log
import Wire.API.Team.Feature
import Wire.API.Team.FeatureFlags
import Wire.BrigAPIAccess (BrigAPIAccess, getAccountConferenceCallingConfigClient)
import Wire.FeaturesConfigSubsystem.Utils (resolveServerFeature)
import Wire.LegalHold
import Wire.LegalHoldStore
import Wire.Licensing.Effect (Licensing, getLicense)
import Wire.Licensing.License qualified as Licensing

type GetFeatureConfigEffects r =
  ( Member (Input FeatureFlags) r,
    Member (Input ExposeInvitationURLsAllowlist) r,
    Member LegalHoldStore r,
    Member (Input (FeatureDefaults LegalholdConfig)) r,
    Member BrigAPIAccess r,
    Member Licensing r,
    Member TinyLog r
  )

anyMeetingsLicensed :: Licensing.License -> Bool
anyMeetingsLicensed lic =
  lic.meetings.invitationLinks
    || lic.meetings.emailsSending
    || lic.meetings.calendarsIntegration

clampMeetingsPremiumConfig :: Licensing.License -> MeetingsPremiumConfig -> MeetingsPremiumConfig
clampMeetingsPremiumConfig lic cfg =
  MeetingsPremiumConfig
    { invitationLinks = invitationLinks cfg && lic.meetings.invitationLinks,
      emailsSending = emailsSending cfg && lic.meetings.emailsSending,
      calendarsIntegration = calendarsIntegration cfg && lic.meetings.calendarsIntegration
    }

clampMeetingsPremiumToLicense ::
  Licensing.License ->
  LockableFeature MeetingsPremiumConfig ->
  LockableFeature MeetingsPremiumConfig
clampMeetingsPremiumToLicense lic feat =
  LockableFeature
    { status = if anyMeetingsLicensed lic then feat.status else FeatureStatusDisabled,
      lockStatus = feat.lockStatus,
      config = clampMeetingsPremiumConfig lic feat.config
    }

-- | Whether a feature exceeds the license, i.e. differs from its clamped form.
meetingsPremiumExceedsLicense ::
  Licensing.License ->
  LockableFeature MeetingsPremiumConfig ->
  Bool
meetingsPremiumExceedsLicense lic feat =
  clampMeetingsPremiumToLicense lic feat /= feat

-- | The feature a patch yields given the pre-existing base state, with the
-- base clamped to the license first so locking or disabling a feature after
-- a license downgrade is not falsely rejected by stale pre-downgrade DB rows.
applyMeetingsPremiumPatchForValidation ::
  Licensing.License ->
  LockableFeature MeetingsPremiumConfig ->
  LockableFeaturePatch MeetingsPremiumConfig ->
  LockableFeature MeetingsPremiumConfig
applyMeetingsPremiumPatchForValidation lic baseFeature patch =
  let clampedBase = clampMeetingsPremiumToLicense lic baseFeature
   in LockableFeature
        { status = fromMaybe clampedBase.status patch.status,
          lockStatus = fromMaybe clampedBase.lockStatus patch.lockStatus,
          config = fromMaybe clampedBase.config patch.config
        }

-- | Name of the license entitlement gating the @callInvitations@ feature.
callInvitationsEntitlement :: Licensing.Entitlement
callInvitationsEntitlement = Licensing.Entitlement "call_invitations"

-- | Key in the license @limits@ bounding the @maxGuests@ of @callInvitations@.
callInvitationsMaxGuestsLimitKey :: Text
callInvitationsMaxGuestsLimitKey = "call_invitations_max_guests"

-- | The license bound on @maxGuests@, if any. A non-integral or non-numeric
-- value is ignored.
callInvitationsMaxGuestsLimit :: Licensing.License -> Maybe Int
callInvitationsMaxGuestsLimit lic =
  Map.lookup callInvitationsMaxGuestsLimitKey lic.limits >>= \v ->
    case A.fromJSON v of
      A.Success n -> Just n
      A.Error _ -> Nothing

-- | Whether the license covers call invitations: it carries the entitlement,
-- and its guest limit (if any) allows at least one guest.
callInvitationsLicensed :: Licensing.License -> Bool
callInvitationsLicensed lic =
  callInvitationsEntitlement `elem` lic.entitlements
    && maybe True (>= 1) (callInvitationsMaxGuestsLimit lic)

clampCallInvitationsToLicense ::
  Licensing.License ->
  LockableFeature CallInvitationsConfig ->
  LockableFeature CallInvitationsConfig
clampCallInvitationsToLicense lic feat =
  LockableFeature
    { status = if callInvitationsLicensed lic then feat.status else FeatureStatusDisabled,
      lockStatus = feat.lockStatus,
      config =
        CallInvitationsConfig
          { maxGuests = maybe id (min . max 1) (callInvitationsMaxGuestsLimit lic) feat.config.maxGuests
          }
    }

-- | Whether a feature exceeds the license, i.e. differs from its clamped form.
callInvitationsExceedsLicense ::
  Licensing.License ->
  LockableFeature CallInvitationsConfig ->
  Bool
callInvitationsExceedsLicense lic feat =
  clampCallInvitationsToLicense lic feat /= feat

newtype ExposeInvitationURLsAllowlist
  = ExposeInvitationURLsAllowlist [TeamId]

-- | Don't export methods of this typeclass
class
  ( IsFeatureConfig cfg,
    GetFeatureDefaults (FeatureDefaults cfg),
    SListI Features
  ) =>
  GetFeatureConfig cfg
  where
  getFeatureForUser ::
    (GetFeatureConfigEffects r) =>
    UserId ->
    Sem r (LockableFeature cfg)
  default getFeatureForUser ::
    (GetFeatureConfigEffects r) =>
    UserId ->
    Sem r (LockableFeature cfg)
  getFeatureForUser _uid = resolveServerFeature
  getFeatureForServer ::
    (GetFeatureConfigEffects r) =>
    Sem r (LockableFeature cfg)
  default getFeatureForServer ::
    (GetFeatureConfigEffects r) =>
    Sem r (LockableFeature cfg)
  getFeatureForServer = resolveServerFeature
  computeFeature ::
    (GetFeatureConfigEffects r) =>
    TeamId ->
    LockableFeature cfg ->
    DbFeature cfg ->
    Sem r (LockableFeature cfg)
  default computeFeature ::
    TeamId ->
    LockableFeature cfg ->
    DbFeature cfg ->
    Sem r (LockableFeature cfg)
  computeFeature _tid defFeature dbFeature =
    pure $ resolveDbFeature defFeature dbFeature

class (GetFeatureConfig cfg, GetFeatureConfigEffects r) => GetAllFeaturesForServerConstraints r cfg

instance (GetFeatureConfig cfg, GetFeatureConfigEffects r) => GetAllFeaturesForServerConstraints r cfg

class (GetFeatureConfig cfg, GetFeatureConfigEffects r) => GetAllTeamFeaturesForUserConstraints r cfg

instance (GetFeatureConfig cfg, GetFeatureConfigEffects r) => GetAllTeamFeaturesForUserConstraints r cfg

instance GetFeatureConfig SSOConfig

instance GetFeatureConfig SearchVisibilityAvailableConfig

instance GetFeatureConfig RequireExternalEmailVerificationConfig

instance GetFeatureConfig DigitalSignaturesConfig

instance GetFeatureConfig LegalholdConfig where
  computeFeature tid defFeature dbFeature =
    setLockableFeatureStatus defFeature <$> computeLegalHoldFeatureStatus tid dbFeature

instance GetFeatureConfig FileSharingConfig

instance GetFeatureConfig AppLockConfig

instance GetFeatureConfig ClassifiedDomainsConfig

instance GetFeatureConfig ConferenceCallingConfig where
  getFeatureForUser uid = do
    feat <- getAccountConferenceCallingConfigClient uid
    pure $ withLockStatus (def @(LockableFeature ConferenceCallingConfig)).lockStatus feat

  computeFeature _tid defFeature dbFeature =
    pure $
      let feat = applyDbFeature dbFeature $ setLockableFeatureStatus defFeature FeatureStatusEnabled
       in case feat.lockStatus of
            LockStatusLocked -> setLockableFeatureLockStatus defFeature LockStatusLocked
            LockStatusUnlocked -> feat

instance GetFeatureConfig SelfDeletingMessagesConfig

instance GetFeatureConfig GuestLinksConfig

instance GetFeatureConfig SndFactorPasswordChallengeConfig

instance GetFeatureConfig SearchVisibilityInboundConfig

instance GetFeatureConfig MLSConfig

instance GetFeatureConfig ChannelsConfig

instance GetFeatureConfig ExposeInvitationURLsToTeamAdminConfig where
  computeFeature tid defFeature dbFeature = do
    (ExposeInvitationURLsAllowlist allowList) <- inputs id
    let teamAllowed = tid `elem` allowList
        lockStatus = if teamAllowed then LockStatusUnlocked else LockStatusLocked
    pure $ resolveDbFeature defFeature (dbFeatureLockStatus lockStatus <> dbFeature)

instance GetFeatureConfig OutlookCalIntegrationConfig

instance GetFeatureConfig MlsE2EIdConfig

instance GetFeatureConfig MlsMigrationConfig

instance GetFeatureConfig EnforceFileDownloadLocationConfig

instance GetFeatureConfig LimitedEventFanoutConfig

instance GetFeatureConfig DomainRegistrationConfig

instance GetFeatureConfig CellsConfig

instance GetFeatureConfig CellsInternalConfig

instance GetFeatureConfig AllowedGlobalOperationsConfig

instance GetFeatureConfig AssetAuditLogConfig

instance GetFeatureConfig ConsumableNotificationsConfig

instance GetFeatureConfig ChatBubblesConfig

instance GetFeatureConfig AppsConfig

instance GetFeatureConfig SimplifiedUserConnectionRequestQRCodeConfig

instance GetFeatureConfig StealthUsersConfig

instance GetFeatureConfig MeetingsConfig

instance GetFeatureConfig MeetingsPremiumConfig where
  getFeatureForUser _uid = pure defLockedFeature
  getFeatureForServer = do
    defFeature <- resolveServerFeature @MeetingsPremiumConfig
    lic <- getLicense
    pure $ clampMeetingsPremiumToLicense lic defFeature
  computeFeature tid defFeature dbFeature = do
    lic <- getLicense
    let feat = resolveDbFeature defFeature dbFeature
    when (meetingsPremiumExceedsLicense lic feat) $
      TinyLog.warn $
        Log.msg ("meetingsPremium team config exceeds the license, serving the license-clamped value" :: ByteString)
          . Log.field "team" (toByteString' tid)
    pure $ clampMeetingsPremiumToLicense lic feat

instance GetFeatureConfig BackgroundEffectsConfig

instance GetFeatureConfig TotpConfig

instance GetFeatureConfig CallInvitationsConfig where
  getFeatureForUser _uid = getFeatureForServer
  getFeatureForServer = do
    defFeature <- resolveServerFeature @CallInvitationsConfig
    lic <- getLicense
    pure $ clampCallInvitationsToLicense lic defFeature
  computeFeature _tid defFeature dbFeature = do
    lic <- getLicense
    pure $ clampCallInvitationsToLicense lic (resolveDbFeature defFeature dbFeature)

instance GetFeatureConfig PreventAdminlessGroupsConfig
