{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.API.Team.FeatureFlags
  ( GetFeatureDefaults (..),
    FeatureDefaults (..),
    FeatureFlags,
    FanoutLimit,
    featureDefaults,
    defaultFanoutLimit,
    currentFanoutLimit,
    notTeamMember,
    findTeamMember,
    isTeamMember,
    isTeamOwner,
    canSeePermsOf,
  )
where

import Control.Lens (view)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types qualified as A
import Data.ByteString (toStrict)
import Data.ByteString.UTF8 qualified as UTF8
import Data.Default
import Data.Id (UserId)
import Data.OpenApi qualified as S
import Data.Range (Range, fromRange, toRange, unsafeRange)
import Data.SOP
import Data.Schema
import Data.Set qualified as Set
import Imports
import Wire.API.Team.Feature
import Wire.API.Team.Member
import Wire.API.Team.Permission

type FanoutLimit = Range 1 HardTruncationLimit Int32

defaultFanoutLimit :: FanoutLimit
defaultFanoutLimit = toRange (Proxy @HardTruncationLimit)

currentFanoutLimit :: Word32 -> Maybe FanoutLimit -> FanoutLimit
currentFanoutLimit maxTeamSize maxFanoutSize =
  let optFanoutLimit = fromIntegral . fromRange $ fromMaybe defaultFanoutLimit maxFanoutSize
      maxSize = fromIntegral maxTeamSize
   in unsafeRange (min maxSize optFanoutLimit)

-- | Used to extract the feature config type out of 'FeatureDefaults' or
-- related types.
type family ConfigOf a

type instance ConfigOf (FeatureDefaults cfg) = cfg

-- | Convert a feature default value to an actual 'LockableFeature'.
class GetFeatureDefaults a where
  featureDefaults1 :: a -> LockableFeature (ConfigOf a)

type instance ConfigOf (Feature cfg) = cfg

instance (IsFeatureConfig cfg) => GetFeatureDefaults (Feature cfg) where
  featureDefaults1 = withLockStatus (def @(LockableFeature cfg)).lockStatus

-- | Some features do not have a configured default value, so this takes it
-- wholly from the 'Default' instance.
newtype FixedDefaults cfg = FixedDefaults (FeatureDefaults cfg)

type instance ConfigOf (FixedDefaults cfg) = cfg

instance (IsFeatureConfig cfg) => GetFeatureDefaults (FixedDefaults cfg) where
  featureDefaults1 _ = def

type instance ConfigOf (LockableFeature cfg) = cfg

instance GetFeatureDefaults (LockableFeature cfg) where
  featureDefaults1 = id

data family FeatureDefaults cfg

data instance FeatureDefaults LegalholdConfig
  = FeatureLegalHoldDisabledPermanently
  | FeatureLegalHoldDisabledByDefault
  | FeatureLegalHoldWhitelistTeamsAndImplicitConsent
  deriving stock (Eq, Ord, Show)
  deriving (ParseFeatureDefaults) via RequiredField LegalholdConfig
  deriving (GetFeatureDefaults) via FixedDefaults LegalholdConfig
  deriving (S.ToSchema) via Schema (FeatureDefaults LegalholdConfig)

instance Default (FeatureDefaults LegalholdConfig) where
  def = FeatureLegalHoldDisabledByDefault

instance ToSchema (FeatureDefaults LegalholdConfig) where
  schema = mkSchema d r w
    where
      d = pure $ S.NamedSchema (Just "FeatureDefaults LegalholdConfig") mempty
      r = parseJSON
      w = Just . toJSON

instance FromJSON (FeatureDefaults LegalholdConfig) where
  parseJSON (String "disabled-permanently") = pure $ FeatureLegalHoldDisabledPermanently
  parseJSON (String "disabled-by-default") = pure $ FeatureLegalHoldDisabledByDefault
  parseJSON (String "whitelist-teams-and-implicit-consent") = pure FeatureLegalHoldWhitelistTeamsAndImplicitConsent
  parseJSON bad = fail $ "FeatureLegalHold: " <> (UTF8.toString . toStrict . encode $ bad)

instance ToJSON (FeatureDefaults LegalholdConfig) where
  toJSON =
    \case
      FeatureLegalHoldDisabledPermanently -> String "disabled-permanently"
      FeatureLegalHoldDisabledByDefault -> String "disabled-by-default"
      FeatureLegalHoldWhitelistTeamsAndImplicitConsent -> String "whitelist-teams-and-implicit-consent"

data instance FeatureDefaults SSOConfig
  = FeatureSSOEnabledByDefault
  | FeatureSSODisabledByDefault
  deriving stock (Eq, Ord, Show)
  deriving (ParseFeatureDefaults) via RequiredField SSOConfig

instance Default (FeatureDefaults SSOConfig) where
  def = FeatureSSOEnabledByDefault

instance FromJSON (FeatureDefaults SSOConfig) where
  parseJSON (String "enabled-by-default") = pure FeatureSSOEnabledByDefault
  parseJSON (String "disabled-by-default") = pure FeatureSSODisabledByDefault
  parseJSON bad = fail $ "FeatureSSO: " <> (UTF8.toString . toStrict . encode $ bad)

instance ToJSON (FeatureDefaults SSOConfig) where
  toJSON =
    \case
      FeatureSSOEnabledByDefault -> String "enabled-by-default"
      FeatureSSODisabledByDefault -> String "disabled-by-default"

instance GetFeatureDefaults (FeatureDefaults SSOConfig) where
  featureDefaults1 flag =
    def
      { status = case flag of
          FeatureSSOEnabledByDefault -> FeatureStatusEnabled
          FeatureSSODisabledByDefault -> FeatureStatusDisabled
      }

-- | Default value for all teams that have not enabled or disabled this feature explicitly.
--
-- Both the historic string values (@enabled-by-default@ \/ @disabled-by-default@)
-- and the standard object format (@{"defaults": {"status": ..., "lockStatus": ...}}@)
-- are accepted, so that the instance-wide default can also lock the feature.
newtype instance FeatureDefaults SearchVisibilityAvailableConfig
  = SearchVisibilityAvailableDefaults (LockableFeature SearchVisibilityAvailableConfig)
  deriving stock (Eq, Show)
  deriving newtype (GetFeatureDefaults)

instance Default (FeatureDefaults SearchVisibilityAvailableConfig) where
  def = SearchVisibilityAvailableDefaults defUnlockedFeature

instance ParseFeatureDefaults (FeatureDefaults SearchVisibilityAvailableConfig) where
  parseFeatureDefaults obj = do
    -- Accept both the current feature key and the legacy team-scoped key.
    mCurrent <- obj .:? featureKey @SearchVisibilityAvailableConfig
    mLegacy <- obj .:? "teamSearchVisibility"
    pure $ fromMaybe def (mCurrent <|> mLegacy)

instance FromJSON (FeatureDefaults SearchVisibilityAvailableConfig) where
  parseJSON (String "enabled-by-default") = pure . SearchVisibilityAvailableDefaults $ defUnlockedFeature
  parseJSON (String "disabled-by-default") =
    pure . SearchVisibilityAvailableDefaults $ setLockableFeatureStatus defUnlockedFeature FeatureStatusDisabled
  parseJSON v =
    SearchVisibilityAvailableDefaults
      <$> (withObject "FeatureSearchVisibility defaults" (.: "defaults") v >>= parseLockableFeatureDefaults)

instance ToJSON (FeatureDefaults SearchVisibilityAvailableConfig) where
  toJSON (SearchVisibilityAvailableDefaults feat) = case feat.lockStatus of
    -- Emit the historic strings whenever possible, so that existing
    -- configurations round-trip unchanged; only a locked feature requires
    -- the object format.
    LockStatusUnlocked -> String . defaultsString $ feat.status
    LockStatusLocked -> toJSON (Defaults feat)
    where
      defaultsString = \case
        FeatureStatusEnabled -> "enabled-by-default"
        FeatureStatusDisabled -> "disabled-by-default"

newtype instance FeatureDefaults SearchVisibilityInboundConfig
  = SearchVisibilityInboundDefaults (LockableFeature SearchVisibilityInboundConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (ToJSON) via Defaults (LockableFeature SearchVisibilityInboundConfig)
  deriving (ParseFeatureDefaults) via OptionalField SearchVisibilityInboundConfig

instance FromJSON (FeatureDefaults SearchVisibilityInboundConfig) where
  parseJSON v =
    SearchVisibilityInboundDefaults
      <$> (withObject "searchVisibilityInbound defaults" (.: "defaults") v >>= parseLockableFeatureDefaults)

newtype instance FeatureDefaults RequireExternalEmailVerificationConfig
  = RequireExternalEmailVerificationDefaults (Feature RequireExternalEmailVerificationConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (Feature RequireExternalEmailVerificationConfig)

instance ParseFeatureDefaults (FeatureDefaults RequireExternalEmailVerificationConfig) where
  parseFeatureDefaults obj =
    do
      -- Accept the legacy typo in config input for backward compatibility,
      -- but prefer the canonical feature key when both are present.
      mCanonical :: Maybe (FeatureDefaults RequireExternalEmailVerificationConfig) <- obj .:? featureKey @RequireExternalEmailVerificationConfig
      mLegacy :: Maybe (FeatureDefaults RequireExternalEmailVerificationConfig) <- obj .:? "validateSAMLEmails"
      pure $ fromMaybe def (mCanonical <|> mLegacy)

data instance FeatureDefaults DigitalSignaturesConfig = DigitalSignaturesDefaults
  deriving stock (Eq, Show)
  deriving (GetFeatureDefaults) via FixedDefaults DigitalSignaturesConfig

instance Default (FeatureDefaults DigitalSignaturesConfig) where
  def = DigitalSignaturesDefaults

instance ParseFeatureDefaults (FeatureDefaults DigitalSignaturesConfig) where
  parseFeatureDefaults _ = pure DigitalSignaturesDefaults

instance ToJSON (FeatureDefaults DigitalSignaturesConfig) where
  toJSON =
    \case
      DigitalSignaturesDefaults -> String "digital-signatures-defaults"

newtype instance FeatureDefaults AppLockConfig
  = AppLockDefaults (Feature AppLockConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (Feature AppLockConfig)
  deriving (ParseFeatureDefaults) via OptionalField AppLockConfig

newtype instance FeatureDefaults FileSharingConfig
  = FileSharingDefaults (LockableFeature FileSharingConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature FileSharingConfig)
  deriving (ParseFeatureDefaults) via OptionalField FileSharingConfig

newtype instance FeatureDefaults ClassifiedDomainsConfig
  = ClassifiedDomainsDefaults (Feature ClassifiedDomainsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, FromJSON, ToJSON)
  deriving (ParseFeatureDefaults) via OptionalField ClassifiedDomainsConfig
  deriving (GetFeatureDefaults) via Feature ClassifiedDomainsConfig

newtype instance FeatureDefaults ConferenceCallingConfig
  = ConferenceCallingDefaults (LockableFeature ConferenceCallingConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature ConferenceCallingConfig)
  deriving (ParseFeatureDefaults) via OptionalField ConferenceCallingConfig

newtype instance FeatureDefaults SelfDeletingMessagesConfig
  = SelfDeletingMessagesDefaults (LockableFeature SelfDeletingMessagesConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature SelfDeletingMessagesConfig)
  deriving (ParseFeatureDefaults) via OptionalField SelfDeletingMessagesConfig

newtype instance FeatureDefaults GuestLinksConfig
  = GuestLinksDefaults (LockableFeature GuestLinksConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature GuestLinksConfig)
  deriving (ParseFeatureDefaults) via OptionalField GuestLinksConfig

newtype instance FeatureDefaults SndFactorPasswordChallengeConfig
  = SndFactorPasswordChallengeDefaults (LockableFeature SndFactorPasswordChallengeConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature SndFactorPasswordChallengeConfig)
  deriving (ParseFeatureDefaults) via OptionalField SndFactorPasswordChallengeConfig

newtype instance FeatureDefaults MLSConfig
  = MLSDefaults (LockableFeature MLSConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature MLSConfig)
  deriving (ParseFeatureDefaults) via OptionalField MLSConfig

newtype instance FeatureDefaults ChannelsConfig
  = ChannelsDefaults (LockableFeature ChannelsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature ChannelsConfig)
  deriving (ParseFeatureDefaults) via OptionalField ChannelsConfig

newtype instance FeatureDefaults PreventAdminlessGroupsConfig
  = PreventAdminlessGroupsDefaults (LockableFeature PreventAdminlessGroupsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature PreventAdminlessGroupsConfig)
  deriving (ParseFeatureDefaults) via OptionalField PreventAdminlessGroupsConfig

newtype instance FeatureDefaults CellsInternalConfig
  = CellsInternalDefaults (LockableFeature CellsInternalConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature CellsInternalConfig)
  deriving (ParseFeatureDefaults) via OptionalField CellsInternalConfig

data instance FeatureDefaults ExposeInvitationURLsToTeamAdminConfig
  = ExposeInvitationURLsToTeamAdminDefaults
  deriving stock (Eq, Show)
  deriving (GetFeatureDefaults) via FixedDefaults ExposeInvitationURLsToTeamAdminConfig

instance Default (FeatureDefaults ExposeInvitationURLsToTeamAdminConfig) where
  def = ExposeInvitationURLsToTeamAdminDefaults

instance ParseFeatureDefaults (FeatureDefaults ExposeInvitationURLsToTeamAdminConfig) where
  parseFeatureDefaults _ = pure ExposeInvitationURLsToTeamAdminDefaults

instance ToJSON (FeatureDefaults ExposeInvitationURLsToTeamAdminConfig) where
  toJSON =
    \case
      ExposeInvitationURLsToTeamAdminDefaults -> String "expose-invitation-urls-to-team-admin-defaults"

newtype instance FeatureDefaults OutlookCalIntegrationConfig
  = OutlookCalIntegrationDefaults (LockableFeature OutlookCalIntegrationConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature OutlookCalIntegrationConfig)
  deriving (ParseFeatureDefaults) via OptionalField OutlookCalIntegrationConfig

newtype instance FeatureDefaults MlsE2EIdConfig
  = MlsE2EIdDefaults (LockableFeature MlsE2EIdConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature MlsE2EIdConfig)
  deriving (ParseFeatureDefaults) via OptionalField MlsE2EIdConfig

newtype instance FeatureDefaults MlsMigrationConfig
  = MlsMigrationDefaults (LockableFeature MlsMigrationConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature MlsMigrationConfig)
  deriving (ParseFeatureDefaults) via OptionalField MlsMigrationConfig

newtype instance FeatureDefaults EnforceFileDownloadLocationConfig
  = EnforceFileDownloadLocationDefaults (LockableFeature EnforceFileDownloadLocationConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature EnforceFileDownloadLocationConfig)
  deriving (ParseFeatureDefaults) via OptionalField EnforceFileDownloadLocationConfig

newtype instance FeatureDefaults LimitedEventFanoutConfig
  = LimitedEventFanoutDefaults (Feature LimitedEventFanoutConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (Feature LimitedEventFanoutConfig)
  deriving (ParseFeatureDefaults) via OptionalField LimitedEventFanoutConfig

newtype instance FeatureDefaults DomainRegistrationConfig
  = DomainRegistrationConfigDefaults (LockableFeature DomainRegistrationConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature DomainRegistrationConfig)
  deriving (ParseFeatureDefaults) via OptionalField DomainRegistrationConfig

newtype instance FeatureDefaults CellsConfig
  = CellsConfigDefaults (LockableFeature CellsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature CellsConfig)
  deriving (ParseFeatureDefaults) via OptionalField CellsConfig

newtype instance FeatureDefaults AllowedGlobalOperationsConfig
  = AllowedGlobalOperationsConfigDefaults (Feature AllowedGlobalOperationsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, FromJSON, ToJSON)
  deriving (ParseFeatureDefaults) via OptionalField AllowedGlobalOperationsConfig
  deriving (GetFeatureDefaults) via Feature AllowedGlobalOperationsConfig

newtype instance FeatureDefaults AssetAuditLogConfig
  = AssetAuditLogDefaults (Feature AssetAuditLogConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, FromJSON, ToJSON)
  deriving (ParseFeatureDefaults) via OptionalField AssetAuditLogConfig
  deriving (GetFeatureDefaults) via Feature AssetAuditLogConfig

newtype instance FeatureDefaults ConsumableNotificationsConfig
  = ConsumableNotificationsDefaults (LockableFeature ConsumableNotificationsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature ConsumableNotificationsConfig)
  deriving (ParseFeatureDefaults) via OptionalField ConsumableNotificationsConfig

newtype instance FeatureDefaults ChatBubblesConfig
  = ChatBubblesDefaults (LockableFeature ChatBubblesConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature ChatBubblesConfig)
  deriving (ParseFeatureDefaults) via OptionalField ChatBubblesConfig

newtype instance FeatureDefaults AppsConfig
  = AppsDefaults (LockableFeature AppsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature AppsConfig)
  deriving (ParseFeatureDefaults) via OptionalField AppsConfig

newtype instance FeatureDefaults SimplifiedUserConnectionRequestQRCodeConfig
  = SimplifiedUserConnectionRequestQRCodeDefaults (LockableFeature SimplifiedUserConnectionRequestQRCodeConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature SimplifiedUserConnectionRequestQRCodeConfig)
  deriving (ParseFeatureDefaults) via OptionalField SimplifiedUserConnectionRequestQRCodeConfig

newtype instance FeatureDefaults StealthUsersConfig
  = StealthUsersDefaults (LockableFeature StealthUsersConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature StealthUsersConfig)
  deriving (ParseFeatureDefaults) via OptionalField StealthUsersConfig

newtype instance FeatureDefaults MeetingsConfig
  = MeetingDefaults (LockableFeature MeetingsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature MeetingsConfig)
  deriving (ParseFeatureDefaults) via OptionalField MeetingsConfig

newtype instance FeatureDefaults MeetingsPremiumConfig
  = MeetingPremiumDefaults (LockableFeature MeetingsPremiumConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature MeetingsPremiumConfig)
  deriving (ParseFeatureDefaults) via OptionalField MeetingsPremiumConfig

newtype instance FeatureDefaults BackgroundEffectsConfig
  = BackgroundEffectsDefaults (LockableFeature BackgroundEffectsConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature BackgroundEffectsConfig)
  deriving (ParseFeatureDefaults) via OptionalField BackgroundEffectsConfig

newtype instance FeatureDefaults TotpConfig
  = TotpDefaults (LockableFeature TotpConfig)
  deriving stock (Eq, Show)
  deriving newtype (Default, GetFeatureDefaults)
  deriving (FromJSON, ToJSON) via Defaults (LockableFeature TotpConfig)
  deriving (ParseFeatureDefaults) via OptionalField TotpConfig

featureKey :: forall cfg. (IsFeatureConfig cfg) => Key.Key
featureKey = Key.fromText $ featureName @cfg

class ParseFeatureDefaults a where
  parseFeatureDefaults :: A.Object -> A.Parser a

newtype RequiredField cfg = RequiredField (FeatureDefaults cfg)

instance
  (IsFeatureConfig cfg, FromJSON (FeatureDefaults cfg)) =>
  ParseFeatureDefaults (RequiredField cfg)
  where
  parseFeatureDefaults obj = RequiredField <$> obj .: featureKey @cfg

newtype OptionalField cfg = OptionalField (FeatureDefaults cfg)

instance
  ( IsFeatureConfig cfg,
    Default (FeatureDefaults cfg),
    FromJSON (FeatureDefaults cfg)
  ) =>
  ParseFeatureDefaults (OptionalField cfg)
  where
  parseFeatureDefaults obj = OptionalField <$> obj .:? featureKey @cfg .!= def

type FeatureFlags = AllFeatures FeatureDefaults

class (Default (FeatureDefaults cfg)) => DefaultFeatureDefaults cfg

instance (Default (FeatureDefaults cfg)) => DefaultFeatureDefaults cfg

instance Default FeatureFlags where
  def = hcpure (Proxy @DefaultFeatureDefaults) def

featureDefaults ::
  forall cfg.
  ( GetFeatureDefaults (FeatureDefaults cfg),
    NpProject cfg Features
  ) =>
  FeatureFlags ->
  LockableFeature cfg
featureDefaults = featureDefaults1 . npProject

class FeatureFlagsFromObject f cfgs where
  featureFlagsFromObject :: A.Object -> A.Parser (NP f cfgs)

instance FeatureFlagsFromObject f '[] where
  featureFlagsFromObject _ = pure Nil

instance
  ( ParseFeatureDefaults (f cfg),
    FeatureFlagsFromObject f cfgs
  ) =>
  FeatureFlagsFromObject f (cfg : cfgs)
  where
  featureFlagsFromObject obj =
    (:*)
      <$> parseFeatureDefaults obj
      <*> featureFlagsFromObject obj

instance
  (FeatureFlagsFromObject FeatureDefaults Features) =>
  FromJSON FeatureFlags
  where
  parseJSON = withObject "FeatureFlags" featureFlagsFromObject

class FeatureFlagsToPairs f cfgs where
  featureFlagsToPairs :: NP f cfgs -> [A.Pair]

instance FeatureFlagsToPairs f '[] where
  featureFlagsToPairs _ = []

instance
  ( ToJSON (f cfg),
    IsFeatureConfig cfg,
    FeatureFlagsToPairs f cfgs
  ) =>
  FeatureFlagsToPairs f (cfg : cfgs)
  where
  featureFlagsToPairs (x :* xs) = (featureKey @cfg, toJSON x) : featureFlagsToPairs xs

instance ToJSON FeatureFlags where
  toJSON = A.object . featureFlagsToPairs

newtype Defaults a = Defaults {_unDefaults :: a}

instance (FromJSON a) => FromJSON (Defaults a) where
  parseJSON = withObject "default object" $ \ob ->
    Defaults <$> (ob .: "defaults")

instance (ToJSON a) => ToJSON (Defaults a) where
  toJSON (Defaults x) = A.object [("defaults", toJSON x)]

-- | Parse the inner object of a feature defaults configuration, i.e. the
-- value inside the @defaults@ key.  Both 'lockStatus' and 'config' are
-- optional: a missing 'lockStatus' yields 'LockStatusUnlocked' and a missing
-- 'config' yields 'def'.  This keeps historic configurations working that
-- predate 'LockableFeature'-based defaults (they did not have a
-- @lockStatus@).
parseLockableFeatureDefaults ::
  forall cfg.
  (Default cfg, ToSchema cfg) =>
  A.Value ->
  A.Parser (LockableFeature cfg)
parseLockableFeatureDefaults = A.withObject "lockable feature defaults" $ \o -> do
  status <- o .: "status"
  lockStatus <- o .:? "lockStatus" .!= LockStatusUnlocked
  config <- o .:? "config" >>= maybe (pure def) (schemaParseJSON @cfg)
  pure LockableFeature {status, lockStatus, config}

notTeamMember :: [UserId] -> [TeamMember] -> [UserId]
notTeamMember uids tmms =
  Set.toList $
    Set.fromList uids `Set.difference` Set.fromList (map (view userId) tmms)

isTeamMember :: (Foldable m) => UserId -> m TeamMember -> Bool
isTeamMember u = isJust . findTeamMember u

findTeamMember :: (Foldable m) => UserId -> m TeamMember -> Maybe TeamMember
findTeamMember u = find ((u ==) . view userId)

isTeamOwner :: TeamMemberOptPerms -> Bool
isTeamOwner tm = optionalPermissions tm == Just fullPermissions

canSeePermsOf :: TeamMember -> TeamMember -> Bool
canSeePermsOf seeer seeee =
  seeer `hasPermission` GetMemberPermissions || seeer == seeee
