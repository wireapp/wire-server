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

module Wire.FeaturesConfigSubsystem.MeetingsPremiumSpec (spec) where

import Data.Constraint (Dict (..))
import Data.Default (def)
import Data.Id (Id (..), TeamId, UserId)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.SOP (K (..), hcpure)
import Data.Tagged (Tagged)
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.State
import Test.Hspec
import Wire.API.Error (ErrorS)
import Wire.API.Error.Galley (GalleyError (AccessDenied, NotATeamMember))
import Wire.API.Team.Feature
import Wire.API.Team.Feature.TH (featureSingIsFeature)
import Wire.API.Team.FeatureFlags (FeatureDefaults (MeetingPremiumDefaults), FeatureFlags)
import Wire.BrigAPIAccess (BrigAPIAccess (GetAccountConferenceCallingConfigClient))
import Wire.ConversationStore qualified as ConversationStore
import Wire.FeaturesConfigSubsystem
import Wire.FeaturesConfigSubsystem.Interpreter (runFeaturesConfigSubsystem)
import Wire.FeaturesConfigSubsystem.Types hiding (getFeatureForServer)
import Wire.LegalHoldStore (LegalHoldStore (GetSettings, IsTeamLegalholdWhitelisted))
import Wire.Licensing.Effect (Licensing)
import Wire.Licensing.License (License (..), Meetings (..), fullLicense, missingLicense)
import Wire.Licensing.Mock (runLicenseMocked)
import Wire.TeamFeatureStore
import Wire.TeamFeatureStore.Error (TeamFeatureStoreError)
import Wire.TeamStore qualified as TeamStore
import Wire.TeamSubsystem (TeamSubsystem (AssertTeamExists))

type TestStack =
  '[ FeaturesConfigSubsystem,
     TeamFeatureStore,
     TeamSubsystem,
     TeamStore.TeamStore,
     ConversationStore.ConversationStore,
     LegalHoldStore,
     BrigAPIAccess,
     Licensing,
     Input FeatureFlags,
     Input ExposeInvitationURLsAllowlist,
     Input (FeatureDefaults LegalholdConfig),
     Error TeamFeatureStoreError,
     ErrorS 'NotATeamMember,
     ErrorS 'AccessDenied,
     State (Map (TeamId, Text) DbFeaturePatch)
   ]

inMemoryTeamFeatureStore ::
  (Member (State (Map (TeamId, Text) DbFeaturePatch)) r) =>
  InterpreterFor TeamFeatureStore r
inMemoryTeamFeatureStore = interpret $ \case
  GetDbFeature sing tid -> case featureSingIsFeature sing of
    Dict -> gets (Map.lookup (tid, featureNameOf sing))
  GetAllDbFeatures tid ->
    gets $ \st -> hcpure (Proxy @IsFeatureConfig) (lookupFeature tid st)
    where
      lookupFeature ::
        forall cfg.
        (IsFeatureConfig cfg) =>
        TeamId ->
        Map (TeamId, Text) DbFeaturePatch ->
        K (Maybe DbFeaturePatch) cfg
      lookupFeature t st = K $ Map.lookup (t, featureName @cfg) st
  _ -> error "unexpected TeamFeatureStore write in MeetingsPremiumSpec"
  where
    featureNameOf :: forall cfg. (IsFeatureConfig cfg) => FeatureSingleton cfg -> Text
    featureNameOf _ = featureName @cfg

stubTeamSubsystem :: InterpreterFor TeamSubsystem r
stubTeamSubsystem = interpret $ \case
  AssertTeamExists _ -> pure ()
  _ -> error "unexpected TeamSubsystem call in MeetingsPremiumSpec"

stubTeamStore :: Map UserId TeamId -> InterpreterFor TeamStore.TeamStore r
stubTeamStore userTeams = interpret $ \case
  TeamStore.GetOneUserTeam uid -> pure (Map.lookup uid userTeams)
  _ -> error "unexpected TeamStore call in MeetingsPremiumSpec"

stubConversationStore :: InterpreterFor ConversationStore.ConversationStore r
stubConversationStore = interpret $ \_ ->
  error "unexpected ConversationStore call in MeetingsPremiumSpec"

stubLegalHoldStore :: InterpreterFor LegalHoldStore r
stubLegalHoldStore = interpret $ \case
  IsTeamLegalholdWhitelisted _ -> pure False
  GetSettings _ -> pure Nothing
  _ -> error "unexpected LegalHoldStore call in MeetingsPremiumSpec"

stubBrigAPIAccess :: InterpreterFor BrigAPIAccess r
stubBrigAPIAccess = interpret $ \case
  GetAccountConferenceCallingConfigClient _ -> pure (Feature FeatureStatusDisabled def)
  _ -> error "unexpected BrigAPIAccess call in MeetingsPremiumSpec"

runStack ::
  License ->
  FeatureFlags ->
  Map UserId TeamId ->
  Map (TeamId, Text) DbFeaturePatch ->
  Sem TestStack a ->
  a
runStack lic flags userTeams initialDb =
  fromRight (error "unexpected TeamFeatureStoreError")
    . either (error . show) id
    . either (error . show) id
    . run
    . evalState initialDb
    . runError @(Tagged 'AccessDenied ())
    . runError @(Tagged 'NotATeamMember ())
    . runError @TeamFeatureStoreError
    . runInputConst @(FeatureDefaults LegalholdConfig) def
    . runInputConst (ExposeInvitationURLsAllowlist [])
    . runInputConst flags
    . runLicenseMocked lic
    . stubBrigAPIAccess
    . stubLegalHoldStore
    . stubConversationStore
    . stubTeamStore userTeams
    . stubTeamSubsystem
    . inMemoryTeamFeatureStore
    . runFeaturesConfigSubsystem

teamId :: TeamId
teamId = Id (read "00000000-0000-0000-0000-000000000100")

personalUserId :: UserId
personalUserId = Id (read "00000000-0000-0000-0000-000000000001")

mkMp :: Bool -> Bool -> Bool -> MeetingsPremiumConfig
mkMp = MeetingsPremiumConfig

allEnabledFeature :: LockableFeature MeetingsPremiumConfig
allEnabledFeature =
  LockableFeature FeatureStatusEnabled LockStatusUnlocked (MeetingsPremiumConfig True True True)

allEnabledFlags :: FeatureFlags
allEnabledFlags =
  npUpdate @MeetingsPremiumConfig (MeetingPremiumDefaults allEnabledFeature) def

dbRow :: LockableFeature MeetingsPremiumConfig -> Map (TeamId, Text) DbFeaturePatch
dbRow feat =
  Map.singleton
    (teamId, featureName @MeetingsPremiumConfig)
    LockableFeaturePatch
      { status = Just feat.status,
        lockStatus = Just feat.lockStatus,
        config = Just (serialiseDbConfig feat.config)
      }

licenseWith :: Bool -> Bool -> Bool -> License
licenseWith inv emails cal =
  missingLicense
    { meetings =
        Meetings
          { invitationLinks = inv,
            emailsSending = emails,
            calendarsIntegration = cal
          }
    }

spec :: Spec
spec = describe "FeaturesConfigSubsystem MeetingsPremium" $ do
  describe "defaults" $ do
    it "returns disabled, locked, and all-false under missingLicense" $ do
      let feat = runStack missingLicense def Map.empty Map.empty (getFeatureForTeam @_ @MeetingsPremiumConfig teamId)
      feat `shouldBe` LockableFeature FeatureStatusDisabled LockStatusLocked (mkMp False False False)

    it "returns disabled, locked, and all-false under fullLicense" $ do
      let feat = runStack fullLicense def Map.empty Map.empty (getFeatureForTeam @_ @MeetingsPremiumConfig teamId)
      feat `shouldBe` LockableFeature FeatureStatusDisabled LockStatusLocked (mkMp False False False)

  describe "read clamping" $ do
    it "returns unlocked enabled all-true DB row intact under fullLicense" $ do
      let (single, allFeats) =
            runStack fullLicense def Map.empty (dbRow allEnabledFeature) $ do
              s <- getFeatureForTeam @_ @MeetingsPremiumConfig teamId
              a <- getAllTeamFeaturesForTeam teamId
              pure (s, npProject @MeetingsPremiumConfig a)
      single `shouldBe` allEnabledFeature
      allFeats `shouldBe` allEnabledFeature

    it "clamps unlocked DB row attributes to a partial license" $ do
      let partialLic = licenseWith True False True
          expected = LockableFeature FeatureStatusEnabled LockStatusUnlocked (mkMp True False True)
          (single, allFeats) =
            runStack partialLic def Map.empty (dbRow allEnabledFeature) $ do
              s <- getFeatureForTeam @_ @MeetingsPremiumConfig teamId
              a <- getAllTeamFeaturesForTeam teamId
              pure (s, npProject @MeetingsPremiumConfig a)
      single `shouldBe` expected
      allFeats `shouldBe` expected

    it "clamps unlocked DB row to disabled and all-false when license expires/is missing" $ do
      let expected = LockableFeature FeatureStatusDisabled LockStatusUnlocked (mkMp False False False)
          (single, allFeats) =
            runStack missingLicense def Map.empty (dbRow allEnabledFeature) $ do
              s <- getFeatureForTeam @_ @MeetingsPremiumConfig teamId
              a <- getAllTeamFeaturesForTeam teamId
              pure (s, npProject @MeetingsPremiumConfig a)
      single `shouldBe` expected
      allFeats `shouldBe` expected

    it "reverts a locked DB row to server default clamped by license" $ do
      let lockedRow =
            LockableFeature FeatureStatusEnabled LockStatusLocked (mkMp True True True)
          partialLic = licenseWith False True False
          featDefaultFlags =
            runStack partialLic def Map.empty (dbRow lockedRow) (getFeatureForTeam @_ @MeetingsPremiumConfig teamId)
          featOverriddenFlags =
            runStack partialLic allEnabledFlags Map.empty (dbRow lockedRow) (getFeatureForTeam @_ @MeetingsPremiumConfig teamId)
      featDefaultFlags `shouldBe` LockableFeature FeatureStatusDisabled LockStatusLocked (mkMp False False False)
      featOverriddenFlags `shouldBe` LockableFeature FeatureStatusEnabled LockStatusLocked (mkMp False True False)

    it "clamps server FeatureFlags defaults on GetFeatureForServer, GetAllTeamFeaturesForServer, and GetFeatureForTeam" $ do
      let partialLic = licenseWith False False True
          expectedPartial = LockableFeature FeatureStatusEnabled LockStatusUnlocked (mkMp False False True)
          expectedMissing = LockableFeature FeatureStatusDisabled LockStatusUnlocked (mkMp False False False)
          readAll lic =
            runStack lic allEnabledFlags Map.empty Map.empty $ do
              srv <- getFeatureForServer @_ @MeetingsPremiumConfig
              allSrv <- npProject @MeetingsPremiumConfig <$> getAllTeamFeaturesForServer
              team <- getFeatureForTeam @_ @MeetingsPremiumConfig teamId
              pure (srv, allSrv, team)
      readAll partialLic `shouldBe` (expectedPartial, expectedPartial, expectedPartial)
      readAll missingLicense `shouldBe` (expectedMissing, expectedMissing, expectedMissing)

  describe "personal (non-team) users" $ do
    it "always returns disabled, locked, and all-false even under fullLicense and enabled server defaults" $ do
      let expected = LockableFeature FeatureStatusDisabled LockStatusLocked (mkMp False False False)
          (single, allForUser) =
            runStack fullLicense allEnabledFlags Map.empty Map.empty $ do
              s <- getFeatureForTeamUser @_ @MeetingsPremiumConfig personalUserId Nothing
              a <- npProject @MeetingsPremiumConfig <$> getAllTeamFeaturesForUser personalUserId
              pure (s, a)
      single `shouldBe` expected
      allForUser `shouldBe` expected

  describe "write validation" $ do
    describe "unlicensed (missingLicense)" $ do
      it "allows disabled with all-false attributes" $ do
        meetingsPremiumExceedsLicense
          missingLicense
          (LockableFeature FeatureStatusDisabled LockStatusUnlocked (MeetingsPremiumConfig False False False))
          `shouldBe` False

      it "rejects enabled even when all attributes are false" $ do
        meetingsPremiumExceedsLicense
          missingLicense
          (LockableFeature FeatureStatusEnabled LockStatusUnlocked (MeetingsPremiumConfig False False False))
          `shouldBe` True

      it "rejects disabled when any attribute is true" $ do
        forM_
          [ mkMp True False False,
            mkMp False True False,
            mkMp False False True
          ]
          $ \cfg ->
            meetingsPremiumExceedsLicense
              missingLicense
              (LockableFeature FeatureStatusDisabled LockStatusUnlocked cfg)
              `shouldBe` True

      it "allows unlocking via PATCH on default state and rejects enabling via PATCH" $ do
        let unlockPatch = LockableFeaturePatch Nothing (Just LockStatusUnlocked) Nothing
            enablePatch = LockableFeaturePatch (Just FeatureStatusEnabled) Nothing Nothing
        meetingsPremiumExceedsLicense
          missingLicense
          (applyMeetingsPremiumPatchForValidation missingLicense def unlockPatch)
          `shouldBe` False
        meetingsPremiumExceedsLicense
          missingLicense
          (applyMeetingsPremiumPatchForValidation missingLicense def enablePatch)
          `shouldBe` True

      it "allows locking or disabling a stale pre-downgrade DB row via PATCH" $ do
        let lockPatch = LockableFeaturePatch Nothing (Just LockStatusLocked) Nothing
            disablePatch = LockableFeaturePatch (Just FeatureStatusDisabled) Nothing Nothing
        meetingsPremiumExceedsLicense
          missingLicense
          (applyMeetingsPremiumPatchForValidation missingLicense allEnabledFeature lockPatch)
          `shouldBe` False
        meetingsPremiumExceedsLicense
          missingLicense
          (applyMeetingsPremiumPatchForValidation missingLicense allEnabledFeature disablePatch)
          `shouldBe` False

    describe "partial license" $ do
      it "allows only the licensed attribute when a single flag is licensed" $ do
        let cases =
              [ ( licenseWith True False False,
                  mkMp True False False,
                  [mkMp False True False, mkMp False False True]
                ),
                ( licenseWith False True False,
                  mkMp False True False,
                  [mkMp True False False, mkMp False False True]
                ),
                ( licenseWith False False True,
                  mkMp False False True,
                  [mkMp True False False, mkMp False True False]
                )
              ]
        forM_ cases $ \(lic, allowedCfg, rejectedCfgs) -> do
          meetingsPremiumExceedsLicense
            lic
            (LockableFeature FeatureStatusEnabled LockStatusUnlocked allowedCfg)
            `shouldBe` False
          meetingsPremiumExceedsLicense
            lic
            (LockableFeature FeatureStatusEnabled LockStatusUnlocked (MeetingsPremiumConfig False False False))
            `shouldBe` False
          forM_ rejectedCfgs $ \cfg ->
            meetingsPremiumExceedsLicense
              lic
              (LockableFeature FeatureStatusEnabled LockStatusUnlocked cfg)
              `shouldBe` True

    describe "full license" $ do
      it "allows every status and attribute combination" $ do
        forM_ [FeatureStatusEnabled, FeatureStatusDisabled] $ \st ->
          forM_ [False, True] $ \inv ->
            forM_ [False, True] $ \emails ->
              forM_ [False, True] $ \cal ->
                meetingsPremiumExceedsLicense
                  fullLicense
                  (LockableFeature st LockStatusUnlocked (MeetingsPremiumConfig inv emails cal))
                  `shouldBe` False
