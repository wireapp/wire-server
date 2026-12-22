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

module Wire.FeaturesConfigSubsystem.CallInvitationsSpec (spec) where

import Data.Aeson qualified as A
import Data.Default (def)
import Data.Id (Id (..), TeamId, UserId)
import Data.Map.Strict qualified as Map
import Data.Qualified (Qualified)
import Data.Tagged (Tagged)
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.State
import Polysemy.TinyLog (TinyLog)
import Test.Hspec
import Wire.API.Error (ErrorS)
import Wire.API.Error.Galley (GalleyError (AccessDenied, NotATeamMember))
import Wire.API.Team.Feature
import Wire.API.Team.FeatureFlags (FeatureDefaults (CallInvitationsDefaults), FeatureFlags)
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.ConversationStore qualified as ConversationStore
import Wire.FeaturesConfigSubsystem
import Wire.FeaturesConfigSubsystem.Interpreter (runFeaturesConfigSubsystem)
import Wire.FeaturesConfigSubsystem.Types hiding (getFeatureForServer)
import Wire.LegalHoldStore (LegalHoldStore)
import Wire.Licensing.Effect (Licensing)
import Wire.Licensing.License (Entitlement (..), License (..), fullLicense, missingLicense)
import Wire.Licensing.Mock (runLicenseMocked)
import Wire.MockInterpreters
import Wire.TeamFeatureStore
import Wire.TeamFeatureStore.Error (TeamFeatureStoreError)
import Wire.TeamStore qualified as TeamStore
import Wire.TeamSubsystem (TeamSubsystem)

type TestStack =
  '[ FeaturesConfigSubsystem,
     TeamFeatureStore,
     TeamSubsystem,
     TeamStore.TeamStore,
     ConversationStore.ConversationStore,
     LegalHoldStore,
     BrigAPIAccess,
     Licensing,
     TinyLog,
     Input FeatureFlags,
     Input ExposeInvitationURLsAllowlist,
     Input (FeatureDefaults LegalholdConfig),
     Error TeamFeatureStoreError,
     ErrorS 'NotATeamMember,
     ErrorS 'AccessDenied,
     State [Qualified UserId],
     State (Map (TeamId, Text) DbFeaturePatch)
   ]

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
    . evalState []
    . runError @(Tagged 'AccessDenied ())
    . runError @(Tagged 'NotATeamMember ())
    . runError @TeamFeatureStoreError
    . runInputConst @(FeatureDefaults LegalholdConfig) def
    . runInputConst (ExposeInvitationURLsAllowlist [])
    . runInputConst flags
    . noopLogger
    . runLicenseMocked lic
    . conferenceCallingDisabledBrigAPIAccessInterpreter
    . noLegalHoldStoreInterpreter
    . inMemoryConversationStoreInterpreter mempty
    . userTeamsTeamStoreInterpreter userTeams
    . allTeamsExistTeamSubsystemInterpreter
    . inMemoryTeamFeatureStoreInterpreter
    . runFeaturesConfigSubsystem

teamId :: TeamId
teamId = Id (read "00000000-0000-0000-0000-000000000100")

personalUserId :: UserId
personalUserId = Id (read "00000000-0000-0000-0000-000000000001")

feature :: FeatureStatus -> LockStatus -> Int -> LockableFeature CallInvitationsConfig
feature st ls n = LockableFeature st ls (CallInvitationsConfig n)

enabledFlags :: Int -> FeatureFlags
enabledFlags n =
  npUpdate @CallInvitationsConfig (CallInvitationsDefaults (feature FeatureStatusEnabled LockStatusUnlocked n)) def

dbRow :: LockableFeature CallInvitationsConfig -> Map (TeamId, Text) DbFeaturePatch
dbRow feat =
  Map.singleton
    (teamId, featureName @CallInvitationsConfig)
    LockableFeaturePatch
      { status = Just feat.status,
        lockStatus = Just feat.lockStatus,
        config = Just (serialiseDbConfig feat.config)
      }

-- | A license with the call invitations entitlement and, optionally, a
-- @call_invitations_max_guests@ limit.
licensed :: Maybe A.Value -> License
licensed mLimit =
  missingLicense
    { entitlements = [Entitlement "call_invitations"],
      limits = foldMap (Map.singleton "call_invitations_max_guests") mLimit
    }

spec :: Spec
spec = describe "FeaturesConfigSubsystem CallInvitations" $ do
  describe "defaults" $ do
    it "is disabled and locked with maxGuests 3" $ do
      let feat = runStack (licensed Nothing) def Map.empty Map.empty (getFeatureForTeam @_ @CallInvitationsConfig teamId)
      feat `shouldBe` feature FeatureStatusDisabled LockStatusLocked 3

  describe "licensing" $ do
    it "requires the call_invitations entitlement" $ do
      callInvitationsLicensed missingLicense `shouldBe` False
      callInvitationsLicensed fullLicense `shouldBe` False
      callInvitationsLicensed (licensed Nothing) `shouldBe` True

    it "is unlicensed when the guest limit is below 1" $ do
      callInvitationsLicensed (licensed (Just (A.Number 0))) `shouldBe` False
      callInvitationsLicensed (licensed (Just (A.Number 1))) `shouldBe` True

    it "ignores a non-integral guest limit" $ do
      callInvitationsMaxGuestsLimit (licensed (Just (A.String "five"))) `shouldBe` Nothing
      callInvitationsMaxGuestsLimit (licensed (Just (A.Number 2.5))) `shouldBe` Nothing
      callInvitationsMaxGuestsLimit (licensed (Just (A.Number 5))) `shouldBe` Just 5

  describe "read clamping" $ do
    it "returns an enabled DB row intact under a license without limit" $ do
      let row = feature FeatureStatusEnabled LockStatusUnlocked 7
          (single, allFeats) =
            runStack (licensed Nothing) def Map.empty (dbRow row) $ do
              s <- getFeatureForTeam @_ @CallInvitationsConfig teamId
              a <- getAllTeamFeaturesForTeam teamId
              pure (s, npProject @CallInvitationsConfig a)
      single `shouldBe` row
      allFeats `shouldBe` row

    it "disables an enabled DB row when the license lacks the entitlement" $ do
      let row = feature FeatureStatusEnabled LockStatusUnlocked 7
          feat = runStack fullLicense def Map.empty (dbRow row) (getFeatureForTeam @_ @CallInvitationsConfig teamId)
      feat `shouldBe` feature FeatureStatusDisabled LockStatusUnlocked 7

    it "clamps maxGuests to the license limit" $ do
      let row = feature FeatureStatusEnabled LockStatusUnlocked 7
          feat = runStack (licensed (Just (A.Number 2))) def Map.empty (dbRow row) (getFeatureForTeam @_ @CallInvitationsConfig teamId)
      feat `shouldBe` feature FeatureStatusEnabled LockStatusUnlocked 2

    it "clamps the server defaults" $ do
      let readAll lic =
            runStack lic (enabledFlags 5) Map.empty Map.empty $ do
              srv <- getFeatureForServer @_ @CallInvitationsConfig
              team <- getFeatureForTeam @_ @CallInvitationsConfig teamId
              personal <- getFeatureForTeamUser @_ @CallInvitationsConfig personalUserId Nothing
              pure (srv, team, personal)
          enabled n = feature FeatureStatusEnabled LockStatusUnlocked n
          disabled n = feature FeatureStatusDisabled LockStatusUnlocked n
      readAll (licensed Nothing) `shouldBe` (enabled 5, enabled 5, enabled 5)
      readAll (licensed (Just (A.Number 4))) `shouldBe` (enabled 4, enabled 4, enabled 4)
      readAll missingLicense `shouldBe` (disabled 5, disabled 5, disabled 5)

  describe "callInvitationsExceedsLicense" $ do
    it "flags an enabled feature without the entitlement" $ do
      callInvitationsExceedsLicense missingLicense (feature FeatureStatusEnabled LockStatusUnlocked 3) `shouldBe` True
      callInvitationsExceedsLicense missingLicense (feature FeatureStatusDisabled LockStatusLocked 3) `shouldBe` False

    it "flags maxGuests above the license limit" $ do
      let lic = licensed (Just (A.Number 3))
      callInvitationsExceedsLicense lic (feature FeatureStatusEnabled LockStatusUnlocked 3) `shouldBe` False
      callInvitationsExceedsLicense lic (feature FeatureStatusEnabled LockStatusUnlocked 4) `shouldBe` True
