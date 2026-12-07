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

module Test.Wire.API.Team.Feature (tests) where

import Data.Aeson
import Data.Aeson.Types (Pair, parseEither)
import Data.Default
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Wire.API.Team.Feature
import Wire.API.Team.FeatureFlags

tests :: TestTree
tests = testGroup "Wire.API.Team.Feature" [featureDefaultsTests]

featureDefaultsTests :: TestTree
featureDefaultsTests =
  testGroup
    "feature defaults (config file format)"
    [ testCase "searchVisibility: legacy string under the legacy key" $ do
        flags <- parseFeatureFlagsIO ["teamSearchVisibility" .= String "enabled-by-default"]
        assertFeature flags enabledUnlocked
        flags' <- parseFeatureFlagsIO ["teamSearchVisibility" .= String "disabled-by-default"]
        assertFeature flags' disabledUnlocked,
      testCase "searchVisibility: legacy string under the canonical key" $ do
        flags <- parseFeatureFlagsIO ["searchVisibility" .= String "enabled-by-default"]
        assertFeature flags enabledUnlocked
        flags' <- parseFeatureFlagsIO ["searchVisibility" .= String "disabled-by-default"]
        assertFeature flags' disabledUnlocked,
      testCase "searchVisibility: object with lockStatus" $ do
        flags <- parseFeatureFlagsIO ["searchVisibility" .= defaultsObject "enabled" (Just "locked")]
        assertFeature flags (locked enabledUnlocked)
        flags' <- parseFeatureFlagsIO ["searchVisibility" .= defaultsObject "disabled" (Just "locked")]
        assertFeature flags' (locked disabledUnlocked),
      testCase "searchVisibility: object without lockStatus defaults to unlocked" $ do
        flags <- parseFeatureFlagsIO ["searchVisibility" .= defaultsObject "enabled" Nothing]
        assertFeature flags enabledUnlocked,
      testCase "searchVisibility: canonical key wins over the legacy key" $ do
        flags <-
          parseFeatureFlagsIO
            [ "searchVisibility" .= defaultsObject "enabled" (Just "locked"),
              "teamSearchVisibility" .= String "disabled-by-default"
            ]
        assertFeature flags (locked enabledUnlocked),
      testCase "searchVisibility: missing keys yield the default" $ do
        flags <- parseFeatureFlagsIO []
        assertFeature flags enabledUnlocked,
      testCase "searchVisibility: invalid values are rejected" $ do
        assertParseError ["teamSearchVisibility" .= String "bogus"]
        assertParseError ["searchVisibility" .= String "bogus"]
        assertParseError ["searchVisibility" .= defaultsObject "bogus" Nothing],
      testCase "searchVisibility: unlocked defaults emit the legacy string" $ do
        toJSON (SearchVisibilityAvailableDefaults enabledUnlocked) @?= String "enabled-by-default"
        toJSON (SearchVisibilityAvailableDefaults disabledUnlocked) @?= String "disabled-by-default"
        toJSON (def :: FeatureDefaults SearchVisibilityAvailableConfig) @?= String "enabled-by-default",
      testCase "searchVisibility: locked defaults emit the object format" $ do
        let lockedJson = toJSON (SearchVisibilityAvailableDefaults (locked enabledUnlocked))
        case lockedJson of
          Object _ -> pure ()
          _ -> assertFailure "locked defaults should be encoded as an object"
        assertRoundTrip (SearchVisibilityAvailableDefaults (locked enabledUnlocked)),
      testCase "searchVisibility: legacy strings round-trip" $ do
        assertRoundTrip (SearchVisibilityAvailableDefaults enabledUnlocked)
        assertRoundTrip (SearchVisibilityAvailableDefaults disabledUnlocked),
      testCase "searchVisibilityInbound: historic format without lockStatus" $ do
        flags <- parseFeatureFlagsIO ["searchVisibilityInbound" .= defaultsObject "enabled" Nothing]
        assertInbound flags (setLockableFeatureStatus def FeatureStatusEnabled),
      testCase "searchVisibilityInbound: object with lockStatus" $ do
        flags <- parseFeatureFlagsIO ["searchVisibilityInbound" .= defaultsObject "enabled" (Just "locked")]
        assertInbound flags (locked (setLockableFeatureStatus def FeatureStatusEnabled)),
      testCase "searchVisibilityInbound: missing key yields the default" $ do
        flags <- parseFeatureFlagsIO []
        assertInbound flags def,
      testCase "searchVisibilityInbound: invalid values are rejected" $ do
        assertParseError ["searchVisibilityInbound" .= defaultsObject "bogus" Nothing]
        assertParseError ["searchVisibilityInbound" .= String "enabled-by-default"],
      testCase "searchVisibilityInbound: defaults round-trip through JSON" $
        assertRoundTripInbound (SearchVisibilityInboundDefaults def)
    ]

enabledUnlocked :: LockableFeature SearchVisibilityAvailableConfig
enabledUnlocked = defUnlockedFeature

disabledUnlocked :: LockableFeature SearchVisibilityAvailableConfig
disabledUnlocked = setLockableFeatureStatus defUnlockedFeature FeatureStatusDisabled

locked :: LockableFeature cfg -> LockableFeature cfg
locked = (`setLockableFeatureLockStatus` LockStatusLocked)

-- | 'FeatureFlags' always needs the required 'legalhold' and 'sso' keys.
parseFeatureFlags' :: [Pair] -> Either String FeatureFlags
parseFeatureFlags' extra =
  parseEither parseJSON . object $
    [ "legalhold" .= String "disabled-by-default",
      "sso" .= String "disabled-by-default"
    ]
      <> extra

-- | An object-format defaults value: @{"defaults": {"status": ...,
-- "lockStatus": ...}}@; a missing 'lockStatus' omits the key.
defaultsObject :: String -> Maybe String -> Value
defaultsObject status lockStatus =
  object
    [ "defaults"
        .= object
          ( ["status" .= String (fromString status)]
              <> ["lockStatus" .= String (fromString lock) | Just lock <- [lockStatus]]
          )
    ]

assertFeature :: FeatureFlags -> LockableFeature SearchVisibilityAvailableConfig -> Assertion
assertFeature flags expected =
  assertEqual "searchVisibility defaults" expected (featureDefaults @SearchVisibilityAvailableConfig flags)

assertInbound :: FeatureFlags -> LockableFeature SearchVisibilityInboundConfig -> Assertion
assertInbound flags expected =
  assertEqual "searchVisibilityInbound defaults" expected (featureDefaults @SearchVisibilityInboundConfig flags)

parseFeatureFlagsIO :: [Pair] -> IO FeatureFlags
parseFeatureFlagsIO extra = case parseFeatureFlags' extra of
  Left err -> assertFailure err
  Right v -> pure v

assertParseError :: [Pair] -> Assertion
assertParseError extra = case parseFeatureFlags' extra of
  Left _ -> pure ()
  Right v -> assertFailure $ "expected parse error, got: " <> show v

assertRoundTrip :: FeatureDefaults SearchVisibilityAvailableConfig -> Assertion
assertRoundTrip expected = case fromJSON (toJSON expected) of
  Error err -> assertFailure err
  Success actual -> assertEqual "roundtrip" expected actual

assertRoundTripInbound :: FeatureDefaults SearchVisibilityInboundConfig -> Assertion
assertRoundTripInbound expected = case fromJSON (toJSON expected) of
  Error err -> assertFailure err
  Success actual -> assertEqual "roundtrip" expected actual
