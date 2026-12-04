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

import Data.Aeson qualified as A
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy qualified as LBS
import Data.Default
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Wire.API.Team.Feature

tests :: TestTree
tests =
  testGroup
    "Team.Feature"
    [ testGroup
        "searchVisibilityInbound"
        [ testCase "no config in JSON yields the default visibility" $
            assertParseVisibility
              (featureJSON Nothing)
              InboundVisibilityHandleAndName,
          testCase "empty config yields the default visibility" $
            assertParseVisibility
              (featureJSON (Just (A.object [])))
              InboundVisibilityHandleAndName,
          testCase "config with visibility none parses" $
            assertParseVisibility
              (featureJSON (Just (A.object ["visibility" A..= A.String "none"])))
              InboundVisibilityNone,
          testCase "config with unknown visibility fails to parse" $
            assertParseError
              (featureJSON (Just (A.object ["visibility" A..= A.String "foo"]))),
          testCase "JSON roundtrip of all visibility values" $
            forM_ [InboundVisibilityNone, InboundVisibilityHandleOnly, InboundVisibilityHandleAndName] $ \vis ->
              assertParseVisibility
                (A.encode (mkFeature FeatureStatusEnabled vis))
                vis,
          testCase "db config {} yields the default visibility" $
            assertDbConfig (Just (A.object [])) InboundVisibilityHandleAndName,
          testCase "missing db config yields the default visibility" $
            assertDbConfig Nothing InboundVisibilityHandleAndName,
          testCase "db config with visibility none parses" $
            assertDbConfig (Just (A.object ["visibility" A..= A.String "none"])) InboundVisibilityNone,
          testCase "effectiveInboundVisibility: disabled ignores the config" $ do
            let feat = mkFeature FeatureStatusDisabled InboundVisibilityNone
            effectiveInboundVisibility feat @?= InboundVisibilityHandleOnly,
          testCase "effectiveInboundVisibility / allTeams / blocksHandles table"
            $ forM_
              [ (FeatureStatusDisabled, InboundVisibilityNone, InboundVisibilityHandleOnly, False, False),
                (FeatureStatusDisabled, InboundVisibilityHandleAndName, InboundVisibilityHandleOnly, False, False),
                (FeatureStatusEnabled, InboundVisibilityHandleAndName, InboundVisibilityHandleAndName, True, False),
                (FeatureStatusEnabled, InboundVisibilityHandleOnly, InboundVisibilityHandleOnly, False, False),
                (FeatureStatusEnabled, InboundVisibilityNone, InboundVisibilityNone, False, True)
              ]
            $ \(status, vis, eff, allTeams, blocks) -> do
              let feat = mkFeature status vis
              effectiveInboundVisibility feat @?= eff
              inboundSearchableByAllTeams feat @?= allTeams
              inboundBlocksHandles feat @?= blocks
        ]
    ]

mkFeature :: FeatureStatus -> InboundVisibility -> LockableFeature SearchVisibilityInboundConfig
mkFeature status vis =
  LockableFeature
    { status = status,
      lockStatus = LockStatusUnlocked,
      config = SearchVisibilityInboundConfig vis
    }

-- | The JSON representation of a 'LockableFeature' as galley would return it;
-- the optional @config@ object is only included when given.
featureJSON :: Maybe A.Value -> LBS.ByteString
featureJSON mconfig =
  A.encode . A.object $
    [ "status" A..= A.String "enabled",
      "lockStatus" A..= A.String "unlocked",
      "ttl" A..= A.String "unlimited"
    ]
      <> maybe [] (\config -> ["config" A..= config]) mconfig

assertParseVisibility :: LBS.ByteString -> InboundVisibility -> Assertion
assertParseVisibility input expected = do
  feat <-
    either
      assertFailure
      pure
      (A.eitherDecode' input :: Either String (LockableFeature SearchVisibilityInboundConfig))
  feat.config.visibility @?= expected

assertParseError :: LBS.ByteString -> Assertion
assertParseError input =
  either
    (const (pure ()))
    (\(_ :: LockableFeature SearchVisibilityInboundConfig) -> assertFailure "expected a parse error")
    (A.eitherDecode' input)

assertDbConfig :: Maybe A.Value -> InboundVisibility -> Assertion
assertDbConfig mconfig expected = do
  dbFeature <-
    either assertFailure pure . parseEither (const (parseDbFeature @SearchVisibilityInboundConfig patch)) $
      A.Null
  let feat = applyDbFeature dbFeature def
  feat.config.visibility @?= expected
  where
    patch =
      LockableFeaturePatch
        Nothing
        Nothing
        (DbConfig <$> mconfig)
