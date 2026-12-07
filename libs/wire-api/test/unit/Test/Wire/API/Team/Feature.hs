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

module Test.Wire.API.Team.Feature where

import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KM
import Data.Default (def)
import Imports
import Test.Tasty
import Test.Tasty.QuickCheck (counterexample, testProperty, (===))
import Wire.API.Routes.Version
import Wire.API.Routes.Versioned
import Wire.API.Team.Feature

tests :: TestTree
tests =
  testGroup
    "AllTeamFeatures versioned JSON"
    [ testProperty "chatBubbles omitted from v20" $ \(fs :: AllTeamFeatures) ->
        not (hasKey "chatBubbles" (Versioned @'V20 fs)),
      testProperty "chatBubbles present in unversioned encoding" $ \(fs :: AllTeamFeatures) ->
        hasKey "chatBubbles" fs,
      testProperty "meetingsPremium omitted from v20" $ \(fs :: AllTeamFeatures) ->
        not (hasKey "meetingsPremium" (Versioned @'V20 fs)),
      testProperty "meetingsPremium present in unversioned encoding" $ \(fs :: AllTeamFeatures) ->
        hasKey "meetingsPremium" fs,
      testProperty "v19 encoding equals unversioned encoding" $ \(fs :: AllTeamFeatures) ->
        A.toJSON (Versioned @'V19 fs) === A.toJSON fs,
      testProperty "v20 roundtrip resets features deprecated since v20 to default" $ \(fs :: AllTeamFeatures) ->
        let expected = npUpdate @MeetingsPremiumConfig def (npUpdate @ChatBubblesConfig def fs)
            actual = unVersioned <$> A.fromJSON @(Versioned 'V20 AllTeamFeatures) (A.toJSON (Versioned @'V20 fs))
         in counterexample (show (A.toJSON (Versioned @'V20 fs))) $ actual === A.Success expected
    ]

hasKey :: (A.ToJSON a) => A.Key -> a -> Bool
hasKey k a = case A.toJSON a of
  A.Object o -> KM.member k o
  v -> error ("expected JSON object, got: " <> show v)
