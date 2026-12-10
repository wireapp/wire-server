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

module Wire.HandleVisibilitySpec where

import Data.Id (TeamId)
import Data.Id qualified as Id
import Imports
import Test.Hspec
import Wire.API.Team.Feature
import Wire.HandleVisibility

spec :: Spec
spec = do
  describe "crossTeamHandleBlocked"
    $
    -- the full blocking matrix; see docs/src/understand/searchability.md
    forM_
      [ -- intra-team is never blocked
        (Just tidA, Just tidA, False, False, False),
        (Just tidA, Just tidA, True, True, False),
        -- cross-team: neither blocks
        (Just tidA, Just tidB, False, False, False),
        -- cross-team: searcher blocks (outbound)
        (Just tidA, Just tidB, True, False, True),
        -- cross-team: owner blocks (inbound)
        (Just tidA, Just tidB, False, True, True),
        -- cross-team: both block
        (Just tidA, Just tidB, True, True, True),
        -- a teamless searcher never blocks, but is restricted by the owner
        (Nothing, Just tidB, False, True, True),
        (Nothing, Just tidB, False, False, False),
        -- a teamless owner is blocked by the searcher's side
        (Just tidA, Nothing, True, False, True),
        (Just tidA, Nothing, False, False, False),
        -- teamless <-> teamless is never blocked
        (Nothing, Nothing, True, True, False)
      ]
    $ \(searcher, owner, searcherBlocks, ownerBlocks, blocked) ->
      it (show searcher <> " -> " <> show owner) $
        crossTeamHandleBlocked searcher owner searcherBlocks ownerBlocks
          `shouldBe` blocked

  describe "inboundBlocksHandles / effectiveInboundVisibility"
    $ forM_
      [ -- disabled: historic behaviour, handles resolve
        (FeatureStatusDisabled, InboundVisibilityNone, False),
        (FeatureStatusDisabled, InboundVisibilityHandleOnly, False),
        (FeatureStatusDisabled, InboundVisibilityHandleAndName, False),
        -- enabled: only visibility = none blocks
        (FeatureStatusEnabled, InboundVisibilityNone, True),
        (FeatureStatusEnabled, InboundVisibilityHandleOnly, False),
        (FeatureStatusEnabled, InboundVisibilityHandleAndName, False)
      ]
    $ \(status, vis, blocks) ->
      it (show status <> " + " <> show vis) $ do
        let feat =
              LockableFeature
                { status = status,
                  lockStatus = LockStatusUnlocked,
                  config = SearchVisibilityInboundConfig vis
                }
        inboundBlocksHandles feat `shouldBe` blocks
        blocks `shouldBe` (effectiveInboundVisibility feat == InboundVisibilityNone)

tidA :: TeamId
tidA = either error id . Id.parseIdFromText $ "17c59b18-57d6-11ea-9220-8bbf5eee961a"

tidB :: TeamId
tidB = either error id . Id.parseIdFromText $ "27c59b18-57d6-11ea-9220-8bbf5eee961a"
