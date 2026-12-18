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

-- | Shared helpers for blocking cross-team handle resolution, derived from the
-- effective inbound visibility ('searchVisibilityInbound'; see
-- 'effectiveInboundVisibility').  A team blocks handle resolution iff its
-- effective visibility is 'InboundVisibilityNone'.
module Wire.HandleVisibility
  ( teamBlocksHandles,
    crossTeamHandleBlocked,
    filterHandleResolvable,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Id (TeamId)
import Data.Map qualified as Map
import Imports
import Polysemy
import Wire.API.Team.Feature (SearchVisibilityInboundConfig, inboundBlocksHandles)
import Wire.GalleyAPIAccess (GalleyAPIAccess, getFeatureConfigForTeamOrDefault)

-- | Does this team block cross-team handle resolution (searchVisibilityInbound
-- enabled with visibility = none)?  Users without a team have no feature and
-- never block.  A galley 404 for the feature is treated as disabled (fail-safe
-- open, see 'getFeatureConfigForTeamOrDefault').
teamBlocksHandles :: (Member GalleyAPIAccess r) => Maybe TeamId -> Sem r Bool
teamBlocksHandles =
  maybe
    (pure False)
    (fmap inboundBlocksHandles . getFeatureConfigForTeamOrDefault @_ @SearchVisibilityInboundConfig)

-- | Pure decision.  Intra-team (including teamless <-> teamless) is never
-- blocked.  A teamless searcher does not block, but IS blocked by the owner's
-- team.
crossTeamHandleBlocked ::
  -- | searcher team
  Maybe TeamId ->
  -- | owner team
  Maybe TeamId ->
  -- | searcher team blocks
  Bool ->
  -- | owner team blocks
  Bool ->
  Bool
crossTeamHandleBlocked searcherTeam ownerTeam searcherBlocks ownerBlocks =
  searcherTeam /= ownerTeam && (searcherBlocks || ownerBlocks)

-- | Drop the handle lookup results that the searcher may not resolve (see
-- 'crossTeamHandleBlocked').  The feature is fetched at most once per distinct
-- team, and not at all if every result is in the searcher's own team.
filterHandleResolvable ::
  (Member GalleyAPIAccess r) =>
  -- | searcher team
  Maybe TeamId ->
  -- | team of a result
  (a -> Maybe TeamId) ->
  [a] ->
  Sem r [a]
filterHandleResolvable searcherTeam teamOf results
  | all ((== searcherTeam) . teamOf) results = pure results
  | otherwise = do
      searcherBlocks <- teamBlocksHandles searcherTeam
      let ownerTeams = nubOrd [t | Just t <- teamOf <$> results, Just t /= searcherTeam]
      ownerBlocks <- Map.fromList <$> for ownerTeams (\t -> (t,) <$> teamBlocksHandles (Just t))
      let blocked x =
            let ownerTeam = teamOf x
                ownerTeamBlocks = maybe False (\t -> Map.findWithDefault False t ownerBlocks) ownerTeam
             in crossTeamHandleBlocked searcherTeam ownerTeam searcherBlocks ownerTeamBlocks
      pure $ filter (not . blocked) results
