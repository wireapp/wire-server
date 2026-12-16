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

module Wire.MockInterpreters.TeamFeatureStore where

import Data.Constraint (Dict (..))
import Data.Id (TeamId)
import Data.Map.Strict qualified as Map
import Data.SOP (K (..), Proxy (..), hcpure)
import Imports
import Polysemy
import Polysemy.State
import Wire.API.Team.Feature
import Wire.API.Team.Feature.TH (featureSingIsFeature)
import Wire.TeamFeatureStore

-- | Rows keyed by team and feature name; reads only.
inMemoryTeamFeatureStoreInterpreter ::
  (Member (State (Map (TeamId, Text) DbFeaturePatch)) r) =>
  InterpreterFor TeamFeatureStore r
inMemoryTeamFeatureStoreInterpreter = interpret $ \case
  GetDbFeature sing tid -> case featureSingIsFeature sing of
    Dict -> gets (Map.lookup (tid, featureNameOf sing))
  GetAllDbFeatures tid ->
    gets $ \st -> hcpure (Proxy @IsFeatureConfig) (lookupFeature tid st)
  _ -> error "TeamFeatureStore: not implemented in mock"
  where
    featureNameOf :: forall cfg. (IsFeatureConfig cfg) => FeatureSingleton cfg -> Text
    featureNameOf _ = featureName @cfg

    lookupFeature ::
      forall cfg.
      (IsFeatureConfig cfg) =>
      TeamId ->
      Map (TeamId, Text) DbFeaturePatch ->
      K (Maybe DbFeaturePatch) cfg
    lookupFeature t st = K $ Map.lookup (t, featureName @cfg) st
