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

module Wire.ProposalStore.PostgresSpec (spec) where

import Data.Map qualified as Map
import Imports
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Wire.ProposalStore.Postgres (lastPerKey)

-- | Rows left after upserting each (key, value) pair in list order, the
-- semantics of storing proposals one by one.
upsertAll :: [(Int8, Int)] -> Map Int8 Int
upsertAll = foldl' (\m (k, v) -> Map.insert k v m) mempty

spec :: Spec
spec = describe "Wire.ProposalStore.Postgres.lastPerKey" $ do
  -- 'Int8' keys keep duplicates frequent in generated lists.
  prop "keeps one element per key" $ \(xs :: [(Int8, Int)]) ->
    let keys = map fst (lastPerKey fst xs)
     in keys === nub keys .&&. sort keys === sort (nub (map fst xs))
  prop "leaves the same rows as upserting one element at a time" $ \(xs :: [(Int8, Int)]) ->
    Map.fromList (lastPerKey fst xs) === upsertAll xs
  it "keeps the last of duplicate refs" $
    lastPerKey fst [(1 :: Int8, "first" :: String), (2, "other"), (1, "last")]
      `shouldBe` [(1, "last"), (2, "other")]
