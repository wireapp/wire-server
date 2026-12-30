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

module Main (main) where

import Data.Set qualified as Set
import Data.Text qualified as Text
import Imports
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Util.Test.SQS (markSeen)

main :: IO ()
main = hspec . describe "Util.Test.SQS" . describe "markSeen" $ do
  prop "accepts each message ID exactly once, in order of first delivery" $ \(deliveries :: [Word8]) ->
    let ids = Text.pack . show <$> deliveries
     in newDeliveries (Just <$> ids) `shouldBe` (Just <$> nub ids)

  it "always accepts messages without an ID" $
    newDeliveries [Nothing, Just "a", Nothing, Just "a"] `shouldBe` [Nothing, Just "a", Nothing]

newDeliveries :: [Maybe Text] -> [Maybe Text]
newDeliveries = catMaybes . snd . mapAccumL step Set.empty
  where
    step seen messageId = case markSeen messageId seen of
      (seen', isNew) -> (seen', messageId <$ guard isNew)
