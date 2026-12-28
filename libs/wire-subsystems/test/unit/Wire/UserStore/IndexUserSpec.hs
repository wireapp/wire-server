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

module Wire.UserStore.IndexUserSpec (spec) where

import Data.Text qualified as Text
import Imports
import Test.Hspec
import Wire.UserStore.IndexUser

spec :: Spec
spec = describe "normalized" $ do
  it "transliterates to lower case ASCII" $ do
    normalized "\x0427\x0435\x0431 \x304B\x309E" `shouldBe` "ceb kaga"

  -- ICU's kana rules split the surrogate pair that precedes an iteration mark.
  for_ ['\x309D', '\x309E', '\x30FD', '\x30FE'] $ \mark ->
    it ("handles an emoji followed by the iteration mark " <> show mark) $ do
      normalized ("\x1F600" <> Text.singleton mark <> "Abc") `shouldBe` "\x1F600\xFFFD\&abc"
