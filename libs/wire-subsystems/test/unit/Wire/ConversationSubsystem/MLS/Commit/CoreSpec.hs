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

module Wire.ConversationSubsystem.MLS.Commit.CoreSpec (spec) where

import Data.ByteString qualified as BS
import Imports
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Test.QuickCheck.Instances ()
import Wire.API.Federation.Version
import Wire.ConversationSubsystem.MLS.Commit.Core

-- | Properties of the signature key policy and check for leaf nodes of added
-- clients.
spec :: Spec
spec = do
  describe "signatureKeyMismatch" $ do
    prop "accepts the registered key under any policy" $
      \(key :: BS.ByteString) ->
        forAll policies $ \policy ->
          not (signatureKeyMismatch policy key (Just key))
    prop "rejects a key different from the registered one under any policy" $
      \(leafKey :: BS.ByteString) registeredKey ->
        leafKey /= registeredKey ==>
          forAll policies $ \policy ->
            signatureKeyMismatch policy leafKey (Just registeredKey)
    prop "enforces policy for missing registered key" $
      \(leafKey :: BS.ByteString) ->
        forAll policies $ \policy ->
          signatureKeyMismatch policy leafKey Nothing
            === (policy == SignatureKeyRequired)
  describe "policyForVersion" $ do
    it "requires keys from federation V3 on" $
      for_ [minBound .. maxBound] $ \v ->
        policyForVersion (Just v)
          `shouldBe` if v >= V3 then SignatureKeyRequired else SignatureKeyOptional
    it "requires keys for unversioned requests" $
      policyForVersion Nothing `shouldBe` SignatureKeyRequired
  where
    policies = elements [minBound .. maxBound]
