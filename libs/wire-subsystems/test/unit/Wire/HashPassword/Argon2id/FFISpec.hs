{-# LANGUAGE RecordWildCards #-}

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

module Wire.HashPassword.Argon2id.FFISpec (spec) where

import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (evaluate)
import Crypto.Error
import Crypto.KDF.Argon2 qualified as Argon2
import Data.ByteString qualified as BS
import Imports
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck hiding (variant)
import Wire.HashPassword.Argon2id.FFI qualified as FFI

spec :: Spec
spec = describe "HashPassword.Argon2id.FFI" $ do
  prop "computes the same result as crypton" $
    forAll genOptions $ \opts ->
      forAll (BS.pack <$> arbitrary) $ \password ->
        forAll (BS.pack <$> (chooseInt (0, 32) >>= vector)) $ \salt ->
          forAll (chooseInt (0, 64)) $ \outLen ->
            toEither (FFI.hash opts password salt outLen)
              === toEither (Argon2.hash opts password salt outLen)

  it "computes more concurrent hashes than there are capabilities" $ do
    let opts = Argon2.Options {iterations = 1, memory = 1024, parallelism = 1, variant = Argon2.Argon2id, version = Argon2.Version13}
        passwords = BS.singleton <$> [0 .. 199]
        salt = BS.replicate 16 0
    hashes <- mapConcurrently (\password -> evaluate . toEither $ FFI.hash opts password salt 16) passwords
    hashes `shouldBe` [toEither (Argon2.hash opts password salt 16) | password <- passwords]

toEither :: CryptoFailable ByteString -> Either CryptoError ByteString
toEither = eitherCryptoError

genOptions :: Gen Argon2.Options
genOptions = do
  iterations <- fromIntegral <$> chooseInt (0, 3)
  parallelism <- fromIntegral <$> chooseInt (0, 4)
  memory <- fromIntegral <$> chooseInt (0, 128)
  variant <- elements [Argon2.Argon2d, Argon2.Argon2i, Argon2.Argon2id]
  version <- elements [Argon2.Version10, Argon2.Version13]
  pure Argon2.Options {..}
