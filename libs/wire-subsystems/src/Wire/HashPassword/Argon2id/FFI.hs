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

module Wire.HashPassword.Argon2id.FFI (hash) where

import Control.Concurrent.QSem
import Control.Exception (bracket_)
import Crypto.Error
import Crypto.KDF.Argon2 qualified as Argon2
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BS (createUptoN')
import Data.ByteString.Unsafe qualified as BS
import Foreign.C.Types
import Foreign.Ptr
import GHC.Conc (getNumCapabilities)
import Imports
import System.IO.Unsafe (unsafePerformIO)

-- | Like 'Argon2.hash', which uses an @unsafe@ foreign import and thereby stops
-- every other Haskell thread of its capability (and garbage collection) until
-- the hash is computed. With one capability, that freezes the whole service.
hash :: Argon2.Options -> ByteString -> ByteString -> Int -> CryptoFailable ByteString
hash opts password salt outLen
  | BS.length salt < 8 = CryptoFailed CryptoError_SaltTooSmall
  | outLen < 4 = CryptoFailed CryptoError_OutputLengthTooSmall
  | outLen > 0x7fffffff = CryptoFailed CryptoError_OutputLengthTooBig
  | otherwise = unsafePerformIO . bracket_ (waitQSem hashSlots) (signalQSem hashSlots) $ do
      (out, res) <-
        BS.createUptoN' outLen $ \outPtr ->
          BS.unsafeUseAsCStringLen password $ \(passwordPtr, passwordLen) ->
            BS.unsafeUseAsCStringLen salt $ \(saltPtr, saltLen) ->
              (outLen,)
                <$> argon2Hash
                  opts.iterations
                  opts.memory
                  opts.parallelism
                  passwordPtr
                  (fromIntegral passwordLen)
                  saltPtr
                  (fromIntegral saltLen)
                  outPtr
                  (fromIntegral outLen)
                  (variantToC opts.variant)
                  (versionToC opts.version)
      pure $ if res == 0 then CryptoPassed out else CryptoFailed CryptoError_ParameterInvalid

-- | A @safe@ call gives up its capability, so without this limit any number of
-- hashes could run at once, each allocating 'Argon2.memory'.
{-# NOINLINE hashSlots #-}
hashSlots :: QSem
hashSlots = unsafePerformIO $ newQSem =<< getNumCapabilities

variantToC :: Argon2.Variant -> CInt
variantToC = \case
  Argon2.Argon2d -> 0
  Argon2.Argon2i -> 1
  Argon2.Argon2id -> 2

versionToC :: Argon2.Version -> CInt
versionToC = \case
  Argon2.Version10 -> 0x10
  Argon2.Version13 -> 0x13

foreign import ccall safe "crypton_argon2_hash"
  argon2Hash ::
    Word32 ->
    Word32 ->
    Word32 ->
    Ptr CChar ->
    CSize ->
    Ptr CChar ->
    CSize ->
    Ptr Word8 ->
    CSize ->
    CInt ->
    CInt ->
    IO CInt
