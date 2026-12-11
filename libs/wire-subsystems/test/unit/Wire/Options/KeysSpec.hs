-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it
-- under the terms of the GNU Affero General Public License as published by the
-- Free Software Foundation, either version 3 of the License, or (at your
-- option) any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it
-- under the terms of the GNU Affero General Public License as published by the
-- Free Software Foundation, either version 3 of the License, or (at your
-- option) any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.Options.KeysSpec (spec) where

import Crypto.PubKey.MLDSA qualified as MLDSA
import Data.ASN1.BinaryEncoding (DER (..))
import Data.ASN1.Encoding (decodeASN1', encodeASN1')
import Data.ASN1.Types
import Data.Bifunctor (first)
import Data.ByteArray qualified as BA
import Data.ByteString.Lazy qualified as LBS
import Data.PEM
import Data.Proxy
import Imports
import System.FilePath ((</>))
import Test.Hspec
import Wire.API.MLS.MLDSA qualified as WireMLDSA
import Wire.API.MLS.Serialisation
import Wire.EmailSubsystem.TemplateFixtures (testDataRoot)
import Wire.Options.Keys

spec :: Spec
spec = describe "Wire.Options.Keys.decodeMLDSAKeyPair" $ do
  it "decodes the seed, expanded and combined formats to the same key pair" $ do
    pairs <- traverse (fmap (decodeMLDSAKeyPair @MLDSA.MLDSA44) . readFixture) formats
    case sequence pairs of
      Left err -> expectationFailure err
      Right keyPairs -> do
        map snd keyPairs `shouldSatisfy` allEqual
        map fst keyPairs `shouldSatisfy` allEqual

  it "produces a key pair that signs verifiable messages" $ do
    result <- decodeMLDSAKeyPair @MLDSA.MLDSA44 <$> readFixture "seed-only"
    case result of
      Left err -> expectationFailure err
      Right (priv, pub) -> do
        let message = RawMLS "MLS 1.0 removal key test" ()
        sig <- WireMLDSA.sign priv message.raw
        WireMLDSA.verifySignature (Proxy @MLDSA.MLDSA44) (BA.convert pub) message sig
          `shouldBe` True

  it "rejects a key of another parameter set" $ do
    bytes <- LBS.readFile (fixtureDir </> "mldsa65-seed-only.pem")
    decodeMLDSAKeyPair @MLDSA.MLDSA44 bytes `shouldSatisfy` isLeft

  it "rejects a combined key whose seed does not match the expanded key" $ do
    combined <- readFixture "seed-priv"
    otherSeed <- LBS.readFile (fixtureDir </> "mldsa65-seed-only.pem")
    case replaceSeed combined otherSeed of
      Left err -> expectationFailure err
      Right tampered -> decodeMLDSAKeyPair @MLDSA.MLDSA44 tampered `shouldSatisfy` isLeft
  where
    formats = ["seed-only", "priv-only", "seed-priv"]
    allEqual xs = and (zipWith (==) xs (drop 1 xs))

fixtureDir :: FilePath
fixtureDir = testDataRoot </> "test/resources/mls"

readFixture :: String -> IO LByteString
readFixture format = LBS.readFile (fixtureDir </> ("mldsa44-" <> format <> ".pem"))

-- | Replace the seed of a combined (seed and expanded key) PKCS#8 key with the
-- seed of a seed-only key, keeping the original expanded key.
replaceSeed :: LByteString -> LByteString -> Either String LByteString
replaceSeed combined seedOnly = do
  (outer, inner) <- privateKeyInfo combined
  (_, seedInner) <- privateKeyInfo seedOnly
  seed <- case seedInner of
    [Other Context 0 s] -> pure s
    _ -> Left "expected a seed-only key"
  inner' <- case inner of
    [Start Sequence, OctetString _, OctetString expanded, End Sequence] ->
      pure [Start Sequence, OctetString seed, OctetString expanded, End Sequence]
    _ -> Left "expected a combined key"
  let outer' = map (\case OctetString _ -> OctetString (encodeASN1' DER inner'); x -> x) outer
  pure . LBS.fromStrict . pemWriteBS $ PEM "PRIVATE KEY" [] (encodeASN1' DER outer')
  where
    privateKeyInfo bytes = do
      pem <- pemParseLBS bytes >>= \case [p] -> pure p; _ -> Left "expected one PEM"
      outer <- first show (decodeASN1' DER (pemContent pem))
      innerBytes <- case [b | OctetString b <- outer] of
        [b] -> pure b
        _ -> Left "expected one OCTET STRING"
      inner <- first show (decodeASN1' DER innerBytes)
      pure (outer, inner)
