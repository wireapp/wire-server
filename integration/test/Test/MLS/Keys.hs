-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Test.MLS.Keys where

import API.Galley
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.URL as B64U
import qualified Data.ByteString.Char8 as B8
import SetupHelpers
import Testlib.Prelude

testRawPublicKeys :: (HasCallStack) => App ()
testRawPublicKeys = do
  u <- randomUserId OwnDomain
  keys <- getMLSPublicKeys u >>= getJSON 200

  do
    pubkeyS <- keys %. "removal.ed25519" & asString
    pubkey <- assertOne . toList . B64.decode $ B8.pack pubkeyS
    B8.length pubkey `shouldMatchInt` 32

  do
    pubkeyS <- keys %. "removal.ecdsa_secp256r1_sha256" & asString
    pubkey <- assertOne . toList . B64.decode $ B8.pack pubkeyS
    B8.length pubkey `shouldMatchInt` 65

  do
    pubkeyS <- keys %. "removal.ecdsa_secp384r1_sha384" & asString
    pubkey <- assertOne . toList . B64.decode $ B8.pack pubkeyS
    B8.length pubkey `shouldMatchInt` 97

  do
    pubkeyS <- keys %. "removal.ecdsa_secp521r1_sha512" & asString
    pubkey <- assertOne . toList . B64.decode $ B8.pack pubkeyS
    B8.length pubkey `shouldMatchInt` 133

  -- FIPS 204 public key sizes
  for_ [("mldsa44", 1312), ("mldsa65", 1952), ("mldsa87", 2592)] $ \(scheme, size) -> do
    pubkeyS <- keys %. ("removal." <> scheme) & asString
    pubkey <- assertOne . toList . B64.decode $ B8.pack pubkeyS
    B8.length pubkey `shouldMatchInt` size

testJWKPublicKeys :: (HasCallStack) => App ()
testJWKPublicKeys = do
  u <- randomUserId OwnDomain
  keys <- getMLSPublicKeysJWK u >>= getJSON 200

  do
    keys %. "removal.ed25519.crv" `shouldMatch` "Ed25519"
    keys %. "removal.ed25519.kty" `shouldMatch` "OKP"
    pubkeyS <- asString $ keys %. "removal.ed25519.x"
    pubkey <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyS
    B8.length pubkey `shouldMatchInt` 32

  do
    keys %. "removal.ecdsa_secp256r1_sha256.crv" `shouldMatch` "P-256"
    keys %. "removal.ecdsa_secp256r1_sha256.kty" `shouldMatch` "EC"
    pubkeyXS <- asString $ keys %. "removal.ecdsa_secp256r1_sha256.x"
    pubkeyX <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyXS
    B8.length pubkeyX `shouldMatchInt` 32
    pubkeyYS <- asString $ keys %. "removal.ecdsa_secp256r1_sha256.y"
    pubkeyY <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyYS
    B8.length pubkeyY `shouldMatchInt` 32

  do
    keys %. "removal.ecdsa_secp384r1_sha384.crv" `shouldMatch` "P-384"
    keys %. "removal.ecdsa_secp384r1_sha384.kty" `shouldMatch` "EC"
    pubkeyXS <- asString $ keys %. "removal.ecdsa_secp384r1_sha384.x"
    pubkeyX <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyXS
    B8.length pubkeyX `shouldMatchInt` 48
    pubkeyYS <- asString $ keys %. "removal.ecdsa_secp384r1_sha384.y"
    pubkeyY <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyYS
    B8.length pubkeyY `shouldMatchInt` 48

  do
    keys %. "removal.ecdsa_secp521r1_sha512.crv" `shouldMatch` "P-521"
    keys %. "removal.ecdsa_secp521r1_sha512.kty" `shouldMatch` "EC"
    pubkeyXS <- asString $ keys %. "removal.ecdsa_secp521r1_sha512.x"
    pubkeyX <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyXS
    B8.length pubkeyX `shouldMatchInt` 66
    pubkeyYS <- asString $ keys %. "removal.ecdsa_secp521r1_sha512.y"
    pubkeyY <- assertOne . toList . B64U.decodeUnpadded $ B8.pack pubkeyYS
    B8.length pubkeyY `shouldMatchInt` 66

  -- ML-DSA keys have no JWK representation yet
  for_ ["mldsa44", "mldsa65", "mldsa87"] $ \scheme ->
    lookupField keys ("removal." <> scheme) `shouldMatch` (Nothing :: Maybe Value)

testPublicKeysMLSNotEnabled :: (HasCallStack) => App ()
testPublicKeysMLSNotEnabled = withModifiedBackend
  def
    { galleyCfg = removeField "settings.mlsPrivateKeyPaths"
    }
  $ \domain -> do
    alice <- randomUserId domain
    bindResponse (getMLSPublicKeys alice) $ \resp -> do
      resp.status `shouldMatchInt` 400
      resp.json %. "label" `shouldMatch` "mls-not-enabled"
