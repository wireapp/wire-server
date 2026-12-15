{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.API.MLS.CipherSuite
  ( -- * MLS ciphersuites
    CipherSuite (..),
    legacyCipherSuite,
    CipherSuiteTag (..),
    cipherSuiteTag,
    tagCipherSuite,
    isDraft07CipherSuite,

    -- * MLS signature schemes
    SignatureScheme (..),
    IsSignatureScheme,
    SignatureSchemeTag (..),
    SignatureSchemeCurve,
    signatureSchemeName,
    csSignatureScheme,

    -- * Key pairs
    KeyPair,

    -- * Utilities
    csHash,
    csVerifySignatureWithLabel,
    csVerifySignature,
    signWithLabel,
  )
where

import Cassandra qualified as C
import Cassandra.CQL
import Control.Applicative
import Control.Error (note)
import Control.Lens ((?~))
import Crypto.ECC hiding (KeyPair)
import Crypto.Error
import Crypto.Hash (hashWith)
import Crypto.Hash.Algorithms
import Crypto.PubKey.ECDSA qualified as ECDSA
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Crypto.Random.Types
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (FromJSON (..), FromJSONKey (..), ToJSON (..), ToJSONKey (..))
import Data.Aeson.Types qualified as Aeson
import Data.Attoparsec.ByteString.Char8 qualified as Atto
import Data.Bifunctor
import Data.ByteArray hiding (index)
import Data.ByteArray qualified as BA
import Data.ByteString.Conversion
import Data.OpenApi qualified as S
import Data.OpenApi.Internal.Schema qualified as S
import Data.Proxy
import Data.Schema
import Data.Text qualified as T
import Data.Text qualified as Text
import Data.Text.Encoding qualified as T
import Data.Text.Lazy qualified as LT
import Data.Text.Lazy.Builder qualified as LT
import Data.Text.Lazy.Builder.Int qualified as LT
import Data.Word
import Imports
import Web.HttpApiData
import Wire.API.MLS.ECDSA qualified as ECDSA
import Wire.API.MLS.MLDSA qualified as MLDSA
import Wire.API.MLS.Serialisation
import Wire.API.PostgresMarshall
import Wire.Arbitrary

newtype CipherSuite = CipherSuite {cipherSuiteNumber :: Word16}
  deriving stock (Eq, Show)
  deriving newtype (ParseMLS, SerialiseMLS, Arbitrary)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema CipherSuite

instance ToSchema CipherSuite where
  schema =
    named "CipherSuite" $
      cipherSuiteNumber .= fmap CipherSuite (unnamed schema)

instance S.ToParamSchema CipherSuite where
  toParamSchema _ =
    mempty
      & S.type_ ?~ S.OpenApiNumber

instance FromHttpApiData CipherSuite where
  parseUrlPiece = parseHeader . T.encodeUtf8
  parseHeader = first T.pack . runParser parser

instance ToHttpApiData CipherSuite where
  toUrlPiece =
    LT.toStrict
      . LT.toLazyText
      . ("0x" <>)
      . LT.hexadecimal
      . cipherSuiteNumber

instance FromByteString CipherSuite where
  parser = do
    void $ Atto.try (optional (Atto.string "0x"))
    CipherSuite <$> Atto.hexadecimal

data CipherSuiteTag
  = MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519
  | MLS_128_DHKEMP256_AES128GCM_SHA256_P256
  | MLS_256_DHKEMP384_AES256GCM_SHA384_P384
  | MLS_256_DHKEMP521_AES256GCM_SHA512_P521
  | -- Post-quantum suites from draft-ietf-mls-pq-ciphersuites, under Wire's
    -- private-use codepoints 0xF001 to 0xF00B, which released core-crypto
    -- versions use. Their values must never change: they are stored and
    -- returned by the API.
    MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519
  | MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519
  | MLS_128_MLKEM768P256_AES128GCM_SHA256_P256
  | MLS_128_MLKEM768P256_AES256GCM_SHA384_P256
  | MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384
  | MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519
  | MLS_128_MLKEM768_AES256GCM_SHA384_P256
  | MLS_192_MLKEM1024_AES256GCM_SHA384_P384
  | MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44
  | MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65
  | MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87
  | -- The same post-quantum suites with the codepoints from table 2 of
    -- https://www.ietf.org/archive/id/draft-ietf-mls-pq-ciphersuites-07.html,
    -- which newer core-crypto versions use. Clients can only use them from API
    -- version 20 (see 'isDraft07CipherSuite').
    MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519_Draft07
  | MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519_Draft07
  | MLS_128_MLKEM768P256_AES128GCM_SHA256_P256_Draft07
  | MLS_128_MLKEM768P256_AES256GCM_SHA384_P256_Draft07
  | MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384_Draft07
  | MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519_Draft07
  | MLS_128_MLKEM768_AES256GCM_SHA384_P256_Draft07
  | MLS_192_MLKEM1024_AES256GCM_SHA384_P384_Draft07
  | MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44_Draft07
  | MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65_Draft07
  | MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87_Draft07
  deriving stock (Bounded, Enum, Eq, Show, Generic, Ord)
  deriving (Arbitrary) via (GenericUniform CipherSuiteTag)

-- | default cipher suite as of wire-server 5.8
-- This cipher suite is used for backward-compatibility in endpoints which did
-- not support choosing the cipher suite in a query parameter from the start.
legacyCipherSuite :: CipherSuiteTag
legacyCipherSuite = MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519

instance S.ToSchema CipherSuiteTag where
  declareNamedSchema _ =
    pure . S.named "CipherSuiteTag" $
      ( S.paramSchemaToSchema (Proxy @Word16)
          & S.description ?~ "Index number of ciphersuite. See https://messaginglayersecurity.rocks/mls-protocol/draft-ietf-mls-protocol.html#table-5"
      )

instance ToSchema CipherSuiteTag where
  schema =
    mkSchema
      (swaggerDoc @CipherSuiteTag)
      tagParser
      (Just . toJSON . cipherSuiteNumber . tagCipherSuite)
    where
      tagParser v = do
        index <- parseJSON v
        maybe
          (fail "Not a valid index number of a ciphersuite. See https://messaginglayersecurity.rocks/mls-protocol/draft-ietf-mls-protocol.html#table-5.")
          pure
          (cipherSuiteTag (CipherSuite index))

instance C.Cql CipherSuiteTag where
  ctype = Tagged IntColumn
  toCql = CqlInt . cipherSuitTagToInt32

  fromCql (CqlInt index) = first Text.unpack $ cipherSuiteTagFromInt32 index
  fromCql _ = Left "CipherSuiteTag: int expected"

instance PostgresMarshall Int32 CipherSuiteTag where
  postgresMarshall = cipherSuitTagToInt32

instance PostgresUnmarshall Int32 CipherSuiteTag where
  postgresUnmarshall = cipherSuiteTagFromInt32

cipherSuitTagToInt32 :: CipherSuiteTag -> Int32
cipherSuitTagToInt32 = fromIntegral . cipherSuiteNumber . tagCipherSuite

cipherSuiteTagFromInt32 :: Int32 -> Either Text CipherSuiteTag
cipherSuiteTagFromInt32 index = case cipherSuiteTag (CipherSuite (fromIntegral index)) of
  Just t -> Right t
  Nothing -> Left "CipherSuiteTag: unexpected index"

-- | See https://messaginglayersecurity.rocks/mls-protocol/draft-ietf-mls-protocol.html#table-5.
cipherSuiteTag :: CipherSuite -> Maybe CipherSuiteTag
cipherSuiteTag cs = listToMaybe $ do
  t <- [minBound .. maxBound]
  guard (tagCipherSuite t == cs)
  pure t

-- | Inverse of 'cipherSuiteTag'
tagCipherSuite :: CipherSuiteTag -> CipherSuite
tagCipherSuite MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519 = CipherSuite 0x1
tagCipherSuite MLS_128_DHKEMP256_AES128GCM_SHA256_P256 = CipherSuite 0x2
tagCipherSuite MLS_256_DHKEMP384_AES256GCM_SHA384_P384 = CipherSuite 0x7
tagCipherSuite MLS_256_DHKEMP521_AES256GCM_SHA512_P521 = CipherSuite 0x5
tagCipherSuite MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519 = CipherSuite 0xF001
tagCipherSuite MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519 = CipherSuite 0xF002
tagCipherSuite MLS_128_MLKEM768P256_AES128GCM_SHA256_P256 = CipherSuite 0xF003
tagCipherSuite MLS_128_MLKEM768P256_AES256GCM_SHA384_P256 = CipherSuite 0xF004
tagCipherSuite MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384 = CipherSuite 0xF005
tagCipherSuite MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519 = CipherSuite 0xF006
tagCipherSuite MLS_128_MLKEM768_AES256GCM_SHA384_P256 = CipherSuite 0xF007
tagCipherSuite MLS_192_MLKEM1024_AES256GCM_SHA384_P384 = CipherSuite 0xF008
tagCipherSuite MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44 = CipherSuite 0xF009
tagCipherSuite MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65 = CipherSuite 0xF00A
tagCipherSuite MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87 = CipherSuite 0xF00B
tagCipherSuite MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519_Draft07 = CipherSuite 0x0010
tagCipherSuite MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519_Draft07 = CipherSuite 0x0011
tagCipherSuite MLS_128_MLKEM768P256_AES128GCM_SHA256_P256_Draft07 = CipherSuite 0x0012
tagCipherSuite MLS_128_MLKEM768P256_AES256GCM_SHA384_P256_Draft07 = CipherSuite 0x0013
tagCipherSuite MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384_Draft07 = CipherSuite 0x0014
tagCipherSuite MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519_Draft07 = CipherSuite 0x0015
tagCipherSuite MLS_128_MLKEM768_AES256GCM_SHA384_P256_Draft07 = CipherSuite 0x0016
tagCipherSuite MLS_192_MLKEM1024_AES256GCM_SHA384_P384_Draft07 = CipherSuite 0x0017
tagCipherSuite MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44_Draft07 = CipherSuite 0x0020
tagCipherSuite MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65_Draft07 = CipherSuite 0x0021
tagCipherSuite MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87_Draft07 = CipherSuite 0x0022

-- | Whether a suite uses the draft-07 codepoints, which clients can only use
-- from API version 20.
isDraft07CipherSuite :: CipherSuiteTag -> Bool
isDraft07CipherSuite = \case
  MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519_Draft07 -> True
  MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519_Draft07 -> True
  MLS_128_MLKEM768P256_AES128GCM_SHA256_P256_Draft07 -> True
  MLS_128_MLKEM768P256_AES256GCM_SHA384_P256_Draft07 -> True
  MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384_Draft07 -> True
  MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519_Draft07 -> True
  MLS_128_MLKEM768_AES256GCM_SHA384_P256_Draft07 -> True
  MLS_192_MLKEM1024_AES256GCM_SHA384_P384_Draft07 -> True
  MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44_Draft07 -> True
  MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65_Draft07 -> True
  MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87_Draft07 -> True
  _ -> False

data SomeHashAlgorithm where
  SomeHashAlgorithm :: (HashAlgorithm a) => a -> SomeHashAlgorithm

csHashAlgorithm :: CipherSuiteTag -> SomeHashAlgorithm
csHashAlgorithm MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519 = SomeHashAlgorithm SHA256
csHashAlgorithm MLS_128_DHKEMP256_AES128GCM_SHA256_P256 = SomeHashAlgorithm SHA256
csHashAlgorithm MLS_256_DHKEMP384_AES256GCM_SHA384_P384 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_256_DHKEMP521_AES256GCM_SHA512_P521 = SomeHashAlgorithm SHA512
csHashAlgorithm MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519 = SomeHashAlgorithm SHA256
csHashAlgorithm MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768P256_AES128GCM_SHA256_P256 = SomeHashAlgorithm SHA256
csHashAlgorithm MLS_128_MLKEM768P256_AES256GCM_SHA384_P256 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768_AES256GCM_SHA384_P256 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_192_MLKEM1024_AES256GCM_SHA384_P384 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519_Draft07 = SomeHashAlgorithm SHA256
csHashAlgorithm MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768P256_AES128GCM_SHA256_P256_Draft07 = SomeHashAlgorithm SHA256
csHashAlgorithm MLS_128_MLKEM768P256_AES256GCM_SHA384_P256_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768_AES256GCM_SHA384_P256_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_192_MLKEM1024_AES256GCM_SHA384_P384_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65_Draft07 = SomeHashAlgorithm SHA384
csHashAlgorithm MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87_Draft07 = SomeHashAlgorithm SHA384

csHash :: CipherSuiteTag -> ByteString -> RawMLS a -> ByteString
csHash cs ctx value = case csHashAlgorithm cs of
  SomeHashAlgorithm a -> convert . hashWith a . encodeMLS' $ RefHashInput ctx value

csVerifySignature :: CipherSuiteTag -> ByteString -> RawMLS a -> ByteString -> Bool
csVerifySignature = signatureSchemeVerify . csSignatureScheme

-- | Verify a signature under a signature scheme. Each scheme fixes its own hash,
-- so a suite whose MLS hash is SHA-384 still verifies P-256 with SHA-256.
signatureSchemeVerify :: SignatureSchemeTag -> ByteString -> RawMLS a -> ByteString -> Bool
signatureSchemeVerify Ed25519 = ed25519VerifySignature
signatureSchemeVerify Ecdsa_secp256r1_sha256 =
  ECDSA.verifySignature (Proxy @Curve_P256R1) SHA256
signatureSchemeVerify Ecdsa_secp384r1_sha384 =
  ECDSA.verifySignature (Proxy @Curve_P384R1) SHA384
signatureSchemeVerify Ecdsa_secp521r1_sha512 =
  ECDSA.verifySignature (Proxy @Curve_P521R1) SHA512
signatureSchemeVerify Mldsa44 = MLDSA.verifySignature (Proxy @MLDSA.MLDSA44)
signatureSchemeVerify Mldsa65 = MLDSA.verifySignature (Proxy @MLDSA.MLDSA65)
signatureSchemeVerify Mldsa87 = MLDSA.verifySignature (Proxy @MLDSA.MLDSA87)

ed25519VerifySignature :: ByteString -> RawMLS a -> ByteString -> Bool
ed25519VerifySignature pub x sig =
  fromMaybe False . maybeCryptoError $ do
    pub' <- Ed25519.publicKey pub
    sig' <- Ed25519.signature sig
    pure $ Ed25519.verify pub' x.raw sig'

-- | https://messaginglayersecurity.rocks/mls-protocol/draft-ietf-mls-protocol-20/draft-ietf-mls-protocol.html#section-5.2-5
type RefHashInput = SignContent

pattern RefHashInput :: ByteString -> RawMLS a -> RefHashInput a
pattern RefHashInput label content = SignContent label content

-- | https://messaginglayersecurity.rocks/mls-protocol/draft-ietf-mls-protocol-20/draft-ietf-mls-protocol.html#section-5.1.2-6
data SignContent a = SignContent
  { sigLabel :: ByteString,
    content :: RawMLS a
  }

instance SerialiseMLS (SignContent a) where
  serialiseMLS c = do
    serialiseMLSBytes @VarInt c.sigLabel
    serialiseMLSBytes @VarInt c.content.raw

mkSignContent :: ByteString -> RawMLS a -> SignContent a
mkSignContent sigLabel content =
  SignContent
    { sigLabel = "MLS 1.0 " <> sigLabel,
      content = content
    }

csVerifySignatureWithLabel ::
  CipherSuiteTag ->
  ByteString ->
  ByteString ->
  RawMLS a ->
  ByteString ->
  Bool
csVerifySignatureWithLabel cs pub label x sig =
  csVerifySignature cs pub (mkRawMLS (mkSignContent label x)) sig

signWithLabel ::
  forall ss a m.
  (IsSignatureScheme ss, MonadRandom m) =>
  ByteString ->
  KeyPair ss ->
  RawMLS a ->
  m ByteString
signWithLabel sigLabel kp x = sign @ss kp (encodeMLS' (mkSignContent sigLabel x))

csSignatureScheme :: CipherSuiteTag -> SignatureSchemeTag
csSignatureScheme MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519 = Ed25519
csSignatureScheme MLS_128_DHKEMP256_AES128GCM_SHA256_P256 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_256_DHKEMP384_AES256GCM_SHA384_P384 = Ecdsa_secp384r1_sha384
csSignatureScheme MLS_256_DHKEMP521_AES256GCM_SHA512_P521 = Ecdsa_secp521r1_sha512
csSignatureScheme MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519 = Ed25519
csSignatureScheme MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519 = Ed25519
csSignatureScheme MLS_128_MLKEM768P256_AES128GCM_SHA256_P256 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_128_MLKEM768P256_AES256GCM_SHA384_P256 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384 = Ecdsa_secp384r1_sha384
csSignatureScheme MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519 = Ed25519
csSignatureScheme MLS_128_MLKEM768_AES256GCM_SHA384_P256 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_192_MLKEM1024_AES256GCM_SHA384_P384 = Ecdsa_secp384r1_sha384
csSignatureScheme MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44 = Mldsa44
csSignatureScheme MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65 = Mldsa65
csSignatureScheme MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87 = Mldsa87
csSignatureScheme MLS_128_MLKEM768X25519_AES128GCM_SHA256_Ed25519_Draft07 = Ed25519
csSignatureScheme MLS_128_MLKEM768X25519_AES256GCM_SHA384_Ed25519_Draft07 = Ed25519
csSignatureScheme MLS_128_MLKEM768P256_AES128GCM_SHA256_P256_Draft07 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_128_MLKEM768P256_AES256GCM_SHA384_P256_Draft07 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_192_MLKEM1024P384_AES256GCM_SHA384_P384_Draft07 = Ecdsa_secp384r1_sha384
csSignatureScheme MLS_128_MLKEM768_AES256GCM_SHA384_Ed25519_Draft07 = Ed25519
csSignatureScheme MLS_128_MLKEM768_AES256GCM_SHA384_P256_Draft07 = Ecdsa_secp256r1_sha256
csSignatureScheme MLS_192_MLKEM1024_AES256GCM_SHA384_P384_Draft07 = Ecdsa_secp384r1_sha384
csSignatureScheme MLS_128_MLKEM768X25519_CHACHA20POLY1305_SHA384_MLDSA44_Draft07 = Mldsa44
csSignatureScheme MLS_192_MLKEM768_AES256GCM_SHA384_MLDSA65_Draft07 = Mldsa65
csSignatureScheme MLS_256_MLKEM1024_AES256GCM_SHA384_MLDSA87_Draft07 = Mldsa87

type family PrivateKey (ss :: SignatureSchemeTag)

type instance PrivateKey Ed25519 = Ed25519.SecretKey

type instance PrivateKey Ecdsa_secp256r1_sha256 = ECDSA.PrivateKey Curve_P256R1

type instance PrivateKey Ecdsa_secp384r1_sha384 = ECDSA.PrivateKey Curve_P384R1

type instance PrivateKey Ecdsa_secp521r1_sha512 = ECDSA.PrivateKey Curve_P521R1

type instance PrivateKey Mldsa44 = MLDSA.SigningKey MLDSA.MLDSA44

type instance PrivateKey Mldsa65 = MLDSA.SigningKey MLDSA.MLDSA65

type instance PrivateKey Mldsa87 = MLDSA.SigningKey MLDSA.MLDSA87

type family PublicKey (ss :: SignatureSchemeTag)

type instance PublicKey Ed25519 = Ed25519.PublicKey

type instance PublicKey Ecdsa_secp256r1_sha256 = ECDSA.PublicKey Curve_P256R1

type instance PublicKey Ecdsa_secp384r1_sha384 = ECDSA.PublicKey Curve_P384R1

type instance PublicKey Ecdsa_secp521r1_sha512 = ECDSA.PublicKey Curve_P521R1

type instance PublicKey Mldsa44 = MLDSA.VerificationKey MLDSA.MLDSA44

type instance PublicKey Mldsa65 = MLDSA.VerificationKey MLDSA.MLDSA65

type instance PublicKey Mldsa87 = MLDSA.VerificationKey MLDSA.MLDSA87

type KeyPair (ss :: SignatureSchemeTag) = (PrivateKey ss, PublicKey ss)

-- | A TLS signature scheme.
--
-- See <https://www.iana.org/assignments/tls-parameters/tls-parameters.xhtml#tls-signaturescheme>.
newtype SignatureScheme = SignatureScheme {unSignatureScheme :: Word16}
  deriving stock (Eq, Show)
  deriving newtype (ParseMLS, Arbitrary)

data SignatureSchemeTag
  = Ed25519
  | Ecdsa_secp256r1_sha256
  | Ecdsa_secp384r1_sha384
  | Ecdsa_secp521r1_sha512
  | Mldsa44
  | Mldsa65
  | Mldsa87
  deriving stock (Bounded, Enum, Eq, Ord, Show, Generic)
  deriving (Arbitrary) via GenericUniform SignatureSchemeTag

class IsSignatureScheme (ss :: SignatureSchemeTag) where
  sign :: (MonadRandom m) => KeyPair ss -> ByteString -> m ByteString

instance IsSignatureScheme 'Ed25519 where
  sign (priv, pub) = pure . BA.convert . Ed25519.sign priv pub

instance IsSignatureScheme 'Ecdsa_secp256r1_sha256 where
  sign (priv, _) =
    fmap (ECDSA.encodeSignature (Proxy @Curve_P256R1))
      . ECDSA.sign (Proxy @Curve_P256R1) priv SHA256

instance IsSignatureScheme 'Ecdsa_secp384r1_sha384 where
  sign (priv, _) =
    fmap (ECDSA.encodeSignature (Proxy @Curve_P384R1))
      . ECDSA.sign (Proxy @Curve_P384R1) priv SHA384

instance IsSignatureScheme 'Ecdsa_secp521r1_sha512 where
  sign (priv, _) =
    fmap (ECDSA.encodeSignature (Proxy @Curve_P521R1))
      . ECDSA.sign (Proxy @Curve_P521R1) priv SHA512

instance IsSignatureScheme 'Mldsa44 where
  sign (priv, _) = MLDSA.sign priv

instance IsSignatureScheme 'Mldsa65 where
  sign (priv, _) = MLDSA.sign priv

instance IsSignatureScheme 'Mldsa87 where
  sign (priv, _) = MLDSA.sign priv

type family SignatureSchemeCurve (ss :: SignatureSchemeTag)

type instance SignatureSchemeCurve 'Ecdsa_secp256r1_sha256 = Curve_P256R1

type instance SignatureSchemeCurve 'Ecdsa_secp384r1_sha384 = Curve_P384R1

type instance SignatureSchemeCurve 'Ecdsa_secp521r1_sha512 = Curve_P521R1

instance Cql SignatureSchemeTag where
  ctype = Tagged TextColumn
  toCql = CqlText . signatureSchemeName
  fromCql (CqlText name) =
    note ("Unexpected signature scheme: " <> T.unpack name) $
      signatureSchemeFromName name
  fromCql _ = Left "SignatureScheme: Text expected"

instance PostgresMarshall Text SignatureSchemeTag where
  postgresMarshall = signatureSchemeName

instance PostgresUnmarshall Text SignatureSchemeTag where
  postgresUnmarshall = note "Unexpected signature scheme" . signatureSchemeFromName

signatureSchemeName :: SignatureSchemeTag -> Text
signatureSchemeName Ed25519 = "ed25519"
signatureSchemeName Ecdsa_secp256r1_sha256 = "ecdsa_secp256r1_sha256"
signatureSchemeName Ecdsa_secp384r1_sha384 = "ecdsa_secp384r1_sha384"
signatureSchemeName Ecdsa_secp521r1_sha512 = "ecdsa_secp521r1_sha512"
signatureSchemeName Mldsa44 = "mldsa44"
signatureSchemeName Mldsa65 = "mldsa65"
signatureSchemeName Mldsa87 = "mldsa87"

signatureSchemeFromName :: Text -> Maybe SignatureSchemeTag
signatureSchemeFromName name = getAlt $
  flip foldMap [minBound .. maxBound] $ \s ->
    guard (signatureSchemeName s == name) $> s

parseSignatureScheme :: (MonadFail f) => Text -> f SignatureSchemeTag
parseSignatureScheme name =
  maybe
    (fail ("Unsupported signature scheme " <> T.unpack name))
    pure
    (signatureSchemeFromName name)

instance FromJSON SignatureSchemeTag where
  parseJSON = Aeson.withText "SignatureScheme" parseSignatureScheme

instance FromJSONKey SignatureSchemeTag where
  fromJSONKey = Aeson.FromJSONKeyTextParser parseSignatureScheme

instance S.ToParamSchema SignatureSchemeTag where
  toParamSchema _ = mempty & S.type_ ?~ S.OpenApiString

instance FromHttpApiData SignatureSchemeTag where
  parseQueryParam = note "Unknown signature scheme" . signatureSchemeFromName

instance ToJSON SignatureSchemeTag where
  toJSON = Aeson.String . signatureSchemeName

instance ToJSONKey SignatureSchemeTag where
  toJSONKey = Aeson.toJSONKeyText signatureSchemeName

instance S.ToSchema SignatureSchemeTag where
  declareNamedSchema _ = S.declareNamedSchema (Proxy @Text)
