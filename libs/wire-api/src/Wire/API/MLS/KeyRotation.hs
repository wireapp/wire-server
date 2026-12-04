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

-- | Rotation of the MLS signature key registered for a client.
--
-- A rotation proves possession of both keys involved:
--
-- * the new key, by a key package whose leaf node is signed by it (and which
--   carries an x509 credential for the client);
-- * the registered key, by a signature over that key package, computed as
--   @SignWithLabel(registered key, "KeyRotation", key package)@.
module Wire.API.MLS.KeyRotation
  ( MLSKeyRotation (..),
    MLSKeyRotations,
    mlsKeyRotationsSchema,
    mlsKeyRotationsFieldSchema,
    keyRotationSignatureLabel,
    KeyRotationError (..),
    keyRotationErrorText,
    validateKeyRotationKeyPackage,
    verifyKeyRotationSignature,
  )
where

import Control.Lens ((%~), (?~))
import Data.Aeson (FromJSON, ToJSON)
import Data.Bifunctor (first)
import Data.Json.Util
import Data.OpenApi qualified as S
import Data.Schema
import Imports
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.Lifetime
import Wire.API.MLS.Serialisation
import Wire.API.MLS.Validation
import Wire.API.MLS.Validation.Error qualified as Validation

data MLSKeyRotation = MLSKeyRotation
  { -- | A key package signed with the new key.
    keyPackage :: RawMLS KeyPackage,
    -- | A signature of the key package with the registered key.
    signature :: ByteString
  }
  deriving stock (Eq, Show)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema MLSKeyRotation

instance ToSchema MLSKeyRotation where
  schema =
    object $
      MLSKeyRotation
        <$> (.keyPackage)
          .= fieldWithDocModifier
            "key_package"
            (description ?~ "A key package with an x509 credential, signed with the new key")
            rawKeyPackageSchema
        <*> (.signature)
          .= fieldWithDocModifier
            "signature"
            ( description
                ?~ "SignWithLabel(registered key, \"KeyRotation\", key_package), \
                   \proving possession of the registered key"
            )
            base64Schema

type MLSKeyRotations = Map SignatureSchemeTag MLSKeyRotation

mlsKeyRotationsSchema :: ValueSchema NamedSwaggerDoc MLSKeyRotations
mlsKeyRotationsSchema =
  mapSchema
    & doc %~ (S.description ?~ "Mapping from signature scheme (tags) to key rotations")
    & named "MLSKeyRotations"
  where
    mapSchema :: ValueSchema SwaggerDoc MLSKeyRotations
    mapSchema = map_ schema

-- | The optional @mls_key_rotations@ field, omitted when empty.
mlsKeyRotationsFieldSchema :: ObjectSchema SwaggerDoc MLSKeyRotations
mlsKeyRotationsFieldSchema =
  fromMaybe mempty
    <$> nonEmptyMap
      .= maybe_
        ( optFieldWithDocModifier
            "mls_key_rotations"
            ( description
                ?~ "Replace the registered MLS signature keys of a client with x509 credentials. \
                   \For each signature scheme, the new key must be given in `mls_public_keys`, \
                   \together with a key package signed with the new key, and a signature of that \
                   \key package with the registered key: SignWithLabel(registered key, \"KeyRotation\", key package). \
                   \The key package is stored, and all the other key packages of the client for \
                   \that signature scheme which are not signed with the new key are deleted. \
                   \A key in `mls_public_keys` which is already registered is accepted, \
                   \so that the request can be retried."
            )
            mlsKeyRotationsSchema
        )
  where
    nonEmptyMap :: MLSKeyRotations -> Maybe MLSKeyRotations
    nonEmptyMap rotations = rotations <$ guard (not (null rotations))

keyRotationSignatureLabel :: ByteString
keyRotationSignatureLabel = "KeyRotation"

data KeyRotationError
  = KeyRotationInvalidKeyPackage Validation.ValidationError
  | -- | expected and actual signature schemes
    KeyRotationSchemeMismatch SignatureSchemeTag SignatureSchemeTag
  | KeyRotationNotX509
  | KeyRotationKeyMismatch
  | KeyRotationInvalidSignature
  deriving stock (Eq, Show)

keyRotationErrorText :: KeyRotationError -> Text
keyRotationErrorText = \case
  KeyRotationInvalidKeyPackage err -> "Invalid key rotation key package: " <> Validation.toText err
  KeyRotationSchemeMismatch expected actual ->
    "Key rotation key package signature scheme "
      <> signatureSchemeName actual
      <> " does not match "
      <> signatureSchemeName expected
  KeyRotationNotX509 -> "Key rotation key package must have an x509 credential"
  KeyRotationKeyMismatch -> "Key rotation key package is not signed with the new key"
  KeyRotationInvalidSignature -> "Invalid key rotation signature"

-- | Check that the key package of a rotation is a valid key package for the
-- given client, signed with the new key of the given signature scheme, and
-- carrying an x509 credential.
validateKeyRotationKeyPackage ::
  ClientIdentity ->
  SignatureSchemeTag ->
  -- | the new key
  ByteString ->
  MLSKeyRotation ->
  Either KeyRotationError (CipherSuiteTag, Lifetime)
validateKeyRotationKeyPackage identity scheme newKey rotation = do
  let kp = rotation.keyPackage.value
  (cs, lifetime) <-
    first KeyRotationInvalidKeyPackage $
      validateKeyPackage (Just (RegularClient identity)) kp
  unless (csSignatureScheme cs == scheme) $
    Left (KeyRotationSchemeMismatch scheme (csSignatureScheme cs))
  unless (credentialTag kp.leafNode.credential == X509CredentialTag) $
    Left KeyRotationNotX509
  unless (kp.leafNode.signatureKey == newKey) $
    Left KeyRotationKeyMismatch
  pure (cs, lifetime)

-- | Check that the signature of a rotation was produced by the given key.
verifyKeyRotationSignature ::
  CipherSuiteTag ->
  -- | the registered key
  ByteString ->
  MLSKeyRotation ->
  Either KeyRotationError ()
verifyKeyRotationSignature cs registeredKey rotation =
  unless
    ( csVerifySignatureWithLabel
        cs
        registeredKey
        keyRotationSignatureLabel
        rotation.keyPackage
        rotation.signature
    )
    $ Left KeyRotationInvalidSignature
