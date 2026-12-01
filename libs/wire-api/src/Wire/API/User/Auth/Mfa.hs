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

-- | Wire types for second factors: TOTP (RFC 6238) and recovery codes.
--
-- Three of the types here carry secrets: 'TOTPSecret', 'TOTPCode' and
-- 'RecoveryCode'.  Their constructors are not exported and their
-- 'Show' is redacting.  This does not protect these secrets from
-- ending up in log files by accident!  See
module Wire.API.User.Auth.Mfa
  ( -- * Credential ids
    MfaCredentialId,

    -- * The shared secret
    TOTPSecret,
    totpSecretFromBytes,
    totpSecretToBase32,
    totpSecretFromBase32,

    -- * Codes
    TOTPCode,
    totpCodeFromText,
    unsafeRevealTOTPCode,
    RecoveryCode,
    recoveryCodeFromText,
    unsafeRevealRecoveryCode,
    SecondFactorCode (..),
    MfaType (..),

    -- * Parameters
    TOTPHashAlgorithm (..),
    totpHashAlgorithmToUriText,

    -- * Payloads
    MfaCredentialInfo (..),
    MfaOption (..),
    NewMfaCredential (..),
    MfaEnrolment (..),
    ActivateMfaCredential (..),
    MfaCredentialName (..),
    MfaRecoveryCodes (..),
    ReauthBody (..),
    reauthBodyObjectSchema,
    mfaCodeFieldSchema,
    NoMfaCode (..),

    -- * URI construction
    otpauthURI,
  )
where

import Control.Arrow ((&&&))
import Control.Lens (prism', (?~))
import Data.Aeson qualified as A
import Data.ByteArray.Encoding (Base (Base32), convertFromBase, convertToBase)
import Data.ByteString qualified as BS
import Data.Id
import Data.Json.Util (UTCTimeMillis)
import Data.Misc (PlainTextPassword6)
import Data.OpenApi qualified as S
import Data.Schema
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Imports
import Network.HTTP.Types.URI (urlEncode)
import Test.QuickCheck (elements, vectorOf)
import Wire.Arbitrary

--------------------------------------------------------------------------------
-- TOTPSecret

-- | The shared secret of a TOTP credential, in its raw binary form.
--
-- On the wire this is /unpadded/ Base32 (RFC 4648), which is what authenticator
-- apps consume.  See 'totpSecretToBase32' / 'totpSecretFromBase32' for the
-- exact rules.
newtype TOTPSecret = TOTPSecret ByteString
  deriving (Eq, Ord)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema TOTPSecret

instance Show TOTPSecret where
  show _ = "TOTPSecret <redacted>"

-- | Wrap raw secret bytes.  No validation: the subsystem decides how long a
-- secret is, wire-api only has to be able to render and parse it.
totpSecretFromBytes :: ByteString -> TOTPSecret
totpSecretFromBytes = TOTPSecret

-- | Unpadded Base32 (RFC 4648), upper case.
--
-- @memory@'s 'convertToBase' pads with @=@; our wire format does not, because
-- that is what authenticator apps and @otpauth://@ URIs use.
totpSecretToBase32 :: TOTPSecret -> Text
totpSecretToBase32 (TOTPSecret bs) =
  Text.dropWhileEnd (== '=') . Text.decodeUtf8 $ convertToBase Base32 bs

-- | Parse unpadded Base32.
--
-- Two deliberate decisions, both tested:
--
-- * lower case is accepted (authenticator apps and QR scanners are
--   inconsistent about case, and Base32 has no lower-case alphabet to confuse
--   it with);
--
-- * input that /arrives/ padded is rejected, because our wire format is
--   unpadded and accepting both would mean two encodings of the same secret.
totpSecretFromBase32 :: Text -> Either String TOTPSecret
totpSecretFromBase32 txt
  | Text.null txt = Left "TOTP secret must not be empty"
  | Text.any (== '=') txt = Left "TOTP secret must be unpadded base32 (RFC 4648)"
  | otherwise = TOTPSecret <$> convertFromBase Base32 (Text.encodeUtf8 padded)
  where
    upper = Text.toUpper txt
    padded = upper <> Text.replicate ((8 - Text.length upper `rem` 8) `rem` 8) "="

instance ToSchema TOTPSecret where
  schema =
    totpSecretToBase32
      .= parsedTextWithDoc
        "The shared secret, unpadded base32 (RFC 4648).  Returned exactly once, \
        \at enrolment.  Lower case is accepted on input; padding is not."
        "TOTPSecret"
        totpSecretFromBase32
      & doc' . S.schema . S.example ?~ A.toJSON ("JBSWY3DPEHPK3PXPJBSWY3DPEHPK3PXP" :: Text)

-- | 20 random bytes = 160 bits, which is exactly 32 base32 characters and
-- therefore needs no padding.  This is what clients expect.
instance Arbitrary TOTPSecret where
  arbitrary = TOTPSecret . BS.pack <$> vectorOf 20 arbitrary

--------------------------------------------------------------------------------
-- TOTPCode

-- | A code produced by an authenticator app.
--
-- The length is checked against 6..9 rather than against the configured digit
-- count, because wire-api cannot see brig's config.  The exact-length check
-- belongs to the verifier.
newtype TOTPCode = TOTPCode Text
  deriving (Eq, Ord)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema TOTPCode

instance Show TOTPCode where
  show _ = "TOTPCode <redacted>"

totpCodeFromText :: Text -> Either String TOTPCode
totpCodeFromText t
  | not (Text.all isDigit t) = Left "TOTP code must consist of ASCII digits only"
  | Text.length t < 6 || Text.length t > 9 = Left "TOTP code must be 6 to 9 digits long"
  | otherwise = Right (TOTPCode t)

unsafeRevealTOTPCode :: TOTPCode -> Text
unsafeRevealTOTPCode (TOTPCode t) = t

instance ToSchema TOTPCode where
  schema =
    unsafeRevealTOTPCode
      .= parsedTextWithDoc
        "A code from the authenticator app: 6 to 9 ASCII digits, leading zeros significant."
        "TOTPCode"
        totpCodeFromText
      & doc' . S.schema . S.example ?~ A.toJSON ("014921" :: Text)

instance Arbitrary TOTPCode where
  arbitrary = TOTPCode . Text.pack <$> vectorOf 6 (elements ['0' .. '9'])

--------------------------------------------------------------------------------
-- RecoveryCode

-- | A single-use recovery code, @xxxx-xxxx-xxxx-xxxx@ in Crockford base32.
newtype RecoveryCode = RecoveryCode Text
  deriving (Eq, Ord)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema RecoveryCode

instance Show RecoveryCode where
  show _ = "RecoveryCode <redacted>"

-- | Crockford base32: no @I@, @L@, @O@, @U@, so the alphabet has no character
-- pair a human can confuse when reading a code off a printout.
crockfordAlphabet :: [Char]
crockfordAlphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"

-- | Lower case is normalised to upper case, matching 'totpSecretFromBase32'.
--
-- Crockford's spec additionally maps @I@/@L@ to @1@ and @O@ to @0@ on input.
-- We do not do that transliteration: it is only useful once codes are actually
-- generated and checked, and it belongs with that ticket.
recoveryCodeFromText :: Text -> Either String RecoveryCode
recoveryCodeFromText t
  | length groups /= 4 || any ((/= 4) . Text.length) groups =
      Left "recovery code must have the shape xxxx-xxxx-xxxx-xxxx"
  | not (all (Text.all (`elem` crockfordAlphabet)) groups) =
      Left "recovery code must be Crockford base32 (no I, L, O, U)"
  | otherwise = Right (RecoveryCode upper)
  where
    upper = Text.toUpper t
    groups = Text.splitOn "-" upper

unsafeRevealRecoveryCode :: RecoveryCode -> Text
unsafeRevealRecoveryCode (RecoveryCode t) = t

instance ToSchema RecoveryCode where
  schema =
    unsafeRevealRecoveryCode
      .= parsedTextWithDoc
        "A single-use recovery code, `xxxx-xxxx-xxxx-xxxx` in Crockford base32 \
        \(alphabet `0123456789ABCDEFGHJKMNPQRSTVWXYZ`, i.e. no I, L, O or U).  \
        \Lower case is accepted on input."
        "RecoveryCode"
        recoveryCodeFromText
      & doc' . S.schema . S.example ?~ A.toJSON ("3MK7-9WQX-0V2H-8TZB" :: Text)

instance Arbitrary RecoveryCode where
  arbitrary =
    RecoveryCode . Text.intercalate "-"
      <$> replicateM 4 (Text.pack <$> vectorOf 4 (elements crockfordAlphabet))

--------------------------------------------------------------------------------
-- SecondFactorCode

-- | Wherever a second factor is /submitted/, any kind of code is
-- allowed.  Currently: only TOTP and recovery, but there may be
-- others in the future (yubikey, passkey, ...)
data SecondFactorCode
  = SFTotp TOTPCode
  | SFRecovery RecoveryCode
  deriving (Eq, Ord, Generic)
  deriving (Arbitrary) via (GenericUniform SecondFactorCode)

instance Show SecondFactorCode where
  show _ = "SecondFactorCode <redacted>"

secondFactorCodeFromMfa :: MfaType -> Text -> Either String SecondFactorCode
secondFactorCodeFromMfa = \case
  MfaTypeTotp -> fmap SFTotp . totpCodeFromText
  MfaTypeRecovery -> fmap SFRecovery . recoveryCodeFromText

secondFactorCodeMfaType :: SecondFactorCode -> MfaType
secondFactorCodeMfaType = \case
  SFTotp _ -> MfaTypeTotp
  SFRecovery _ -> MfaTypeRecovery

unsafeRevealSecondFactorCode :: SecondFactorCode -> Text
unsafeRevealSecondFactorCode = \case
  SFTotp c -> unsafeRevealTOTPCode c
  SFRecovery c -> unsafeRevealRecoveryCode c

--------------------------------------------------------------------------------
-- MfaType

-- | The kind of a second factor: in @mfa_type@ next to a submitted @mfa_code@,
-- and in each entry of @GET \/self\/mfa@.
data MfaType
  = MfaTypeTotp
  | MfaTypeRecovery
  deriving (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform MfaType)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema MfaType

instance ToSchema MfaType where
  schema =
    enum @Text $
      mconcat
        [ element "totp" MfaTypeTotp,
          element "recovery" MfaTypeRecovery
        ]

--------------------------------------------------------------------------------
-- TOTPHashAlgorithm

-- | The HMAC hash a credential is driven with.  Site-configurable; stored per
-- credential, because an authenticator app has it baked in and cannot be
-- updated.
--
-- Note there are two renderings: JSON (and config) use lower case, the
-- @otpauth://@ URI uses upper case.  See 'totpHashAlgorithmToUriText'.
data TOTPHashAlgorithm
  = TOTPSHA1
  | TOTPSHA256
  | TOTPSHA512
  deriving (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform TOTPHashAlgorithm)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema TOTPHashAlgorithm

instance ToSchema TOTPHashAlgorithm where
  schema =
    enum @Text $
      mconcat
        [ element "sha1" TOTPSHA1,
          element "sha256" TOTPSHA256,
          element "sha512" TOTPSHA512
        ]

-- | The spelling used in the @algorithm@ parameter of an @otpauth://@ URI.
totpHashAlgorithmToUriText :: TOTPHashAlgorithm -> Text
totpHashAlgorithmToUriText = \case
  TOTPSHA1 -> "SHA1"
  TOTPSHA256 -> "SHA256"
  TOTPSHA512 -> "SHA512"

--------------------------------------------------------------------------------
-- ReauthBody

-- | The re-authentication payload shared by every privileged endpoint.
data ReauthBody = ReauthBody
  { password :: Maybe PlainTextPassword6,
    mfaCode :: Maybe SecondFactorCode
  }
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform ReauthBody)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema ReauthBody

reauthBodyObjectSchema :: ObjectSchema SwaggerDoc ReauthBody
reauthBodyObjectSchema =
  ReauthBody
    <$> (.password) .= maybe_ (optField "password" schema)
    <*> (.mfaCode) .= mfaCodeFieldSchema

-- | The optional @mfa_type@ and @mfa_code@ fields, as they appear in every
-- request body that re-authenticates the caller.  Both or neither.
mfaCodeFieldSchema :: ObjectSchema SwaggerDoc (Maybe SecondFactorCode)
mfaCodeFieldSchema =
  withParser
    ( (,)
        <$> fmap secondFactorCodeMfaType
          .= maybe_
            ( optFieldWithDocModifier
                "mfa_type"
                (description ?~ "The kind of `mfa_code`.  Required if and only if `mfa_code` is present.")
                schema
            )
        <*> fmap unsafeRevealSecondFactorCode
          .= maybe_
            ( optFieldWithDocModifier
                "mfa_code"
                ( description
                    ?~ "A second factor, intended to become mandatory for users with an \
                       \activated authenticator app.  For `mfa_type: totp`, a code from \
                       \the authenticator app (6-9 digits, e.g. `014921`); for \
                       \`mfa_type: recovery`, a recovery code (`xxxx-xxxx-xxxx-xxxx`).  \
                       \**Not enforced yet**: the field is parsed, but its value is \
                       \ignored.  Once enforcement lands, clients are supposed to omit \
                       \it on the first attempt; if one is needed the server will answer \
                       \`403 mfa-required`, and the client then re-sends the very same \
                       \body with `mfa_type` and `mfa_code` filled in."
                )
                (schema @Text)
            )
    )
    $ \case
      (Nothing, Nothing) -> pure Nothing
      (Just ty, Just code) -> either fail (pure . Just) (secondFactorCodeFromMfa ty code)
      _ -> fail "mfa_type and mfa_code must be given together"

instance ToSchema ReauthBody where
  schema = object reauthBodyObjectSchema

-- | Request body wrapper for routes that share their payload type with a
-- second-factor-protected route, but do not take a code themselves.  The
-- payload schema is parameterised over the @mfa_*@ fields (see
-- 'Wire.API.User.emailUpdateObjectSchema' for an example); wrapping the body in
-- this type picks the variant without it, so the swagger of such a route does
-- not advertise a field it ignores.
newtype NoMfaCode a = NoMfaCode {unNoMfaCode :: a}
  deriving (Eq, Show)
  deriving newtype (Arbitrary)

deriving via Schema (NoMfaCode a) instance (ToSchema (NoMfaCode a)) => A.FromJSON (NoMfaCode a)

deriving via Schema (NoMfaCode a) instance (ToSchema (NoMfaCode a)) => A.ToJSON (NoMfaCode a)

deriving via Schema (NoMfaCode a) instance (Typeable a, ToSchema (NoMfaCode a)) => S.ToSchema (NoMfaCode a)

--------------------------------------------------------------------------------
-- Payloads

-- | Public metadata about an enrolled credential.  The secret is
-- never part of this: it is returned exactly once, by enrolment.
-- There is deliberately no @last_used_at@ field, this is data we do
-- not want to track for privacy reasons.
data MfaCredentialInfo = MfaCredentialInfo
  { id_ :: MfaCredentialId,
    name :: Text,
    createdAt :: UTCTimeMillis,
    activatedAt :: Maybe UTCTimeMillis
  }
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform MfaCredentialInfo)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema MfaCredentialInfo

instance ToSchema MfaCredentialInfo where
  schema = object mfaCredentialInfoObjectSchema

mfaCredentialInfoObjectSchema :: ObjectSchema SwaggerDoc MfaCredentialInfo
mfaCredentialInfoObjectSchema =
  MfaCredentialInfo
    <$> (.id_)
      .= fieldWithDocModifier
        "id"
        (description ?~ "Identifies this credential in the `/self/mfa/{id}` routes.")
        schema
    <*> (.name)
      .= fieldWithDocModifier
        "name"
        (description ?~ ("The label the user gave this authenticator, e.g. \"work phone\".  " <> uniqueNameDesc))
        schema
    <*> (.createdAt)
      .= fieldWithDocModifier
        "created_at"
        (description ?~ "When enrolment was started.")
        schema
    <*> (.activatedAt)
      .= maybe_
        ( optFieldWithDocModifier
            "activated_at"
            (description ?~ "When the credential was activated.  `null` means enrolment was never finished; such a credential cannot be used and expires.")
            schema
        )

-- | Shared by every field that holds a credential name.
uniqueNameDesc :: Text
uniqueNameDesc =
  "**Unique per user** (pending credentials included, compared as exact \
  \strings): together with the user id, the name identifies the credential \
  \just like `id` does, so clients may use it as a key.  Enrolling or renaming \
  \to a name the user already has fails with `409 mfa-name-conflict`."

-- | One entry of @GET \/self\/mfa@: a second factor the user can submit.
data MfaOption
  = MfaOptionTotp MfaCredentialInfo
  | -- | The user has this many (> 0) unused recovery codes.  (The codes
    -- themselves are only ever shown once, at activation.)
    MfaOptionRecovery Word8
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform MfaOption)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema MfaOption

instance ToSchema MfaOption where
  schema =
    objectWithDocModifier (description ?~ "A second factor of the calling user.  `mfa_type` says which kind, and is the value to send as `mfa_type` together with an `mfa_code` of that kind.  The other fields depend on `mfa_type`.") $
      snd
        <$> (toTag &&& id)
          .= bind
            (fst .= field "mfa_type" schema)
            (snd .= dispatch untagged)
    where
      toTag :: MfaOption -> MfaType
      toTag = \case
        MfaOptionTotp _ -> MfaTypeTotp
        MfaOptionRecovery _ -> MfaTypeRecovery

      untagged :: MfaType -> ObjectSchema SwaggerDoc MfaOption
      untagged = \case
        MfaTypeTotp ->
          tag
            (prism' MfaOptionTotp (\case MfaOptionTotp i -> Just i; _ -> Nothing))
            mfaCredentialInfoObjectSchema
        MfaTypeRecovery ->
          tag
            (prism' MfaOptionRecovery (\case MfaOptionRecovery n -> Just n; _ -> Nothing))
            ( fieldWithDocModifier
                "remaining"
                (description ?~ "How many unused recovery codes the user has left.  The entry is absent if there are none.")
                schema
            )

-- | Body of @POST \/self\/mfa@.  Embeds 'ReauthBody' flat.
data NewMfaCredential = NewMfaCredential
  { name :: Text,
    clientTime :: UTCTimeMillis,
    reauth :: ReauthBody
  }
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform NewMfaCredential)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema NewMfaCredential

instance ToSchema NewMfaCredential where
  schema =
    object $
      NewMfaCredential
        <$> (.name)
          .= fieldWithDocModifier
            "name"
            (description ?~ ("A label for this authenticator, shown in `GET /self/mfa`.  " <> uniqueNameDesc))
            schema
        <*> (.clientTime)
          .= fieldWithDocModifier
            "client_time"
            (description ?~ "The client's idea of \"now\".  Used to detect a mis-set device clock before it turns into a mysterious \"invalid code\" at login.")
            schema
        <*> (.reauth) .= reauthBodyObjectSchema

-- | The one-time response to @POST \/self\/mfa@.
data MfaEnrolment = MfaEnrolment
  { credentialId :: MfaCredentialId,
    secret :: TOTPSecret,
    uri :: Text,
    algorithm :: TOTPHashAlgorithm,
    digits :: Word8,
    period :: Word16,
    serverTime :: UTCTimeMillis,
    expiresAt :: UTCTimeMillis
  }
  deriving (Eq, Generic)
  deriving (Arbitrary) via (GenericUniform MfaEnrolment)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema MfaEnrolment

instance Show MfaEnrolment where
  show _ = "MfaEnrolment <redacted>"

instance ToSchema MfaEnrolment where
  schema =
    object $
      MfaEnrolment
        <$> (.credentialId)
          .= fieldWithDocModifier
            "credential_id"
            (description ?~ "Pass this to `POST /self/mfa/{id}/activate` to finish enrolment.")
            schema
        <*> (.secret)
          .= fieldWithDocModifier
            "secret"
            (description ?~ "The shared secret, unpadded base32.  Returned **exactly once**; `GET /self/mfa` never returns it again.  Also present in `uri`.")
            schema
        <*> (.uri)
          .= fieldWithDocModifier
            "uri"
            (description ?~ otpauthUriDesc)
            schema
        <*> (.algorithm)
          .= fieldWithDocModifier
            "algorithm"
            (description ?~ "The HMAC hash this credential uses.  Note most authenticator apps ignore this and assume `sha1`.")
            schema
        <*> (.digits)
          .= fieldWithDocModifier
            "digits"
            (description ?~ "How many digits a code of this credential has.")
            schema
        <*> (.period)
          .= fieldWithDocModifier
            "period"
            (description ?~ "The time step in seconds.")
            schema
        <*> (.serverTime)
          .= fieldWithDocModifier
            "server_time"
            (description ?~ "The server's idea of \"now\", so a client can self-diagnose clock drift before even trying to activate.")
            schema
        <*> (.expiresAt)
          .= fieldWithDocModifier
            "expires_at"
            (description ?~ "When this unfinished enrolment expires.  Activating after that fails with `mfa-enrolment-expired` and the whole flow has to start over.")
            schema

otpauthUriDesc :: Text
otpauthUriDesc =
  "The `otpauth://` URI to encode into a QR code.  **The client renders the QR \
  \code**; the server returns no image.  Format:\n\n\
  \`otpauth://totp/{issuer}:{label}?secret={secret}&issuer={issuer}&algorithm={algorithm}&digits={digits}&period={period}`\n\n\
  \where `label` identifies the account inside the app (percent-encoded), \
  \`secret` is the same value as the `secret` field of this response, \
  \`algorithm` is the upper-case spelling (`SHA1`, `SHA256`, `SHA512`) of the \
  \`algorithm` field, and `digits` and `period` are those fields.  A client that \
  \does not want to parse this can build its own entry from the sibling fields."

-- | Body of @POST \/self\/mfa\/{id}\/activate@.
data ActivateMfaCredential = ActivateMfaCredential
  { code :: TOTPCode,
    clientTime :: UTCTimeMillis
  }
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform ActivateMfaCredential)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema ActivateMfaCredential

instance ToSchema ActivateMfaCredential where
  schema =
    object $
      ActivateMfaCredential
        <$> (.code)
          .= fieldWithDocModifier
            "code"
            (description ?~ "A code read off the authenticator app that just scanned the enrolment QR code.  This is what proves the app got the secret.")
            schema
        <*> (.clientTime)
          .= fieldWithDocModifier
            "client_time"
            (description ?~ "The client's idea of \"now\"; see `POST /self/mfa`.")
            schema

-- | Body of @PUT \/self\/mfa\/{id}@ request.
newtype MfaCredentialName = MfaCredentialName {name :: Text}
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform MfaCredentialName)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema MfaCredentialName

instance ToSchema MfaCredentialName where
  schema =
    object $
      MfaCredentialName
        <$> (.name)
          .= fieldWithDocModifier
            "name"
            (description ?~ ("The new label for this authenticator.  " <> uniqueNameDesc))
            schema

-- | Response to @POST \/self\/mfa\/{id}\/activate@.
newtype MfaRecoveryCodes = MfaRecoveryCodes {codes :: [RecoveryCode]}
  deriving (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform MfaRecoveryCodes)
  deriving (A.ToJSON, A.FromJSON, S.ToSchema) via Schema MfaRecoveryCodes

instance ToSchema MfaRecoveryCodes where
  schema =
    object $
      MfaRecoveryCodes
        <$> (.codes)
          .= fieldWithDocModifier
            "codes"
            (description ?~ "Single-use codes that stand in for an authenticator the user no longer has.  Shown **once**; there is no endpoint that returns them again.")
            (array schema)

----------------------------------------------------------------
-- URI construction

-- | Build an @otpauth:\/\/@ URI for a TOTP credential.  The format is
-- documented on the @uri@ field of 'MfaEnrolment'.
--
-- See the Haddock on 'totpHashAlgorithmToUriText' for the algorithm spelling.
otpauthURI ::
  -- | Label displayed in the authenticator app (percent-encoded).
  Text ->
  -- | The shared secret.
  TOTPSecret ->
  -- | Hash algorithm ('totpHashAlgorithmToUriText').
  TOTPHashAlgorithm ->
  -- | Number of digits.
  Word8 ->
  -- | Time step in seconds.
  Word16 ->
  -- | Issuer name.
  Text ->
  Text
otpauthURI label secret algorithm digits period issuer =
  mconcat
    [ "otpauth://totp/",
      issuer,
      ":",
      percentEncode label,
      "?secret=",
      totpSecretToBase32 secret,
      "&issuer=",
      percentEncode issuer,
      "&algorithm=",
      totpHashAlgorithmToUriText algorithm,
      "&digits=",
      Text.pack (show digits),
      "&period=",
      Text.pack (show period)
    ]
  where
    percentEncode :: Text -> Text
    percentEncode = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8
