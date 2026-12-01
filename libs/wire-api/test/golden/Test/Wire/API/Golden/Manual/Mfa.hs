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

module Test.Wire.API.Golden.Manual.Mfa where

import Data.Id
import Data.Json.Util
import Data.Misc (plainTextPassword6Unsafe)
import Data.UUID qualified as UUID (fromString)
import Imports
import Wire.API.User qualified as User
import Wire.API.User.Auth.Mfa

mfaCredentialId1, mfaCredentialId2 :: MfaCredentialId
mfaCredentialId1 = Id (fromJust (UUID.fromString "0f2e1b9c-6c6c-4a0e-9a3f-17a2cf15a001"))
mfaCredentialId2 = Id (fromJust (UUID.fromString "7a63cf28-13f8-4f2e-8b5d-2d4c9f0b1002"))

createdAt1, activatedAt1, expiresAt1 :: UTCTimeMillis
createdAt1 = fromJust (readUTCTimeMillis "2026-02-03T11:17:05.021Z")
activatedAt1 = fromJust (readUTCTimeMillis "2026-02-03T11:18:44.903Z")
expiresAt1 = fromJust (readUTCTimeMillis "2026-02-03T11:32:05.021Z")

-- | @Hello!\\222\\173\\190\\239@, the RFC 4648 section 10 base32 test vector,
-- which encodes to @JBSWY3DPEHPK3PXP@ without padding.
secret1 :: TOTPSecret
secret1 = totpSecretFromBytes "Hello!\222\173\190\239"

totpCode1 :: TOTPCode
totpCode1 = either (error . show) id (totpCodeFromText "014921")

recoveryCode1, recoveryCode2 :: RecoveryCode
recoveryCode1 = either (error . show) id (recoveryCodeFromText "3MK7-9WQX-0V2H-8TZB")
recoveryCode2 = either (error . show) id (recoveryCodeFromText "P0RT-4N5Y-WDXG-6JEC")

testObject_MfaEnrolment_1 :: MfaEnrolment
testObject_MfaEnrolment_1 =
  MfaEnrolment
    { credentialId = mfaCredentialId1,
      secret = secret1,
      uri = "otpauth://totp/Wire:alice%40example.com?secret=JBSWY3DPEHPK3PXP&issuer=Wire&algorithm=SHA1&digits=6&period=30",
      algorithm = TOTPSHA1,
      digits = 6,
      period = 30,
      serverTime = createdAt1,
      expiresAt = expiresAt1
    }

-- | A non-default parameter set, so the golden file pins down that
-- @algorithm@ renders lower case in JSON even though the URI spells it upper
-- case.
testObject_MfaEnrolment_2 :: MfaEnrolment
testObject_MfaEnrolment_2 =
  MfaEnrolment
    { credentialId = mfaCredentialId2,
      secret = secret1,
      uri = "otpauth://totp/Wire:0f2e1b9c-6c6c-4a0e-9a3f-17a2cf15a001?secret=JBSWY3DPEHPK3PXP&issuer=Wire&algorithm=SHA512&digits=8&period=60",
      algorithm = TOTPSHA512,
      digits = 8,
      period = 60,
      serverTime = createdAt1,
      expiresAt = expiresAt1
    }

-- | Activated.
testObject_MfaCredentialInfo_1 :: MfaCredentialInfo
testObject_MfaCredentialInfo_1 =
  MfaCredentialInfo
    { id_ = mfaCredentialId1,
      name = "work phone",
      createdAt = createdAt1,
      activatedAt = Just activatedAt1
    }

-- | Pending: @activated_at@ is @null@, not absent.
testObject_MfaCredentialInfo_2 :: MfaCredentialInfo
testObject_MfaCredentialInfo_2 =
  MfaCredentialInfo
    { id_ = mfaCredentialId2,
      name = "\8364 laptop \128273",
      createdAt = createdAt1,
      activatedAt = Nothing
    }

testObject_MfaOption_1 :: MfaOption
testObject_MfaOption_1 = MfaOptionTotp testObject_MfaCredentialInfo_1

testObject_MfaOption_2 :: MfaOption
testObject_MfaOption_2 = MfaOptionRecovery 7

testObject_MfaRecoveryCodes_1 :: MfaRecoveryCodes
testObject_MfaRecoveryCodes_1 = MfaRecoveryCodes [recoveryCode1, recoveryCode2]

testObject_MfaRecoveryCodes_2 :: MfaRecoveryCodes
testObject_MfaRecoveryCodes_2 = MfaRecoveryCodes []

-- | Password only, which is what a user without a second factor sends.
testObject_ReauthBody_1 :: ReauthBody
testObject_ReauthBody_1 =
  ReauthBody
    { password = Just (plainTextPassword6Unsafe "secret password"),
      mfaCode = Nothing
    }

-- | Password plus a code from an authenticator app.
testObject_ReauthBody_2 :: ReauthBody
testObject_ReauthBody_2 =
  ReauthBody
    { password = Just (plainTextPassword6Unsafe "secret password"),
      mfaCode = Just (SFTotp totpCode1)
    }

-- | Password plus a recovery code: the other branch of 'SecondFactorCode',
-- which renders into the same @mfa_code@ field.
testObject_ReauthBody_3 :: ReauthBody
testObject_ReauthBody_3 =
  ReauthBody
    { password = Nothing,
      mfaCode = Just (SFRecovery recoveryCode1)
    }

-- | SSO auth (not sure this is a thing, but its aeson representation is valid).
testObject_ReauthBody_4 :: ReauthBody
testObject_ReauthBody_4 =
  ReauthBody
    { password = Nothing,
      mfaCode = Nothing
    }

-- | The flattened 'ReauthBody': one request, one body, no nested @reauth@ key.
testObject_NewMfaCredential_1 :: NewMfaCredential
testObject_NewMfaCredential_1 =
  NewMfaCredential
    { name = "work phone",
      clientTime = createdAt1,
      reauth = testObject_ReauthBody_1
    }

testObject_ActivateMfaCredential_1 :: ActivateMfaCredential
testObject_ActivateMfaCredential_1 =
  ActivateMfaCredential
    { code = totpCode1,
      clientTime = activatedAt1
    }

testObject_MfaCredentialName_1 :: MfaCredentialName
testObject_MfaCredentialName_1 = MfaCredentialName "private phone"

-- | 'EmailUpdate' stands in for all request bodies that carry a second factor:
-- they all embed the same 'mfaCodeFieldSchema', and that each of them parses
-- and retains it is asserted in 'Test.Wire.API.User.Auth.Mfa.requestBodyTests'.
-- Here it is the 'NoMfaCode' counterpart below that needs a golden file.
secondFactor1 :: Maybe SecondFactorCode
secondFactor1 = Just (SFTotp totpCode1)

testObject_EmailUpdate_mfa_1 :: User.EmailUpdate
testObject_EmailUpdate_mfa_1 =
  User.EmailUpdate (User.unsafeEmailAddress "alice" "example.com") secondFactor1

testObject_EmailUpdate_withoutMfaCode_1 :: NoMfaCode User.EmailUpdate
testObject_EmailUpdate_withoutMfaCode_1 =
  NoMfaCode (User.EmailUpdate (User.unsafeEmailAddress "alice" "example.com") Nothing)

testObject_EmailUpdate_withoutMfaCode_2 :: NoMfaCode User.EmailUpdate
testObject_EmailUpdate_withoutMfaCode_2 =
  NoMfaCode (User.EmailUpdate (User.unsafeEmailAddress "bob+updates" "example.org") Nothing)

-- Encoding must omit the second factor even when the wrapped value has one.
-- This is intentionally not a roundtrip: decoding always sets it to Nothing.
testObject_EmailUpdate_withoutMfaCode_populated_1 :: NoMfaCode User.EmailUpdate
testObject_EmailUpdate_withoutMfaCode_populated_1 = NoMfaCode testObject_EmailUpdate_mfa_1

testObject_NewMfaCredential_2 :: NewMfaCredential
testObject_NewMfaCredential_2 =
  testObject_NewMfaCredential_1 {reauth = testObject_ReauthBody_2}
