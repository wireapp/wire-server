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
{-# OPTIONS_GHC -Wno-orphans #-}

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

module Test.Wire.API.Roundtrip.PostgresMarshall (tests) where

import Crypto.Error (CryptoFailable (..))
import Crypto.KDF.Argon2 qualified as Argon2
import Data.Aeson as A
import Data.ByteString.Char8 qualified as BS8
import Data.Code qualified as Code
import Data.Misc (Fingerprint, PlainTextPassword8, Rsa, fromPlainTextPassword)
import Data.Text.Encoding (encodeUtf8)
import Data.Vector (Vector)
import Imports
import Test.Tasty qualified as T
import Test.Tasty.QuickCheck
import Type.Reflection (typeRep)
import Wire.API.Connection qualified as Connection
import Wire.API.MLS.CipherSuite (SignatureSchemeTag)
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.Proposal (Proposal, ProposalOrigin, ProposalRef)
import Wire.API.MLS.Serialisation (RawMLS)
import Wire.API.OAuth qualified as OAuth
import Wire.API.Password as Password
import Wire.API.Password.Argon2id (Argon2HashedPassword (..), encodeArgon2HashedPassword)
import Wire.API.Password.Scrypt (encodeScryptPassword)
import Wire.API.PostgresMarshall
import Wire.API.Properties qualified as Property
import Wire.API.Provider.Service (ServiceKey, ServiceToken)
import Wire.API.Provider.Service.Tag (ServiceTag)
import Wire.API.Routes.Internal.Galley.TeamsIntra (TeamStatus)
import Wire.API.Team (Icon, TeamBinding)
import Wire.API.Team.Feature
import Wire.API.Team.Permission (Permissions)
import Wire.API.Team.SearchVisibility (TeamSearchVisibility)
import Wire.API.User.Auth (CookieId, CookieLabel, CookieType)
import Wire.API.User.Client
import Wire.API.User.Client.Prekey (PrekeyId)
import Wire.API.User.Password (PasswordResetCode, PasswordResetKey)
import Wire.API.User.Profile (Asset)
import Wire.API.User.Scim
import Wire.Arbitrary qualified as Arbitrary ()

tests :: T.TestTree
tests =
  T.localOption (T.Timeout (60 * 1000000) "60s") . T.testGroup "PostgresMarshall roundtrip tests" $
    [ testRoundTrip @Text @Code.Key,
      testRoundTrip @Text @Code.Value,
      testRoundTrip @Text @PasswordResetKey,
      testRoundTrip @Text @PasswordResetCode,
      testRoundTrip @ByteString @Password.Password,
      testRoundTrip @Int32 @FeatureStatus,
      testRoundTrip @Int32 @LockStatus,
      testRoundTrip @Int32 @Connection.RelationWithHistory,
      testRoundTrip @A.Value @DbConfig,
      testRoundTrip @Int32 @CookieType,
      testRoundTrip @Text @CookieLabel,
      testRoundTrip @Int64 @CookieId,
      testRoundTrip @Text @OAuth.OAuthAuthorizationCode,
      testRoundTrip @Text @OAuth.OAuthCodeChallenge,
      testRoundTrip @Text @OAuth.RedirectUrl,
      testRoundTrip @(Vector Text) @OAuth.OAuthScopes,
      testRoundTrip @Text @Property.PropertyKey,
      testRoundTrip @ByteString @Property.RawPropertyValue,
      testRoundTrip @(Int64, Int64) @Permissions,
      testRoundTrip @Text @Icon,
      testRoundTrip @Int32 @TeamBinding,
      testRoundTrip @Int32 @TeamStatus,
      testRoundTrip @Int32 @TeamSearchVisibility,
      testRoundTrip @Int32 @ClientType,
      testRoundTrip @Int32 @ClientClass,
      testRoundTrip @Int32 @ClientCapability,
      testRoundTrip @Int32 @PrekeyId,
      testRoundTrip @Text @SignatureSchemeTag,
      testRoundTrip @ByteString @KeyPackageRef,
      testRoundTrip @ByteString @KeyPackageData,
      testRoundTrip @Int32 @ScimUserCreationStatus,
      testRoundTrip @ByteString @ProposalRef,
      testRoundTrip @Int32 @ProposalOrigin,
      testRoundTrip @ByteString @(RawMLS Proposal),
      testRoundTrip @ByteString @(Fingerprint Rsa),
      testRoundTrip @Text @ServiceToken,
      testRoundTrip @Int64 @ServiceTag,
      testRoundTrip @A.Value @[ServiceKey],
      testRoundTrip @A.Value @[Asset]
    ]

testRoundTrip ::
  forall db domain.
  (Arbitrary domain, Typeable domain, PostgresMarshall db domain, PostgresUnmarshall db domain, Eq domain, Show domain) =>
  T.TestTree
testRoundTrip = testProperty msg trip
  where
    msg = show (typeRep @domain)
    trip (value :: domain) =
      counterexample (show value) $
        Right value === (postgresUnmarshall . postgresMarshall @db) value

instance Arbitrary Password where
  arbitrary = Argon2Password . hashPlaintext <$> (arbitrary :: Gen PlainTextPassword8)
    where
      hashPlaintext plain =
        let opts =
              Argon2.Options
                { variant = Argon2.Argon2id,
                  version = Argon2.Version13,
                  iterations = 1,
                  parallelism = 1,
                  memory = 8
                }
            salt = BS8.pack "static-salt-1234"
            password = encodeUtf8 (fromPlainTextPassword plain)
            hashedKey = hashWithOptions opts password salt
         in Argon2HashedPassword {opts, salt, hashedKey}
      hashWithOptions opts password salt =
        let tagSize = 16
         in case Argon2.hash opts password salt tagSize of
              CryptoFailed err -> error $ "argon2 hash failed: " <> show err
              CryptoPassed hash -> hash

instance Eq Password where
  p1 == p2 = passwordText p1 == passwordText p2
    where
      passwordText = \case
        Argon2Password p -> encodeArgon2HashedPassword p
        ScryptPassword p -> encodeScryptPassword p
