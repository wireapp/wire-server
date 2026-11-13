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

module Wire.ClientStore.PostgresSpec (spec) where

import Data.Id (ClientId (..), Id (..), UserId)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID qualified as UUID
import Imports
import Test.Hspec
import Wire.API.MLS.CipherSuite (SignatureSchemeTag (..))
import Wire.API.User.Client (mkUserClients)
import Wire.ClientStore.Postgres (groupClientIdsByUser, groupMLSPublicKeysByUsers)
import Wire.PostgresMigrationOpts (StorageLocation (..), migrationToPostgresqlUnsupported)

uid1 :: UserId
uid1 = Id (UUID.fromWords 1 0 0 0)

uid2 :: UserId
uid2 = Id (UUID.fromWords 2 0 0 0)

cid1 :: ClientId
cid1 = ClientId 1

cid2 :: ClientId
cid2 = ClientId 2

normalize ::
  Map UserId (Map ClientId [(SignatureSchemeTag, ByteString)]) ->
  Map UserId (Map ClientId (Set (SignatureSchemeTag, ByteString)))
normalize = Map.map (Map.map Set.fromList)

spec :: Spec
spec = do
  describe "groupClientIdsByUser" $ do
    it "groups clients across users and retains requested users with no rows" $ do
      let uidWithoutClients = Id (UUID.fromWords 3 0 0 0)
          requestedUsers = [uid1, uid2, uid1, uidWithoutClients]
          rows = [(uid1, cid1), (uid2, cid1), (uid1, cid2)]
      groupClientIdsByUser requestedUsers rows
        `shouldBe` mkUserClients [(uid1, [cid1, cid2]), (uid2, [cid1]), (uidWithoutClients, [])]

  describe "groupMLSPublicKeysByUsers" $ do
    it "returns an empty map for empty input" $
      groupMLSPublicKeysByUsers [] `shouldBe` Map.empty

    it "retains multiple signature schemes for the same (UserId, ClientId)" $ do
      let rows =
            [ (uid1, cid1, Ed25519, "ed25519-key"),
              (uid1, cid1, Ecdsa_secp256r1_sha256, "p256-key")
            ]
          grouped = groupMLSPublicKeysByUsers rows
      normalize grouped
        `shouldBe` Map.singleton
          uid1
          ( Map.singleton
              cid1
              ( Set.fromList
                  [ (Ed25519, "ed25519-key"),
                    (Ecdsa_secp256r1_sha256, "p256-key")
                  ]
              )
          )

    it "retains all clients and signature schemes for a single user" $ do
      let rows =
            [ (uid1, cid1, Ed25519, "c1-ed25519"),
              (uid1, cid1, Ecdsa_secp256r1_sha256, "c1-p256"),
              (uid1, cid2, Ed25519, "c2-ed25519"),
              (uid1, cid2, Ecdsa_secp384r1_sha384, "c2-p384")
            ]
          grouped = groupMLSPublicKeysByUsers rows
      normalize grouped
        `shouldBe` Map.singleton
          uid1
          ( Map.fromList
              [ ( cid1,
                  Set.fromList
                    [ (Ed25519, "c1-ed25519"),
                      (Ecdsa_secp256r1_sha256, "c1-p256")
                    ]
                ),
                ( cid2,
                  Set.fromList
                    [ (Ed25519, "c2-ed25519"),
                      (Ecdsa_secp384r1_sha384, "c2-p384")
                    ]
                )
              ]
          )

    it "groups keys independently across distinct users" $ do
      let rows =
            [ (uid1, cid1, Ed25519, "u1-c1-ed25519"),
              (uid2, cid1, Ecdsa_secp256r1_sha256, "u2-c1-p256"),
              (uid2, cid1, Ecdsa_secp521r1_sha512, "u2-c1-p521")
            ]
          grouped = groupMLSPublicKeysByUsers rows
      normalize grouped
        `shouldBe` Map.fromList
          [ ( uid1,
              Map.singleton cid1 (Set.singleton (Ed25519, "u1-c1-ed25519"))
            ),
            ( uid2,
              Map.singleton
                cid1
                ( Set.fromList
                    [ (Ecdsa_secp256r1_sha256, "u2-c1-p256"),
                      (Ecdsa_secp521r1_sha512, "u2-c1-p521")
                    ]
                )
            )
          ]

  describe "migrationToPostgresqlUnsupported for clients" $ do
    let key = "brig.yaml: postgresMigration.clients"

    it "rejects MigrationToPostgresql with an error naming the config key" $
      case migrationToPostgresqlUnsupported key MigrationToPostgresql of
        Right () -> expectationFailure "expected Left error for MigrationToPostgresql"
        Left err -> err `shouldSatisfy` ("brig.yaml: postgresMigration.clients" `isInfixOf`)

    it "accepts CassandraStorage" $
      migrationToPostgresqlUnsupported key CassandraStorage `shouldBe` Right ()

    it "accepts PostgresqlStorage" $
      migrationToPostgresqlUnsupported key PostgresqlStorage `shouldBe` Right ()
