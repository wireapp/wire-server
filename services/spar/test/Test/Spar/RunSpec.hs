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

module Test.Spar.RunSpec where

import Imports
import Spar.Options (validateScimUserMetaStore, validateSamlUserStore, validateScimStores)
import Test.Hspec
import Wire.PostgresMigrationOpts (PostgresMigrationOpts (..), StorageLocation (..))

spec :: Spec
spec = do
  describe "validateScimStores" $ do
    it "accepts cassandra and postgresql for the SCIM stores" $ do
      validateScimStores (opts CassandraStorage CassandraStorage CassandraStorage CassandraStorage) `shouldBe` Right ()
      validateScimStores (opts PostgresqlStorage PostgresqlStorage PostgresqlStorage PostgresqlStorage) `shouldBe` Right ()
      validateScimStores (opts CassandraStorage PostgresqlStorage CassandraStorage CassandraStorage) `shouldBe` Right ()

    it "rejects migration-to-postgresql for scimTokens" $
      validateScimStores (opts MigrationToPostgresql PostgresqlStorage PostgresqlStorage CassandraStorage)
        `shouldSatisfy` isScimError "scimTokens"

    it "rejects migration-to-postgresql for scimExternalIds" $
      validateScimStores (opts CassandraStorage MigrationToPostgresql PostgresqlStorage CassandraStorage)
        `shouldSatisfy` isScimError "scimExternalIds"

    it "ignores migration-to-postgresql on other stores" $
      validateScimStores
        (opts PostgresqlStorage PostgresqlStorage PostgresqlStorage PostgresqlStorage) {conversation = MigrationToPostgresql}
        `shouldBe` Right ()

  describe "validateSamlUserStore" $ do
    it "accepts cassandra and postgresql for the SAML user store" $ do
      validateSamlUserStore (opts CassandraStorage CassandraStorage CassandraStorage CassandraStorage) `shouldBe` Right ()
      validateSamlUserStore (opts CassandraStorage CassandraStorage PostgresqlStorage CassandraStorage) `shouldBe` Right ()
    it "rejects migration-to-postgresql for samlUsers" $
      validateSamlUserStore (opts PostgresqlStorage PostgresqlStorage MigrationToPostgresql CassandraStorage)
        `shouldSatisfy` isScimError "samlUsers"
    it "ignores migration-to-postgresql on other stores" $
      validateSamlUserStore (opts MigrationToPostgresql MigrationToPostgresql PostgresqlStorage CassandraStorage)
        `shouldBe` Right ()

  describe "validateScimUserMetaStore" $ do
    it "accepts cassandra and postgresql for the SCIM user meta store" $ do
      validateScimUserMetaStore (opts CassandraStorage CassandraStorage CassandraStorage CassandraStorage) `shouldBe` Right ()
      validateScimUserMetaStore (opts CassandraStorage CassandraStorage CassandraStorage PostgresqlStorage) `shouldBe` Right ()
    it "rejects migration-to-postgresql for scimUserMeta" $
      validateScimUserMetaStore (opts PostgresqlStorage PostgresqlStorage PostgresqlStorage MigrationToPostgresql)
        `shouldSatisfy` isScimError "scimUserMeta"
    it "ignores migration-to-postgresql on other stores" $
      validateScimUserMetaStore (opts MigrationToPostgresql MigrationToPostgresql MigrationToPostgresql PostgresqlStorage)
        `shouldBe` Right ()
  where
    isScimError :: String -> Either String () -> Bool
    isScimError key = either (("postgresMigration." <> key <> ":") `isInfixOf`) (const False)

    opts :: StorageLocation -> StorageLocation -> StorageLocation -> StorageLocation -> PostgresMigrationOpts
    opts tokens externalIds samlUsers scimUserMeta =
      PostgresMigrationOpts
        { conversation = CassandraStorage,
          conversationCodes = CassandraStorage,
          teamFeatures = CassandraStorage,
          domainRegistration = CassandraStorage,
          user = CassandraStorage,
          blockList = CassandraStorage,
          passwordReset = CassandraStorage,
          customBackend = CassandraStorage,
          budget = CassandraStorage,
          nonce = CassandraStorage,
          connections = CassandraStorage,
          sessions = CassandraStorage,
          oauthAuthCode = CassandraStorage,
          scimTokens = tokens,
          scimExternalIds = externalIds,
          samlUsers,
          scimUserMeta
        }
