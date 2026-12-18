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
import Spar.Options (Opts (..), validateScimStores)
import Test.Hspec
import Test.Spar.Saml.IdPSpec (defaultTestOpts)
import Wire.PostgresMigrationOpts (PostgresMigrationOpts (..), StorageLocation (..))

spec :: Spec
spec = describe "validateScimStores" $ do
  it "accepts cassandra and postgresql for the SCIM and SAML user stores" $ do
    validateScimStores (opts CassandraStorage CassandraStorage CassandraStorage) `shouldBe` Right ()
    validateScimStores (opts PostgresqlStorage PostgresqlStorage PostgresqlStorage) `shouldBe` Right ()
    validateScimStores (opts CassandraStorage PostgresqlStorage CassandraStorage) `shouldBe` Right ()

  it "defaults to cassandra when postgresMigration is not set" $
    validateScimStores defaultTestOpts {postgresql = Nothing, postgresMigration = Nothing}
      `shouldBe` Right ()

  it "rejects migration-to-postgresql for scimTokens" $
    validateScimStores (opts MigrationToPostgresql PostgresqlStorage PostgresqlStorage)
      `shouldSatisfy` isStoreError "scimTokens"

  it "rejects migration-to-postgresql for scimExternalIds" $
    validateScimStores (opts CassandraStorage MigrationToPostgresql PostgresqlStorage)
      `shouldSatisfy` isStoreError "scimExternalIds"

  it "rejects migration-to-postgresql for samlUsers" $
    validateScimStores (opts PostgresqlStorage PostgresqlStorage MigrationToPostgresql)
      `shouldSatisfy` isStoreError "samlUsers"

  it "rejects postgresql for a store when spar has no postgresql connection" $ do
    validateScimStores (opts CassandraStorage PostgresqlStorage CassandraStorage) {postgresql = Nothing}
      `shouldSatisfy` isStoreError "scimExternalIds"
    validateScimStores (opts CassandraStorage CassandraStorage PostgresqlStorage) {postgresql = Nothing}
      `shouldSatisfy` isStoreError "samlUsers"

  it "ignores migration-to-postgresql on other stores" $
    validateScimStores
      (withMigration (migrationOpts PostgresqlStorage PostgresqlStorage PostgresqlStorage) {conversation = MigrationToPostgresql})
      `shouldBe` Right ()
  where
    isStoreError :: String -> Either String () -> Bool
    isStoreError key = either (("postgresMigration." <> key <> ":") `isInfixOf`) (const False)

    opts :: StorageLocation -> StorageLocation -> StorageLocation -> Opts
    opts tokens externalIds samlUsers = withMigration (migrationOpts tokens externalIds samlUsers)

    withMigration :: PostgresMigrationOpts -> Opts
    withMigration migration =
      defaultTestOpts
        { postgresql = Just mempty,
          postgresMigration = Just migration
        }

    migrationOpts :: StorageLocation -> StorageLocation -> StorageLocation -> PostgresMigrationOpts
    migrationOpts tokens externalIds samlUsers =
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
          properties = CassandraStorage,
          teamStore = CassandraStorage,
          notifications = CassandraStorage,
          clients = CassandraStorage,
          mlsKeyPackages = CassandraStorage,
          federationDomainConfig = CassandraStorage,
          scimTokens = tokens,
          scimExternalIds = externalIds,
          samlUsers,
          scimUserMeta = CassandraStorage
        }
