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
  it "accepts every storage location for scimExternalIds when postgresql is set" $ do
    validateScimStores (opts CassandraStorage) `shouldBe` Right ()
    validateScimStores (opts PostgresqlStorage) `shouldBe` Right ()
    validateScimStores (opts MigrationToPostgresql) `shouldBe` Right ()

  it "defaults to cassandra when postgresMigration is not set" $
    validateScimStores defaultTestOpts {postgresql = Nothing, postgresMigration = Nothing}
      `shouldBe` Right ()

  it "rejects postgresql for scimExternalIds when spar has no postgresql connection" $
    validateScimStores (opts PostgresqlStorage) {postgresql = Nothing}
      `shouldSatisfy` isScimError "scimExternalIds"

  it "rejects migration-to-postgresql for scimExternalIds when spar has no postgresql connection" $
    validateScimStores (opts MigrationToPostgresql) {postgresql = Nothing}
      `shouldSatisfy` isScimError "scimExternalIds"

  it "accepts cassandra for scimExternalIds without a postgresql connection" $
    validateScimStores (opts CassandraStorage) {postgresql = Nothing}
      `shouldBe` Right ()

  it "ignores other stores" $
    validateScimStores
      (withMigration (migrationOpts CassandraStorage) {conversation = PostgresqlStorage})
        { postgresql = Nothing
        }
      `shouldBe` Right ()
  where
    isScimError :: String -> Either String () -> Bool
    isScimError key = either (("postgresMigration." <> key <> ":") `isInfixOf`) (const False)

    opts :: StorageLocation -> Opts
    opts = withMigration . migrationOpts

    withMigration :: PostgresMigrationOpts -> Opts
    withMigration migration =
      defaultTestOpts
        { postgresql = Just mempty,
          postgresMigration = Just migration
        }

    migrationOpts :: StorageLocation -> PostgresMigrationOpts
    migrationOpts externalIds =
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
          userKey = CassandraStorage,
          scimExternalIds = externalIds
        }
