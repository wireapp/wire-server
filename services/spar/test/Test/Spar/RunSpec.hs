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
import Spar.Options (ScimStoreBackend (..), ScimStoreBackends (..), resolveScimStoreBackends)
import Test.Hspec
import Wire.PostgresMigrationOpts (PostgresMigrationOpts (..), StorageLocation (..))

spec :: Spec
spec = describe "resolveScimStoreBackends" $ do
  it "maps cassandra and postgresql to the SCIM store backends" $ do
    resolveScimStoreBackends (opts CassandraStorage CassandraStorage)
      `shouldBe` Right (backends ScimStoreCassandra ScimStoreCassandra)
    resolveScimStoreBackends (opts PostgresqlStorage PostgresqlStorage)
      `shouldBe` Right (backends ScimStorePostgres ScimStorePostgres)
    resolveScimStoreBackends (opts CassandraStorage PostgresqlStorage)
      `shouldBe` Right (backends ScimStoreCassandra ScimStorePostgres)

  it "rejects migration-to-postgresql for scimTokens" $
    resolveScimStoreBackends (opts MigrationToPostgresql PostgresqlStorage)
      `shouldSatisfy` isScimError "scimTokens"

  it "rejects migration-to-postgresql for scimExternalIds" $
    resolveScimStoreBackends (opts CassandraStorage MigrationToPostgresql)
      `shouldSatisfy` isScimError "scimExternalIds"

  it "ignores migration-to-postgresql on other stores" $
    resolveScimStoreBackends
      (opts PostgresqlStorage PostgresqlStorage) {conversation = MigrationToPostgresql}
      `shouldBe` Right (backends ScimStorePostgres ScimStorePostgres)
  where
    isScimError :: String -> Either String ScimStoreBackends -> Bool
    isScimError key = either (("postgresMigration." <> key <> ":") `isInfixOf`) (const False)

    backends :: ScimStoreBackend -> ScimStoreBackend -> ScimStoreBackends
    backends tokens externalIds = ScimStoreBackends {tokens, externalIds}

    opts :: StorageLocation -> StorageLocation -> PostgresMigrationOpts
    opts tokens externalIds =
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
          scimExternalIds = externalIds
        }
