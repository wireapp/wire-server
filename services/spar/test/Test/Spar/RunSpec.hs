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
  for_ scimStores $ \(key, setStore) -> do
    it ("accepts cassandra and postgresql for " <> key) $ do
      validateScimStores (opts (setStore CassandraStorage)) `shouldBe` Right ()
      validateScimStores (opts (setStore PostgresqlStorage)) `shouldBe` Right ()

    it ("rejects migration-to-postgresql for " <> key) $
      validateScimStores (opts (setStore MigrationToPostgresql))
        `shouldSatisfy` isStoreError key

    it ("rejects postgresql for " <> key <> " when spar has no postgresql connection") $
      validateScimStores (opts (setStore PostgresqlStorage)) {postgresql = Nothing}
        `shouldSatisfy` isStoreError key

  it "defaults to cassandra when postgresMigration is not set" $
    validateScimStores defaultTestOpts {postgresql = Nothing, postgresMigration = Nothing}
      `shouldBe` Right ()

  it "ignores migration-to-postgresql on other stores" $
    validateScimStores
      ( opts $ \m ->
          m
            { conversation = MigrationToPostgresql,
              scimExternalIds = PostgresqlStorage,
              scimUserMeta = PostgresqlStorage,
              samlUsers = PostgresqlStorage
            }
      )
      `shouldBe` Right ()
  where
    scimStores :: [(String, StorageLocation -> PostgresMigrationOpts -> PostgresMigrationOpts)]
    scimStores =
      [ ("scimExternalIds", \location m -> m {scimExternalIds = location}),
        ("scimUserMeta", \location m -> m {scimUserMeta = location}),
        ("samlUsers", \location m -> m {samlUsers = location})
      ]

    isStoreError :: String -> Either String () -> Bool
    isStoreError key = either (("postgresMigration." <> key <> ":") `isInfixOf`) (const False)

    opts :: (PostgresMigrationOpts -> PostgresMigrationOpts) -> Opts
    opts setStores =
      defaultTestOpts
        { postgresql = Just mempty,
          postgresMigration = Just (setStores cassandraMigrationOpts)
        }

    cassandraMigrationOpts :: PostgresMigrationOpts
    cassandraMigrationOpts =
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
          scimExternalIds = CassandraStorage,
          scimUserMeta = CassandraStorage,
          proposals = CassandraStorage,
          samlUsers = CassandraStorage
        }
