-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.PostgresMigrationOpts where

import Data.Aeson
import Data.Text qualified as Text
import Imports

data StorageLocation
  = -- | Use when solely using Cassandra
    CassandraStorage
  | -- | Use while migration to postgresql. Using this option does not trigger
    --   the migration. Newly created data is stored in Postgresql.
    --   Once this has been turned on, it MUST NOT be made CassandraStorage ever
    --   again.
    MigrationToPostgresql
  | -- | Use after migrating to postgresql
    PostgresqlStorage
  deriving (Show)

instance FromJSON StorageLocation where
  parseJSON =
    withText "StorageLocation" $
      either fail pure . parseStorageLocation . Text.unpack

parseStorageLocation :: String -> Either String StorageLocation
parseStorageLocation = \case
  "cassandra" -> Right CassandraStorage
  "migration-to-postgresql" -> Right MigrationToPostgresql
  "postgresql" -> Right PostgresqlStorage
  x -> Left $ "Invalid storage location: " <> x <> ". Valid options: cassandra, postgresql, migration-to-postgresql"

storageLocationString :: StorageLocation -> String
storageLocationString = \case
  CassandraStorage -> "cassandra"
  MigrationToPostgresql -> "migration-to-postgresql"
  PostgresqlStorage -> "postgresql"

-- | `Left` with an error message when a store without a data migration is set to
-- 'MigrationToPostgresql' (there is nothing to migrate, so the setting is a
-- misconfiguration); @Right ()@ otherwise.
--
-- @key@ names the setting as written in the config,
-- e.g. @"galley.yaml: postgresMigration.teamStore"@.
migrationToPostgresqlUnsupported :: Text -> StorageLocation -> Either String ()
migrationToPostgresqlUnsupported key = \case
  MigrationToPostgresql ->
    Left . Text.unpack $
      key <> ": migration-to-postgresql is not supported (no data migration exists); use cassandra or postgresql"
  _ -> Right ()

data PostgresMigrationOpts = PostgresMigrationOpts
  { conversation :: StorageLocation,
    conversationCodes :: StorageLocation,
    teamFeatures :: StorageLocation,
    domainRegistration :: StorageLocation,
    user :: StorageLocation,
    blockList :: StorageLocation,
    passwordReset :: StorageLocation,
    customBackend :: StorageLocation,
    budget :: StorageLocation,
    nonce :: StorageLocation,
    connections :: StorageLocation,
    sessions :: StorageLocation,
    oauthAuthCode :: StorageLocation,
    properties :: StorageLocation,
    teamStore :: StorageLocation,
    notifications :: StorageLocation,
    clients :: StorageLocation,
    mlsKeyPackages :: StorageLocation,
    federationDomainConfig :: StorageLocation,
    userKey :: StorageLocation,
    scimExternalIds :: StorageLocation,
    scimUserMeta :: StorageLocation,
    proposals :: StorageLocation,
    userPendingActivation :: StorageLocation
  }
  deriving (Show)

instance FromJSON PostgresMigrationOpts where
  parseJSON = withObject "PostgresMigrationOpts" $ \o ->
    PostgresMigrationOpts
      <$> o .: "conversation"
      <*> o .: "conversationCodes"
      <*> o .: "teamFeatures"
      <*> o .: "domainRegistration"
      <*> o .: "user"
      <*> o .: "blockList"
      <*> o .: "passwordReset"
      <*> o .: "customBackend"
      <*> o .: "budget"
      <*> o .: "nonce"
      <*> o .: "connections"
      <*> o .: "sessions"
      <*> o .: "oauthAuthCode"
      <*> o .: "properties"
      <*> o .: "teamStore"
      <*> o .: "notifications"
      <*> o .: "clients"
      <*> o .: "mlsKeyPackages"
      <*> o .: "federationDomainConfig"
      <*> o .: "userKey"
      <*> o .: "scimExternalIds"
      <*> o .: "scimUserMeta"
      <*> o .: "proposals"
      <*> o .: "userPendingActivation"
