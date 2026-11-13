{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

-- | Reading the Spar config.
module Spar.Options
  ( Opts (..),
    CertFingerprintAllowlist (..),
    getOpts,
    readOptsFile,
    maxttlAuthreqDiffTime,
    scimTokensLocation,
    scimExternalIdsLocation,
    samlUsersLocation,
    scimUserMetaLocation,
    validateScimStores,
    validateStoreLocation,
    validateScimStoresOrThrow,
  )
where

import Control.Exception
import Data.Aeson hiding (fieldLabelModifier)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time
import Data.X509.Extended (Fingerprint, parseFingerprintHex)
import qualified Data.Yaml as Yaml
import Hasql.Pool.Extended (PoolConfig)
import Imports
import Options.Applicative
import SAML2.WebSSO
import qualified SAML2.WebSSO as SAML
import System.Logger.Extended (LogFormat)
import URI.ByteString
import Util.Options
import Wire.API.Routes.Version
import Wire.API.User.Orphans ()
import Wire.API.User.Saml
import Wire.PostgresMigrationOpts (PostgresMigrationOpts (..), StorageLocation (..), migrationToPostgresqlUnsupported)

data Opts = Opts
  { saml :: !SAML.Config,
    brig :: !Endpoint,
    galley :: !Endpoint,
    cassandra :: !CassandraOpts,
    maxttlAuthreq :: !(TTL "authreq"),
    maxttlAuthresp :: !(TTL "authresp"),
    -- | The maximum number of SCIM tokens that we will allow teams to have.
    maxScimTokens :: !Int,
    -- | The maximum size of rich info.
    richInfoLimit :: !Int,
    -- | Wire/AWS specific; optional; used to discover Cassandra instance
    -- IPs using describe-instances.
    discoUrl :: !(Maybe Text),
    logNetStrings :: !(Maybe (Last Bool)),
    logFormat :: !(Maybe (Last LogFormat)),
    disabledAPIVersions :: !(Set VersionExp),
    scimBaseUri :: URI,
    -- | Enable IdP discovery by email address via the @/sso/get-by-email@ endpoint
    enableIdPByEmailDiscovery :: !Bool,
    -- | IdP descriptor cert SHA-1 allowlist.  'Nothing' or empty 'Set'
    -- disables the check.  When set, every cert in 'edCertAuthnResponse'
    -- (on create/update and on AuthnResponse) must be listed or the request
    -- is rejected with 'SparIdPCertNotAllowed' (HTTP 403).
    idpCertFingerprintAllowlist :: !(Maybe CertFingerprintAllowlist),
    -- | Optional Postgres connection parameters (libpq key/value map). When
    --   absent, spar neither connects to Postgres nor runs migrations.
    postgresql :: !(Maybe (Map Text Text)),
    -- | Postgres connection-pool sizing; required when 'postgresql' is set.
    postgresqlPool :: !(Maybe PoolConfig),
    -- | Optional per-store Cassandra/Postgres storage-location flags (shared
    --   type; Spar-relevant stores are added by their migration tasks).
    postgresMigration :: !(Maybe PostgresMigrationOpts),
    -- | Optional path to a Postgres password secrets file (prod only).
    postgresqlPassword :: !(Maybe FilePathSecrets)
  }
  deriving (Show, Generic)

instance FromJSON Opts

-- | Allowlist of SHA-1 cert fingerprints. Parsed once at config load from
-- a JSON array of hex strings.
newtype CertFingerprintAllowlist = CertFingerprintAllowlist
  {unCertFingerprintAllowlist :: Set Fingerprint}
  deriving (Eq, Show, Semigroup, Monoid)

instance FromJSON CertFingerprintAllowlist where
  parseJSON =
    Aeson.withArray "CertFingerprintAllowlist" $ \arr -> do
      items <- traverse parseOne (toList arr)
      pure $ CertFingerprintAllowlist (Set.fromList items)
    where
      parseOne :: Aeson.Value -> Aeson.Parser Fingerprint
      parseOne =
        Aeson.withText "fingerprint" $ \t ->
          either fail pure (parseFingerprintHex t)

maxttlAuthreqDiffTime :: Opts -> NominalDiffTime
maxttlAuthreqDiffTime = ttlToNominalDiffTime . maxttlAuthreq

-- | A store's config path and storage location. Cassandra when
-- 'postgresMigration' is not set.
storeLocation :: Text -> (PostgresMigrationOpts -> StorageLocation) -> Opts -> (Text, StorageLocation)
storeLocation key field opts =
  ("spar.yaml: postgresMigration." <> key, maybe CassandraStorage field opts.postgresMigration)

scimTokensLocation :: Opts -> (Text, StorageLocation)
scimTokensLocation = storeLocation "scimTokens" (.scimTokens)

scimExternalIdsLocation :: Opts -> (Text, StorageLocation)
scimExternalIdsLocation = storeLocation "scimExternalIds" (.scimExternalIds)

samlUsersLocation :: Opts -> (Text, StorageLocation)
samlUsersLocation = storeLocation "samlUsers" (.samlUsers)

scimUserMetaLocation :: Opts -> (Text, StorageLocation)
scimUserMetaLocation = storeLocation "scimUserMeta" (.scimUserMeta)

-- | Rejects SCIM, SAML user and SCIM user meta store settings spar cannot serve:
-- @migration-to-postgresql@ (these stores have no Cassandra -> Postgres data
-- migration) and
-- @postgresql@ without a configured @postgresql@ connection.
validateScimStores :: Opts -> Either String ()
validateScimStores opts =
  traverse_
    (uncurry (validateStoreLocation opts) . ($ opts))
    [scimTokensLocation, scimExternalIdsLocation, samlUsersLocation, scimUserMetaLocation]

-- | Rejects @migration-to-postgresql@ (no data migration exists) and
-- @postgresql@ when spar has no PostgreSQL connection configured.
validateStoreLocation :: Opts -> Text -> StorageLocation -> Either String ()
validateStoreLocation opts key = \case
  PostgresqlStorage
    | isNothing opts.postgresql ->
        Left . Text.unpack $ key <> ": postgresql requires spar.yaml: postgresql to be set"
  location -> migrationToPostgresqlUnsupported key location

validateScimStoresOrThrow :: Opts -> IO ()
validateScimStoresOrThrow = either (throwIO . ErrorCall) pure . validateScimStores

-- | Throws an exception if no config file is found.
getOpts :: IO Opts
getOpts = do
  let desc = "Spar - SSO Service"
  readOptsFile
    =<< execParser (info (helper <*> cliOptsParser) (header desc <> fullDesc))

-- | This should not leave this module.  It is only for callling 'sparResponseURI' before the 'Spar'
-- monad is fully initialized.
newtype WithConfig a = WithConfig (Reader Opts a)
  deriving (Functor, Applicative, Monad)

instance SAML.HasConfig WithConfig where
  getConfig = WithConfig $ asks saml

-- | Accept config file location as cli option.
--
-- FUTUREWORK: it would be nicer for the Parser to return the contents of the file, and return an
-- error that explains the cli options if it doesn't succeed.
cliOptsParser :: Parser FilePath
cliOptsParser =
  strOption $
    long "config-file"
      <> short 'c'
      <> help "Spar application config to load"
      <> showDefault
      <> value defaultSparPath
  where
    defaultSparPath = "/etc/wire/spar/conf/spar.yaml"

readOptsFile :: FilePath -> IO Opts
readOptsFile path =
  either err1 pure =<< Yaml.decodeFileEither path
  where
    err1 = throwIO . ErrorCall . ("no or bad config file: " <>) . show
