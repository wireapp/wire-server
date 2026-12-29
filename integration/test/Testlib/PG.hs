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

-- | Helpers for executing raw SQL against the galley Postgres database from
-- integration tests (via the @psql@ binary).
module Testlib.PG (execSql, execSqlExpectingError, tableExists, withPostgresConnection) where

-- Imports only low-level Testlib modules (not "Testlib.Prelude") so that
-- "Testlib.ModService" can use this module without an import cycle.
import Control.Exception (IOException, try)
import Control.Monad (unless, when)
import qualified Control.Monad.Catch as Catch
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), eitherDecode)
import qualified Data.ByteString.Lazy as BS
import Data.Char (isAsciiLower, isDigit)
import Data.List (isInfixOf)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import GHC.Stack (HasCallStack)
import qualified Hasql.Connection as Hasql
import qualified Hasql.Connection.Settings as HasqlSettings
import qualified Pqi.Ffi as Pqi
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process
import Testlib.App (failApp, readServiceConfig)
import Testlib.JSON (lookupField)
import Testlib.Types
import Text.Read (readMaybe)
import Prelude

-- | Open a dedicated connection using the given service's PostgreSQL settings.
withPostgresConnection :: (HasCallStack) => BackendResource -> Service -> (Hasql.Connection -> App a) -> App a
withPostgresConnection resource service action = do
  cfg <- readServiceConfig service
  host <- cfgStr cfg "postgresql.host"
  portText <- cfgStr cfg "postgresql.port"
  port <- maybe (failApp "Invalid PostgreSQL port") pure (readMaybe portText)
  user <- cfgStr cfg "postgresql.user"
  password <- lookupPassword cfg
  let settings =
        HasqlSettings.hostAndPort (T.pack host) port
          <> HasqlSettings.user (T.pack user)
          <> HasqlSettings.dbname (T.pack resource.berPostgresqlDBName)
          <> foldMap (HasqlSettings.password . T.pack) password
      acquire = do
        result <- liftIO $ Hasql.acquire Pqi.adapter settings
        either (const (failApp "Could not open PostgreSQL test connection")) pure result
  Catch.bracket acquire (liftIO . Hasql.release) action

-- | Execute a SQL statement against the given backend's galley Postgres
-- database by spawning @psql@ with the connection parameters read from
-- galley's configuration. Dynamic backends share the static Postgres server
-- and differ only in @postgresql.dbname@, which is taken from the backend
-- resource. The optional top-level @postgresqlPassword@ secret file takes
-- precedence over the optional inline @postgresql.password@ value — same
-- precedence as galley (see 'lookupPassword' for the accepted file formats).
-- Fails if @psql@ exits non-zero.
execSql :: (HasCallStack) => BackendResource -> Text -> App ()
execSql resource sql = do
  cp <- psqlProcess resource [] sql
  (_, _, _, ph) <- liftIO $ createProcess cp
  exitCode <- liftIO $ waitForProcess ph
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure code ->
      failApp $
        "psql failed (exit "
          <> show code
          <> ") running: "
          <> T.unpack sql

-- | Whether a table exists in the given backend's Postgres database. The
-- table name is interpolated into the query, so only lower-case ASCII
-- letters, digits and underscores are accepted; anything else fails the test.
tableExists :: (HasCallStack) => BackendResource -> Text -> App Bool
tableExists resource table = do
  unless (isPlainIdentifier table) $
    failApp ("Testlib.PG.tableExists: invalid table name " <> show table)
  let sql = T.pack "SELECT to_regclass('" <> table <> T.pack "') IS NOT NULL"
  cp <- psqlProcess resource ["-t", "-A"] sql
  (exitCode, out, err) <- liftIO $ readCreateProcessWithExitCode cp ""
  case exitCode of
    ExitSuccess -> pure (T.strip (T.pack out) == T.pack "t")
    ExitFailure code ->
      failApp $
        "psql failed (exit "
          <> show code
          <> ") running: "
          <> T.unpack sql
          <> "\n"
          <> err
  where
    isPlainIdentifier t =
      not (T.null t) && T.all (\c -> isAsciiLower c || isDigit c || c == '_') t

-- | Run a statement that must fail with an error mentioning the given text
-- (e.g. a constraint name), so tests can assert on expected database errors.
execSqlExpectingError :: (HasCallStack) => BackendResource -> String -> Text -> App ()
execSqlExpectingError resource needle sql = do
  cp <- psqlProcess resource [] sql
  (exitCode, _out, err) <- liftIO $ readCreateProcessWithExitCode cp ""
  case exitCode of
    ExitSuccess -> failApp $ "statement unexpectedly succeeded: " <> T.unpack sql
    ExitFailure code ->
      unless (needle `isInfixOf` err) $
        failApp $
          "expected "
            <> show needle
            <> " in the error of psql (exit "
            <> show code
            <> "): "
            <> err

-- | The @psql@ process for running @sql@ against the backend's database, with
-- the given extra command line flags.
psqlProcess :: (HasCallStack) => BackendResource -> [String] -> Text -> App CreateProcess
psqlProcess resource extraArgs sql = do
  cfg <- readServiceConfig Galley
  host <- cfgStr cfg "postgresql.host"
  port <- cfgStr cfg "postgresql.port"
  let dbname = resource.berPostgresqlDBName
  user <- cfgStr cfg "postgresql.user"
  mPassword <- lookupPassword cfg
  baseEnv <- liftIO getEnvironment
  pure
    ( proc
        "psql"
        (["-w", "-h", host, "-p", port, "-d", dbname, "-U", user, "-v", "ON_ERROR_STOP=1"] <> extraArgs <> ["-c", T.unpack sql])
    )
      { env = Just (maybe baseEnv (\pw -> ("PGPASSWORD", pw) : filter ((/= "PGPASSWORD") . fst) baseEnv) mPassword)
      }

-- | Resolve the DB password: the @postgresqlPassword@ secret file wins over
-- the inline @postgresql.password@ value. The file is expected to hold a
-- JSON-encoded string (as consumed by galley itself); if it is not valid
-- JSON, its raw (trimmed) content is used as the password. A configured but
-- unreadable file is a hard error.
lookupPassword :: (HasCallStack) => Value -> App (Maybe String)
lookupPassword cfg =
  lookupField cfg "postgresqlPassword" >>= \case
    Just pathVal -> do
      path <- requireScalar "postgresqlPassword" pathVal
      contents <- liftIO (try (BS.readFile path)) >>= either (\e -> failApp ("Testlib.PG.execSql: cannot read postgresqlPassword file " <> path <> ": " <> show (e :: IOException))) pure
      case eitherDecode contents of
        Right pw -> pure (Just pw)
        -- Secret files rendered by the helm charts (e.g. from a plain-text
        -- @secrets.pgPassword@ value) hold the raw password rather than a
        -- JSON string; accept the raw content as a fallback.
        Left _ -> do
          let raw = T.unpack (T.strip (decodeUtf8 (BS.toStrict contents)))
          when (null raw) $ failApp ("Testlib.PG.execSql: postgresqlPassword file " <> path <> " is empty")
          pure (Just raw)
    Nothing ->
      lookupField cfg "postgresql.password" >>= \case
        Just (String t) -> pure (Just (T.unpack t))
        Nothing -> pure Nothing
        Just v -> Just <$> requireScalar "postgresql.password" v
  where
    requireScalar k v = case v of
      String t -> pure (T.unpack t)
      _ -> failApp ("PostgreSQL config key " <> show k <> " is missing or not a scalar")

-- | Read a scalar (string or integer) config value.
cfgStr :: (HasCallStack) => Value -> String -> App String
cfgStr cfg key = do
  mv <- lookupField cfg key
  case mv of
    Just (String t) -> pure (T.unpack t)
    Just (Number n) -> case toBoundedInteger n of
      Just (i :: Int) -> pure (show i)
      Nothing -> scalarFail key
    _ -> scalarFail key
  where
    scalarFail k = failApp ("PostgreSQL config key " <> show k <> " is missing or not a scalar")
