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
module Testlib.PG (execSql, execSqlExpectingError) where

import Control.Exception (try)
import qualified Data.ByteString.Lazy as BS
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process
import Testlib.Prelude

-- | Execute a SQL statement against the given backend's galley Postgres
-- database by spawning @psql@ with the connection parameters read from
-- galley's configuration. Dynamic backends share the static Postgres server
-- and differ only in @postgresql.dbname@, which is taken from the backend
-- resource. The optional top-level @postgresqlPassword@ secret file takes
-- precedence over the optional inline @postgresql.password@ value — same
-- precedence as galley (see 'lookupPassword' for the accepted file formats).
-- Fails if @psql@ exits non-zero.
execSql :: (HasCallStack) => BackendResource -> Text -> App ()
execSql resource sql =
  tryExecSql resource sql >>= \case
    Right () -> pure ()
    Left err -> failApp $ "psql failed running: " <> T.unpack sql <> "\n" <> err

-- | Run a statement that must fail with an error mentioning the given text
-- (e.g. a constraint name), so tests can assert on expected database errors.
execSqlExpectingError :: (HasCallStack) => BackendResource -> String -> Text -> App ()
execSqlExpectingError resource needle sql =
  tryExecSql resource sql >>= \case
    Right () -> assertFailure ("statement unexpectedly succeeded: " <> T.unpack sql)
    Left err -> assertBool ("expected " <> show needle <> " in: " <> err) (needle `isInfixOf` err)

-- | Like 'execSql', but returns @psql@'s standard error output as 'Left'
-- when the statement fails instead of failing the test.
tryExecSql :: (HasCallStack) => BackendResource -> Text -> App (Either String ())
tryExecSql resource sql = do
  cfg <- readServiceConfig Galley
  host <- cfgStr cfg "postgresql.host"
  port <- cfgStr cfg "postgresql.port"
  let dbname = resource.berPostgresqlDBName
  user <- cfgStr cfg "postgresql.user"
  mPassword <- lookupPassword cfg
  baseEnv <- liftIO getEnvironment
  let cp =
        ( proc
            "psql"
            ["-w", "-h", host, "-p", port, "-d", dbname, "-U", user, "-v", "ON_ERROR_STOP=1", "-c", T.unpack sql]
        )
          { env = Just (maybe baseEnv (\pw -> ("PGPASSWORD", pw) : filter ((/= "PGPASSWORD") . fst) baseEnv) mPassword)
          }
  (exitCode, _out, err) <- liftIO $ readCreateProcessWithExitCode cp ""
  pure $ case exitCode of
    ExitSuccess -> Right ()
    ExitFailure code -> Left ("psql exited with " <> show code <> ": " <> err)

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
      _ -> failApp ("Testlib.PG.execSql: config key " <> show k <> " of galley is missing or not a scalar")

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
    scalarFail k = failApp ("Testlib.PG.execSql: config key " <> show k <> " of galley is missing or not a scalar")
