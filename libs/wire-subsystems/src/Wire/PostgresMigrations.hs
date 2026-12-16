{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fforce-recomp #-}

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

module Wire.PostgresMigrations where

import Control.Exception
import Data.FileEmbed
import Data.Hashable qualified as Hashable
import Data.Set qualified as Set
import Data.Text.Encoding qualified as Text
import Hasql.Migration
import Hasql.Pool
import Hasql.Session
import Hasql.Session qualified as Session
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Hasql.Transaction.Sessions
import Imports
import System.Logger (Logger)
import System.Logger qualified as Log
import UnliftIO.Retry

allMigrations :: [MigrationCommand]
allMigrations = map (\(name, contentBS) -> MigrationScript name (Text.decodeUtf8 contentBS)) $(makeRelativeToProject "postgres-migrations" >>= embedDir)

-- | Scripts which cannot be run in a transaction
nonTransactionMigrations :: Set ScriptName
nonTransactionMigrations =
  Set.fromList
    [ "20260428072649-create-conv-parent-index.sql",
      "20260708090000-meetings-recurrence-eff-end-index.sql",
      "20260708100000-meetings-end-time-nonrecurring-index.sql",
      "20261020124413-create-scim-user-index.sql",
      "20261022130000-create-pending-scim-user-index.sql"
    ]

data PostgresMigrationError
  = PostgresMigrationError MigrationError
  | PostgresMigrationUsageError UsageError
  deriving (Show)

instance Exception PostgresMigrationError

runAllMigrations :: Pool -> Logger -> IO ()
runAllMigrations pool logger = do
  -- Several services bootstrap the same schema concurrently. Take the lock
  -- before opening any transaction so each runner sees committed migrations,
  -- including creation of schema_migrations itself.
  let session = withLock "wire-postgres-migrations" $ do
        Log.info logger $ Log.msg (Log.val "Running migrations")
        forM_ (MigrationInitialization : allMigrations) $ \migrationCmd -> do
          mErr <-
            case migrationScriptName migrationCmd of
              (Just name)
                | name `Set.member` nonTransactionMigrations ->
                    -- Locking the migration makes sure that only one process is
                    -- running this migration at a time. Without this `CREATE
                    -- INDEX CONCURRENTLY` can deadlock with other processes
                    -- causing a silent failure.
                    withLock name $ runMigrationWithoutTransactions migrationCmd
              _ ->
                transaction Serializable Write $ runMigration migrationCmd

          case mErr of
            Nothing -> pure ()
            Just err -> throw $ PostgresMigrationError err
        Log.info logger $ Log.msg (Log.val "Migrations completed successfully")

  either (throwIO . PostgresMigrationUsageError) pure =<< use pool session
  unschedulePgCronJobs pool logger
  where
    -- We must use `try` instead of blocking on the lock because running `CREATE
    -- INDEX CONCURRENTLY` requires all transactions to be complete and blocking
    -- on the lock causes an implicit transaction to be blocked, which means we
    -- would end up in a deadlock.
    tryLockNonTransactionMigration :: Hasql.Statement Int64 Bool
    tryLockNonTransactionMigration =
      [singletonStatement|SELECT (pg_try_advisory_lock($1 :: bigint) :: bool)|]

    unlockNonTransactionMigration :: Hasql.Statement Int64 ()
    unlockNonTransactionMigration =
      [resultlessStatement|SELECT (1 :: integer) FROM (SELECT pg_advisory_unlock($1 :: bigint)) AS t|]

    -- We don't have to use 'bracket' here because failing in the session should
    -- cause the session to drop and any acquired locks get automatically
    -- released.
    withLock :: ScriptName -> Session a -> Session a
    withLock name migration = do
      let lockId = fromIntegral $ Hashable.hash name

      -- Stagger simultaneous service starts without adding a second per waiter.
      let backoff = capDelay 250_000 (fullJitterBackoff 20_000)
      void . retrying backoff (const $ pure . not) $ \_ ->
        Session.statement lockId tryLockNonTransactionMigration

      migRes <- migration

      Session.statement lockId unlockNonTransactionMigration

      pure migRes

-- | pg_cron jobs that earlier releases scheduled in SQL migrations and that
-- background-worker now runs: @expire-user-cookies@ (from
-- @20261110121000-user-cookies-ttl-cleanup.sql@, whose indexes stay in use)
-- and @expire-oauth-auth-code@ (from
-- @20261127110318-oauth-auth-code-ttl-cleanup.sql@). They are unscheduled
-- from Haskell, not a PL/pgSQL block (see AGENTS.md).
obsoletePgCronJobs :: [Text]
obsoletePgCronJobs = ["expire-user-cookies", "expire-oauth-auth-code"]

-- | Remove the jobs of 'obsoletePgCronJobs' scheduled by the migrating role in
-- this database; jobs of other roles or of other databases sharing the pg_cron
-- cluster are left alone. Runs on every boot after the migrations and is a
-- no-op once the jobs are gone. A leftover job only duplicates the work of its
-- background-worker counterpart, so a failure is logged and never fails the
-- boot.
unschedulePgCronJobs :: Pool -> Logger -> IO ()
unschedulePgCronJobs pool logger =
  either warn pure =<< use pool session
  where
    session = do
      pgCronInstalled <- Session.statement () pgCronInstalledStatement
      when pgCronInstalled $ forM_ obsoletePgCronJobs $ \job -> do
        removed <- Session.statement job unschedulePgCronJobStatement
        when (removed > 0) $
          Log.info logger $
            Log.msg (Log.val "Unscheduled obsolete pg_cron job")
              . Log.field "job" job
              . Log.field "removed" removed
    warn :: UsageError -> IO ()
    warn err =
      Log.warn logger $
        Log.msg (Log.val "could not unschedule obsolete pg_cron jobs")
          . Log.field "error" (show err)

    pgCronInstalledStatement :: Hasql.Statement () Bool
    pgCronInstalledStatement =
      [singletonStatement|SELECT EXISTS (SELECT 1 FROM pg_extension WHERE extname = 'pg_cron') :: bool|]

    -- @cron.unschedule@ rather than a delete on @cron.job@: pg_cron only grants
    -- the application role SELECT on that table. Selects nothing (and removes
    -- nothing) when the job is already gone; the number of rows is the number
    -- of jobs removed. A SELECT yields rows, not an affected-row count, so the
    -- rows are decoded and counted ('rowsAffectedStatement' would fail).
    unschedulePgCronJobStatement :: Hasql.Statement Text Int
    unschedulePgCronJobStatement =
      length
        <$> [vectorStatement|SELECT cron.unschedule(jobid) :: bool FROM cron.job
                               WHERE jobname = ($1 :: text) AND username = current_user AND database = current_database()|]

migrationName :: MigrationCommand -> (Log.Msg -> Log.Msg)
migrationName = \case
  MigrationInitialization -> Log.field "migration" ("Initialize Migration Schema" :: ByteString)
  MigrationScript name _ -> Log.field "migration" name
  MigrationValidation cmd -> Log.field "type" ("validation" :: ByteString) . migrationName cmd

migrationScriptName :: MigrationCommand -> Maybe ScriptName
migrationScriptName = \case
  MigrationScript name _ -> Just name
  MigrationInitialization -> Nothing
  MigrationValidation _ -> Nothing

-- | Only to be used to reset the development DB
resetSchema :: Pool -> Logger -> IO ()
resetSchema pool logger = do
  Log.warn logger $ Log.msg (Log.val "resetting postgres schema")
  let session = do
        script "DROP SCHEMA IF EXISTS public CASCADE"
        script "CREATE SCHEMA IF NOT EXISTS public"
  either (throwIO . PostgresMigrationUsageError) pure =<< use pool session
