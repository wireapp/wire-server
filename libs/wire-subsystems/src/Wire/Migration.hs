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

module Wire.Migration where

import Cassandra
import Cassandra.Settings
import Data.Aeson
import Data.Conduit
import Data.Conduit.Internal (zipSources)
import Data.Conduit.List qualified as C
import Data.IORef qualified as IORef
import Data.Misc
import Data.Text qualified as T
import Data.Time
import GHC.Generics (Generically (..))
import Hasql.Pool qualified as Hasql
import Imports
import Polysemy
import Polysemy.Async
import Polysemy.AtomicState
import Polysemy.Conc hiding (timeout_)
import Polysemy.Conc qualified as Conc
import Polysemy.Error
import Polysemy.Input
import Polysemy.Resource
import Polysemy.Time
import Polysemy.TinyLog
import Prometheus qualified
import System.Logger qualified as Log
import UnliftIO qualified
import Wire.MigrationLock
import Wire.Postgres (PGConstraints, redactUsageError)
import Wire.Util (embedClient)

data MigrationOptions = MigrationOptions
  { pageSize :: Int32,
    parallelism :: Int,
    -- Required timeout for a single migration attempt after it has acquired
    -- the migration lock.
    timeout :: Duration
  }
  deriving (Show, Eq, Generic)
  deriving (FromJSON) via Generically MigrationOptions

data MigrationTimedOut = MigrationTimedOut Text Duration
  deriving stock (Show)

instance Exception MigrationTimedOut

migrationLoop ::
  Log.Logger ->
  ByteString ->
  Prometheus.Counter ->
  Prometheus.Counter ->
  (Sem r () -> IO (Int, a)) ->
  ConduitT () Void (Sem r) () ->
  IO ()
migrationLoop logger name migFinished migFailed interpreter migration = do
  go 0 `UnliftIO.catch` handleIOError
  where
    handleIOError :: SomeException -> IO ()
    handleIOError exc = do
      Prometheus.incCounter migFailed
      Log.err logger $
        Log.msg (Log.val "migration failed, it won't restart unless the background-worker is restarted.")
          . Log.field "migration" name
          . Log.field "error" (renderMigrationException exc)
      UnliftIO.throwIO exc

    go :: Int -> IO ()
    go nIter = do
      runMigration >>= \case
        0 -> do
          Log.info logger $
            Log.msg (Log.val "finished migration")
              . Log.field "attempt" nIter
              . Log.field "migration" name
          Prometheus.incCounter migFinished
        n -> do
          let retryDelay = migrationRetryDelayMicros nIter
          Log.info logger $
            Log.msg (Log.val "finished migration with errors")
              . Log.field "migration" name
              . Log.field "errors" n
              . Log.field "attempt" nIter
              . Log.field "retryDelayMs" (retryDelay `div` 1000)
          threadDelay retryDelay
          go (nIter + 1)

    runMigration :: IO Int
    runMigration =
      fmap fst
        . interpreter
        $ runConduit migration

renderMigrationException :: SomeException -> String
renderMigrationException exc = case UnliftIO.fromException exc of
  Just (ParseError _reason) -> "failed to parse a Cassandra response"
  Just (SerialiseError _reason) -> "failed to serialise a Cassandra request"
  Just (UnexpectedResponse _host _response) -> "unexpected Cassandra response"
  Just (UnexpectedQueryId _) -> displayException exc
  Just (UnsupportedCompression _ _) -> displayException exc
  Nothing -> displayException exc

-- | Exponential backoff between runs with errors: starts at 0.5 seconds, capped
-- at 5 minutes.
migrationRetryDelayMicros :: Int -> Int
migrationRetryDelayMicros attempt = min 300_000_000 (500_000 * 2 ^ min 10 attempt)

logRetrievedPage :: (Member TinyLog r) => Int32 -> (a -> b) -> ConduitM (Int32, [a]) [b] (Sem r) ()
logRetrievedPage pageSize toRow =
  C.mapM
    ( \(i, rows) -> do
        let estimatedRowsSoFar = (i - 1) * pageSize + fromIntegral (length rows)
        info $ Log.msg (Log.val "retrieved page") . Log.field "estimatedRowsSoFar" estimatedRowsSoFar
        pure $ map toRow rows
    )

withCount :: (Monad m) => ConduitM () [a] m () -> ConduitM () (Int32, [a]) m ()
withCount = zipSources (C.sourceList [1 ..])

paginateSem ::
  forall a b q r.
  ( Tuple a,
    Tuple b,
    RunQ q,
    Member (Input ClientState) r,
    Member TinyLog r,
    Member (Embed IO) r
  ) =>
  q R a b ->
  QueryParams a ->
  RetrySettings ->
  ConduitT () [b] (Sem r) ()
paginateSem q p r = do
  go =<< lift getFirstPage
  where
    go page = do
      lift $ info $ Log.msg (Log.val "got a page")
      unless (null (result page)) $
        yield (result page)
      when (hasMore page) $
        go =<< lift (getNextPage page)

    getFirstPage :: Sem r (Page b)
    getFirstPage = do
      client <- input
      embedClient client $ retry r (paginate q p)

    getNextPage :: Page b -> Sem r (Page b)
    getNextPage page = do
      client <- input
      embedClient client $ retry r (nextPage page)

handleErrors ::
  forall r.
  ( Member (AtomicState Int) r,
    Member TinyLog r
  ) =>
  ByteString ->
  (Sem (Error Hasql.UsageError : r) ()) ->
  Sem r ()
handleErrors key action = do
  eithErr <- runError action
  case eithErr of
    Right _ -> pure ()
    Left e -> do
      warn $
        Log.msg (Log.val "error occurred during migration")
          . Log.field "key" (show key)
          . Log.field "error" (redactUsageError e)
      atomicModify (+ 1)

handleLockAndDBErrors ::
  ( Member (AtomicState Int) r,
    Member TinyLog r
  ) =>
  ByteString ->
  (Sem (Error MigrationLockError : Error Hasql.UsageError : r) ()) ->
  Sem r ()
handleLockAndDBErrors key action = do
  eithErr <- runError (runError action)
  case eithErr of
    Right (Right _) -> pure ()
    Right (Left e) -> logError (T.pack (show e))
    Left e -> logError (redactUsageError e)
  where
    logError e = do
      warn $
        Log.msg (Log.val "error occurred during migration")
          . Log.field "key" (show key)
          . Log.field "error" e
      atomicModify (+ 1)

withExclusiveMigrationLockAndTimeout ::
  forall x r.
  ( PGConstraints r,
    Member TinyLog r,
    Member Async r,
    Member (Error MigrationLockError) r,
    Member Race r,
    Member Resource r,
    MigrationLockable x
  ) =>
  Duration ->
  Prometheus.Vector Text Prometheus.Histogram ->
  [x] ->
  Sem (Error MigrationLockError : r) () ->
  Sem r ()
withExclusiveMigrationLockAndTimeout timeout_ migDuration xs action = do
  outcomeRef <- liftIO $ IORef.newIORef @Text "error"
  bracket
    (liftIO getCurrentTime)
    (observeDuration migDuration outcomeRef)
    ( const do
        result <-
          runError $
            withMigrationLocks LockExclusive (Seconds 10) xs $ do
              timeoutResult <- Conc.timeout handleTimeout timeout_ action
              case timeoutResult of
                Left () -> do
                  markOutcome outcomeRef "timeout"
                  -- this aborts the whole migration process
                  liftIO . UnliftIO.throwIO $ MigrationTimedOut lockables timeout_
                Right () -> do
                  markOutcome outcomeRef "success"

        case result of
          Left TimedOutAcquiringLock -> do
            markOutcome outcomeRef "lock_timeout"
            throw TimedOutAcquiringLock
          Right () -> pure ()
    )
  where
    handleTimeout = do
      err $
        Log.msg (Log.val (lockScope @x <> " migrations timed out"))
          . Log.field "ids" lockables
          . Log.field "timeout" (show timeout_)

    lockables = T.intercalate ", " (toText <$> xs)

    markOutcome ref outcome = liftIO $ IORef.writeIORef ref outcome

    observeDuration metric outcomeRef start = do
      outcome <- liftIO $ IORef.readIORef outcomeRef
      end <- liftIO getCurrentTime
      liftIO $ Prometheus.withLabel metric outcome (`Prometheus.observe` realToFrac (diffUTCTime end start))
