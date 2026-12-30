module Test.Migration.Util where

import Control.Applicative
import Control.Concurrent (threadDelay)
import Control.Monad.Reader
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Stack
import SetupHelpers hiding (deleteUser)
import Testlib.Prelude
import Text.Regex.TDFA ((=~))

waitForMigration :: (HasCallStack) => String -> String -> App ()
waitForMigration domain name = do
  metrics <-
    getMetrics domain BackgroundWorker `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 200
      pure $ Text.decodeUtf8 resp.body
  let (_, _, _, finishedMatches) :: (Text, Text, Text, [Text]) = (metrics =~ Text.pack (name <> "\\ ([0-9]+\\.[0-9]+)$"))
  when (finishedMatches /= [Text.pack "1.0"]) $ do
    liftIO $ threadDelay 100_000
    waitForMigration domain name

-- | Retry a request on transient errors, bounded by a cumulative cap so
-- genuine failures still surface.
--
-- Retryable statuses:
-- * 500 — transient server errors under load: during the user-migration phase
--   the background worker holds per-user Postgres advisory locks and brig's
--   dual Cassandra/Postgres reads time out acquiring their shared locks; spar
--   rethrows such brig errors on SCIM reads. Also covers spar-side Cassandra
--   timeouts under burst load.
-- * 422 — observed transiently during migration test runs.
-- * 521 / 525 / 533 — federation cold-start errors when a freshly
--   (re)started dynamic backend is hit with a parallel fan-out (connection
--   refused, SSL, unreachable / unexpected federation response).
--
-- Safe to wrap unconditionally only for idempotent reads — a retried mutation
-- can duplicate effects. Test.Migration.Conversation deliberately also wraps
-- federation-facing mutations (conversation create, membership changes)
-- during migration cold-start, where the transient 521/525/533 window would
-- otherwise flake.
retryTransient :: App Response -> App Response
retryTransient action = go (0 :: Int) (100_000 :: Int)
  where
    go spent delay = do
      resp <- action
      if resp.status `elem` [500, 422, 521, 525, 533] && spent < maxCumulative
        then do
          liftIO $ threadDelay delay
          go (spent + delay) (min 2_000_000 (delay * 2))
        else pure resp
    maxCumulative = 30_000_000
