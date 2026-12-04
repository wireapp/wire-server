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

module Test.Wire.ExpirationsCleanupWorkerSpec (spec) where

import Control.Monad.Trans.State.Strict (State, runState, state)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports
import System.Logger qualified as Log
import Test.Hspec
import Test.QuickCheck
import UnliftIO.Exception (tryAny)
import UnliftIO.Temporary (withSystemTempDirectory)
import Wire.API.Jobs (ExpirationsJobPayload)
import Wire.ExpirationsCleanupWorker

-- | Simulate a table with the given number of expired rows: each batch deletes
-- up to the requested number of rows. The state is (rows left, batches run).
deleteFromTable :: Int32 -> State (Int64, Int) Int64
deleteFromTable n = state $ \(left, calls) ->
  let !deleted = min left (fromIntegral n)
      !left' = left - deleted
      !calls' = calls + 1
   in (deleted, (left', calls'))

-- | Run 'runCleanupWith' with a logger writing to a temporary file and return
-- what it logged and the exception it threw, if any.
runCleanupLogged :: IO (Either Pool.UsageError Int64) -> IO (Text, Either SomeException ())
runCleanupLogged deleteExpired =
  withSystemTempDirectory "expirations-cleanup" $ \dir -> do
    let logFile = dir <> "/log"
    logger <- Log.new (Log.setOutput (Log.Path logFile) Log.defSettings)
    result <- tryAny $ runCleanupWith logger (minBound :: ExpirationsJobPayload) deleteExpired
    Log.close logger
    logged <- T.readFile logFile
    pure (logged, result)

spec :: Spec
spec = describe "ExpirationsCleanupWorker" $ do
  describe "deleteInBatches" $ do
    it "deletes every expired row with the minimal number of batches" $
      -- Bounded generators: at large QuickCheck sizes 'Int64' values span
      -- the whole range, which would mean billions of simulated batches.
      property $
        forAll ((,) <$> chooseInt64 (0, 100_000) <*> (fromIntegral <$> chooseInt (1, 1_000))) $ \(expired, batch) ->
          let (deletedTotal, (left, calls)) = runState (deleteInBatches batch deleteFromTable) (expired, 0)
           in deletedTotal === expired
                .&&. left === 0
                .&&. calls === fromIntegral (expired `div` fromIntegral batch + 1)
    it "does nothing for a non-positive batch size" $
      property $
        forAll ((,) <$> chooseInt64 (0, 100_000) <*> (fromIntegral <$> chooseInt (0, 1_000))) $ \(expired, batch :: Int32) ->
          runState (deleteInBatches (negate batch) deleteFromTable) (expired, 0)
            === (0, (expired, 0))
  describe "runCleanupWith" $ do
    it "logs and throws only the category of a failed delete" $ do
      let connectionError =
            "connection to server at \"db.internal.example\" (10.1.2.3), port 5432 failed: "
              <> "FATAL: password authentication failed for user \"wire-user\" (database \"wire-db\")"
      (logged, result) <-
        runCleanupLogged . pure . Left $
          Pool.ConnectionError (HasqlErrors.AuthenticationConnectionError connectionError)
      -- GHC appends the (here empty) exception context after a newline.
      either (Just . T.strip . T.pack . displayException) (const Nothing) result
        `shouldBe` Just "expirations cleanup failed: connection error"
      either (Just . ("Retryable" `isPrefixOf`) . show) (const Nothing) result
        `shouldBe` Just True
      logged `shouldSatisfy` T.isInfixOf "Failed to delete expired rows"
      logged `shouldSatisfy` T.isInfixOf "connection error"
      filter (`T.isInfixOf` logged) ["db.internal.example", "10.1.2.3", "5432", "wire-user", "wire-db"]
        `shouldBe` []
    it "logs the number of deleted rows of a successful run" $ do
      (logged, result) <- runCleanupLogged (pure (Right 42))
      either (Just . displayException) (const Nothing) result `shouldBe` Nothing
      logged `shouldSatisfy` T.isInfixOf "Deleted expired rows"
      logged `shouldSatisfy` T.isInfixOf "42"
  describe "cron jobs" $ do
    it "have unique names" $
      let names = map expirationsJobName [minBound .. maxBound :: ExpirationsJobPayload]
       in nub names `shouldBe` names
