{-# OPTIONS_GHC -Wno-deprecations #-}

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

import Data.Text qualified as T
import Data.Text.IO qualified as T
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports
import System.Logger qualified as Log
import Test.Hspec
import UnliftIO.Exception (tryAny)
import UnliftIO.Temporary (withSystemTempDirectory)
import Wire.ExpirationsCleanupWorker

-- | Run 'runCleanupWith' with a logger writing to a temporary file and return
-- what it logged and the exception it threw, if any.
runCleanupLogged :: IO (Either Pool.UsageError Int64) -> IO (Text, Either SomeException ())
runCleanupLogged deleteExpired =
  withSystemTempDirectory "expirations-cleanup" $ \dir -> do
    let logFile = dir <> "/log"
    logger <- Log.new (Log.setOutput (Log.Path logFile) Log.defSettings)
    result <- tryAny $ runCleanupWith logger (minBound :: ExpirationsJob) deleteExpired
    Log.close logger
    logged <- T.readFile logFile
    pure (logged, result)

spec :: Spec
spec = describe "ExpirationsCleanupWorker" $ do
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
    it "have valid schedules" $
      for_ [minBound .. maxBound :: ExpirationsJob] $ \job ->
        isRight (expirationsCronJob job) `shouldBe` True
    -- Cron job names must be unique across all queues, as Arbiter keys cron
    -- schedules by name.
    it "have unique names across queues" $
      let names = "meetings-cleanup" : map expirationsJobName [minBound .. maxBound :: ExpirationsJob]
       in nub names `shouldBe` names

  describe "expirationsJobForGroupKey" $ do
    it "recognizes the group key of every cron job" $
      for_ [minBound .. maxBound :: ExpirationsJob] $ \job ->
        expirationsJobForGroupKey (expirationsJobName job) `shouldBe` Just job
    it "rejects an unknown or missing group key" $ do
      expirationsJobForGroupKey "expire-nothing" `shouldBe` Nothing
      expirationsJobForGroupKey mempty `shouldBe` Nothing
