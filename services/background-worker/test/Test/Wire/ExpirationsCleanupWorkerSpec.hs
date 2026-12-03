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
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports
import Test.Hspec
import Test.QuickCheck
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

-- | Synthetic libpq-style connection failure text carrying the details that
-- must never reach logs or Arbiter's stored error.
connectionDetails :: [Text]
connectionDetails = ["db.internal.example", "10.1.2.3", "5432", "wire-user", "wire-db"]

-- | Every kind of pool usage error, each embedding the given text wherever
-- the underlying error carries free-form text.
usageErrorsWith :: Text -> [Pool.UsageError]
usageErrorsWith details =
  [ Pool.AcquisitionTimeoutUsageError,
    Pool.ConnectionError (HasqlErrors.NetworkingConnectionError details),
    Pool.ConnectionError (HasqlErrors.AuthenticationConnectionError details),
    Pool.ConnectionError (HasqlErrors.CompatibilityConnectionError details),
    Pool.ConnectionError (HasqlErrors.OtherConnectionError details),
    Pool.SessionError (HasqlErrors.ConnectionSessionError details),
    Pool.SessionError (HasqlErrors.DriverSessionError details),
    Pool.SessionError (HasqlErrors.ScriptSessionError details (serverError "57P01" details)),
    Pool.SessionError (statementError (HasqlErrors.ServerStatementError (serverError "23505" details))),
    Pool.SessionError (statementError (HasqlErrors.ServerStatementError (serverError details details))),
    Pool.SessionError (statementError (HasqlErrors.UnexpectedResultStatementError details))
  ]
  where
    serverError code msg = HasqlErrors.ServerError code msg (Just msg) (Just msg) Nothing
    statementError = HasqlErrors.StatementSessionError 1 0 details [details] True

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
  describe "database errors" $ do
    let connectionError =
          "connection to server at \"db.internal.example\" (10.1.2.3), port 5432 failed: "
            <> "FATAL: password authentication failed for user \"wire-user\" (database \"wire-db\")"
        message = cleanupFailedMessage . usageErrorFailure
    it "renders connection errors without connection details"
      $ for_
        [ Pool.ConnectionError (HasqlErrors.NetworkingConnectionError connectionError),
          Pool.ConnectionError (HasqlErrors.AuthenticationConnectionError connectionError),
          Pool.SessionError (HasqlErrors.ConnectionSessionError connectionError)
        ]
      $ \err -> do
        message err `shouldBe` "expirations cleanup failed: connection error"
        filter (`T.isInfixOf` message err) connectionDetails `shouldBe` []
    it "keeps only a well-formed SQLSTATE of server errors" $ do
      map (renderCleanupFailure . usageErrorFailure) (usageErrorsWith "x")
        `shouldBe` [ "connection pool acquisition timeout",
                     "connection error",
                     "connection error",
                     "connection error",
                     "connection error",
                     "connection error",
                     "session error",
                     "session error (SQLSTATE 57P01)",
                     "session error (SQLSTATE 23505)",
                     "session error",
                     "session error"
                   ]
    it "never renders the text of the underlying error" $
      property $
        forAll (T.pack <$> resize 32 (listOf (elements (['a' .. 'z'] <> ['0' .. '9'] <> " =@:/\"")))) $ \noise ->
          let details = "SECRET" <> noise
           in conjoin
                [ counterexample (T.unpack rendered) $ not ("SECRET" `T.isInfixOf` rendered)
                | err <- usageErrorsWith details,
                  let rendered = message err
                ]
  describe "cron jobs" $ do
    it "have unique names" $
      let names = map expirationsJobName [minBound .. maxBound :: ExpirationsJobPayload]
       in nub names `shouldBe` names
