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

module Test.Wire.UsageErrorRedactionSpec (spec) where

import Data.Id (RequestId (..))
import Data.Text qualified as T
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports
import Polysemy.Error (throw)
import Test.Hspec
import Test.QuickCheck
import Test.Wire.Util (testEnv)
import Wire.Effects (runBackgroundWorkerEffects)
import Wire.ExternalAccess.External (initExtEnv)
import Wire.UsageErrorRedaction

-- | Synthetic libpq-style connection failure text carrying details that must
-- never reach logs or a job's stored error.
connectionError :: Text
connectionError =
  "connection to server at \"db.internal.example\" (10.1.2.3), port 5432 failed: "
    <> "FATAL: password authentication failed for user \"wire-user\" (database \"wire-db\")"

-- | Pool usage errors of every connection error kind and of the session and
-- statement error kinds that carry free-form text, each embedding the given
-- text wherever it can. 'HasqlErrors.MissingTypesSessionError' and the row,
-- column and row-count statement errors are not listed: they carry no server
-- error, so, like every other session error, only their SQLSTATE (none) is
-- passed on.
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
spec = describe "UsageErrorRedaction" $ do
  let message = cleanupFailedMessage . classifyUsageError
  it "renders connection errors without connection details"
    $ for_
      [ Pool.ConnectionError (HasqlErrors.NetworkingConnectionError connectionError),
        Pool.ConnectionError (HasqlErrors.AuthenticationConnectionError connectionError),
        Pool.SessionError (HasqlErrors.ConnectionSessionError connectionError)
      ]
    $ \err -> do
      message err `shouldBe` "expirations cleanup failed: connection error"
      redactUsageError err `shouldBe` "database error: connection error"
  it "keeps only a well-formed SQLSTATE of server errors" $ do
    map (renderCleanupFailure . classifyUsageError) (usageErrorsWith "x")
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
  -- The generated text is never a well-formed SQLSTATE (it contains a space),
  -- so the rendering must not depend on it at all.
  it "renders the same text whatever text the underlying error carries" $
    property $ \(PrintableString s) ->
      let details = "not a sqlstate: " <> T.pack s
       in map message (usageErrorsWith details) === map message (usageErrorsWith "x")
            .&&. map redactUsageError (usageErrorsWith details) === map redactUsageError (usageErrorsWith "x")
  describe "runBackgroundWorkerEffects" $ do
    it "turns a pool usage error into its redacted text" $ do
      env <- testEnv
      extEnv <- initExtEnv True
      result <-
        runBackgroundWorkerEffects env extEnv (RequestId "test") Nothing $
          throw @Pool.UsageError (Pool.ConnectionError (HasqlErrors.AuthenticationConnectionError connectionError))
      result `shouldBe` (Left "database error: connection error" :: Either Text ())
