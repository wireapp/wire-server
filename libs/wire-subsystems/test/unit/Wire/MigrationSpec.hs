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

module Wire.MigrationSpec (spec) where

import Cassandra.Settings (ProtocolError (..))
import Data.ByteString.Lazy qualified as LBS
import Data.HashSet qualified as HashSet
import Data.Id
import Data.Misc (Duration (..))
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.UUID qualified as UUID
import Hasql.Errors
import Hasql.Pool (UsageError (..))
import Imports
import Polysemy
import Polysemy.AtomicState
import Polysemy.Error
import Polysemy.Output
import Polysemy.TinyLog
import Prometheus qualified
import System.Logger qualified as Log
import System.Timeout (timeout)
import Test.Hspec
import UnliftIO.Async (cancel, waitCatch, withAsync)
import Wire.ConversationStore.Migration qualified as ConversationStore
import Wire.Migration hiding (timeout)
import Wire.MigrationLock
import Wire.Postgres

spec :: Spec
spec = do
  describe "redactUsageError" do
    forM_ usageErrors \(label, expected, usageError) ->
      it ("renders only safe metadata: " <> label) do
        redactUsageError usageError `shouldBe` expected
        redactUsageError usageError `shouldSatisfy` not . T.isInfixOf secret

  describe "error handlers" do
    forM_ usageErrors \(label, _, usageError) -> do
      it ("handleErrors logs the redacted error: " <> label) do
        handleErrors "key" (throw usageError) `shouldLogSafely` usageError
      it ("handleLockAndDBErrors logs the redacted error: " <> label) do
        handleLockAndDBErrors "key" (throw usageError) `shouldLogSafely` usageError
      it ("ConversationStore.handleErrors logs the redacted error: " <> label) do
        void (ConversationStore.handleErrors (\_ -> throw @UsageError usageError) "conv" convId) `shouldLogSafely` usageError

    it "handleLockAndDBErrors logs lock errors" do
      (errors, logs) <- runHandler (handleLockAndDBErrors "key" (throw TimedOutAcquiringLock))
      errors `shouldBe` 1
      length logs `shouldBe` 1
      logs `shouldSatisfy` all (T.isInfixOf "TimedOutAcquiringLock")

  describe "renderMigrationException" do
    it "describes Cassandra parse and serialisation errors without their details" do
      renderMigrationException (toException (ParseError (T.unpack secret))) `shouldBe` "failed to parse a Cassandra response"
      renderMigrationException (toException (SerialiseError (T.unpack secret))) `shouldBe` "failed to serialise a Cassandra request"

    it "keeps other exceptions" do
      renderMigrationException (toException (MigrationTimedOut "blacklist" (Duration 1))) `shouldContain` "MigrationTimedOut"

  describe "migrationRetryDelayMicros" do
    it "doubles from half a second" do
      map migrationRetryDelayMicros [0 .. 4] `shouldBe` [500_000, 1_000_000, 2_000_000, 4_000_000, 8_000_000]

    it "is capped at 5 minutes and never decreases" do
      let delays = map migrationRetryDelayMicros [0 .. 100]
      delays `shouldBe` sort delays
      map migrationRetryDelayMicros [10, 100, maxBound] `shouldBe` replicate 3 300_000_000

  describe "migrationLoop" do
    it "waits before retrying and can be cancelled while waiting" do
      runs <- newIORef (0 :: Int)
      logger <- Log.new (Log.setOutput (Log.Path "/dev/null") Log.defSettings)
      finished <- Prometheus.register $ Prometheus.counter (Prometheus.Info "test_migration_finished" "")
      failed <- Prometheus.register $ Prometheus.counter (Prometheus.Info "test_migration_failed" "")
      let failingRun :: Sem '[] () -> IO (Int, ())
          failingRun _ = modifyIORef runs (+ 1) $> (1, ())
      withAsync (migrationLoop logger "test" finished failed failingRun (pure ())) \loop -> do
        threadDelay 200_000
        readIORef runs `shouldReturn` 1
        timeout 200_000 (cancel loop) `shouldReturn` Just ()
        result <- waitCatch loop
        result `shouldSatisfy` isLeft
      Prometheus.getCounter failed `shouldReturn` 0

convId :: ConvId
convId = Id UUID.nil

secret :: Text
secret = "s3cr3t-row-value"

runHandler :: Sem '[TinyLog, Output Text, AtomicState Int, Embed IO] () -> IO (Int, [Text])
runHandler action = do
  (errors, (logs, ())) <- runM . atomicStateToIO 0 . runOutputList . recordLogs $ action
  pure (errors, logs)

recordLogs :: (Member (Output Text) r) => InterpreterFor TinyLog r
recordLogs = interpret \case
  Log _level msg -> output . T.decodeUtf8Lenient . LBS.toStrict $ Log.render (Log.renderDefault ",") msg

shouldLogSafely :: Sem '[TinyLog, Output Text, AtomicState Int, Embed IO] () -> UsageError -> Expectation
shouldLogSafely action usageError = do
  (errors, logs) <- runHandler action
  errors `shouldBe` 1
  length logs `shouldBe` 1
  logs `shouldSatisfy` all (T.isInfixOf (redactUsageError usageError))
  logs `shouldSatisfy` not . any (T.isInfixOf secret)

usageErrors :: [(String, Text, UsageError)]
usageErrors =
  [ ("acquisition timeout", "timed out acquiring a connection from the pool", AcquisitionTimeoutUsageError),
    ("networking", "failed to connect: networking error", ConnectionError (NetworkingConnectionError secret)),
    ("authentication", "failed to connect: authentication error", ConnectionError (AuthenticationConnectionError secret)),
    ("compatibility", "failed to connect: incompatible server", ConnectionError (CompatibilityConnectionError secret)),
    ("other connection error", "failed to connect: other error", ConnectionError (OtherConnectionError secret)),
    ("connection error during session", "connection error during session", SessionError (ConnectionSessionError secret)),
    ("driver error", "driver error", SessionError (DriverSessionError secret)),
    ( "missing types",
      "types not found in database: public.some_type",
      SessionError (MissingTypesSessionError (HashSet.fromList [(Just "public", "some_type")]))
    ),
    ("script", "script failed: SQLSTATE 23505 at position 7", SessionError (ScriptSessionError secret serverError)),
    ("server error", "statement 2 of 3 failed: SQLSTATE 23505 at position 7", inStatement (ServerStatementError serverError)),
    ("row count", "statement 2 of 3 failed: expected 1 to 2 rows, got 3", inStatement (UnexpectedRowCountStatementError 1 2 3)),
    ("column count", "statement 2 of 3 failed: expected 1 columns, got 2", inStatement (UnexpectedColumnCountStatementError 1 2)),
    ("column type", "statement 2 of 3 failed: column 0: expected type OID 25, got 23", inStatement (UnexpectedColumnTypeStatementError 0 25 23)),
    ("unexpected result", "statement 2 of 3 failed: unexpected result", inStatement (UnexpectedResultStatementError secret)),
    ("refinement", "statement 2 of 3 failed: row 4: refinement failed", inStatement (RowStatementError 4 (RefinementRowError secret))),
    ("null cell", "statement 2 of 3 failed: row 4: column 5 (type OID 25): unexpected null", inCell UnexpectedNullCellError),
    ("cell", "statement 2 of 3 failed: row 4: column 5 (type OID 25): deserialization failed", inCell (DeserializationCellError secret))
  ]
  where
    serverError :: ServerError
    serverError = ServerError "23505" ("message " <> secret) (Just ("Key (handle)=(" <> secret <> ") already exists.")) (Just secret) (Just 7)

    inStatement :: StatementError -> UsageError
    inStatement = SessionError . StatementSessionError 3 1 ("SELECT '" <> secret <> "'") [secret] True

    inCell :: CellError -> UsageError
    inCell = inStatement . RowStatementError 4 . CellRowError 5 25
