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

module Wire.Postgres
  ( -- | This module provides a composable DSL for constructing postgres
    -- statements. Queries are assembled from smaller 'QueryFragment's that
    -- carry both their SQL text and parameter encoders.
    --
    -- Typical usage involves combining fragments with monoidal operators and
    -- building a final 'Statement' using 'buildStatement'.
    --
    -- Example:
    --
    -- > let q =
    -- >       literal "select * from users"
    -- >       <> where_ [like "name" "alice"]
    -- >       <> orderBy [("created_at", Desc)]
    -- >       <> limit (10 :: Int)
    -- > in buildStatement q userDecoder
    --
    -- Note that the encoders are specialised to the specific values passed when
    -- constructing the fragments, so they don't require further values. The
    -- resulting statement can be run with something like @runStatement ()@.

    -- * Runners
    runStatement,
    runSession,
    runSessionWithRetry,
    runTransaction,
    runTransactionWithRetry,
    useWithResetAndRetry,
    runPipeline,
    parseCount,
    redactUsageError,
    PGConstraints,

    -- * Query builder
    QueryFragment,
    literal,
    paramLiteral,
    argPattern,
    where_,
    like,
    Clause,
    mkClause,
    clause,
    clause1,
    eqCaseInsensitive,
    orderBy,
    limit,
    offset,
    buildStatement,

    -- * Type classes
    PostgresValue (..),
  )
where

import Control.Monad.Trans.State
import Data.Functor.Contravariant
import Data.Id
import Data.Misc
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time.Clock (UTCTime)
import Hasql.Decoders qualified as Dec
import Hasql.Encoders qualified as Enc
import Hasql.Errors
import Hasql.Pipeline (Pipeline)
import Hasql.Pool qualified as Hasql
import Hasql.Pool.Extended qualified as HasqlPoolExt
import Hasql.Pool.Observer qualified as HasqlObserver
import Hasql.Session
import Hasql.Statement
import Hasql.Transaction (Transaction)
import Hasql.Transaction.Sessions
import Hasql.Transaction.Sessions qualified as Transaction
import Imports
import Polysemy
import Polysemy.Error (Error, throw)
import Polysemy.Input
import PostgreSQL.ErrorCodes qualified as PostgreSQL
import Wire.API.Pagination

type PGConstraints r =
  ( Member (Input HasqlPoolExt.Pool) r,
    Member (Embed IO) r,
    Member (Error Hasql.UsageError) r
  )

-- | Renders the kind of error, codes and positions only. SQL, statement
-- parameters and messages from the server, driver or decoders are left out.
redactUsageError :: Hasql.UsageError -> Text
redactUsageError = \case
  Hasql.AcquisitionTimeoutUsageError -> "timed out acquiring a connection from the pool"
  Hasql.ConnectionError err -> "failed to connect: " <> connectionError err
  Hasql.SessionError err -> sessionError err
  where
    connectionError :: ConnectionError -> Text
    connectionError = \case
      NetworkingConnectionError _reason -> "networking error"
      AuthenticationConnectionError _reason -> "authentication error"
      CompatibilityConnectionError _reason -> "incompatible server"
      OtherConnectionError _reason -> "other error"

    sessionError :: SessionError -> Text
    sessionError = \case
      StatementSessionError total index _sql _parameters _prepared err ->
        "statement " <> showText (index + 1) <> " of " <> showText total <> " failed: " <> statementError err
      ScriptSessionError _sql err -> "script failed: " <> serverError err
      ConnectionSessionError _reason -> "connection error during session"
      MissingTypesSessionError types ->
        "types not found in database: " <> Text.intercalate ", " (qualifiedName <$> toList types)
      DriverSessionError _reason -> "driver error"

    statementError :: StatementError -> Text
    statementError = \case
      ServerStatementError err -> serverError err
      UnexpectedRowCountStatementError minRows maxRows actual ->
        "expected " <> showText minRows <> " to " <> showText maxRows <> " rows, got " <> showText actual
      UnexpectedColumnCountStatementError expected actual ->
        "expected " <> showText expected <> " columns, got " <> showText actual
      UnexpectedColumnTypeStatementError column expected actual ->
        "column " <> showText column <> ": expected type OID " <> showText expected <> ", got " <> showText actual
      RowStatementError row err -> "row " <> showText row <> ": " <> rowError err
      UnexpectedResultStatementError _reason -> "unexpected result"

    serverError :: ServerError -> Text
    serverError (ServerError code _message _detail _hint position) =
      "SQLSTATE " <> code <> foldMap (\p -> " at position " <> showText p) position

    rowError :: RowError -> Text
    rowError = \case
      CellRowError column oid err ->
        "column " <> showText column <> " (type OID " <> showText oid <> "): " <> cellError err
      RefinementRowError _reason -> "refinement failed"

    cellError :: CellError -> Text
    cellError = \case
      UnexpectedNullCellError -> "unexpected null"
      DeserializationCellError _reason -> "deserialization failed"

    qualifiedName :: (Maybe Text, Text) -> Text
    qualifiedName (schema, name) = foldMap (<> ".") schema <> name

    showText :: (Show a) => a -> Text
    showText = Text.pack . show

-- | Resets the pool if it detects server errors due to admin intervention.
-- Things like server restart. Then retries the session.
--
-- Inspired by https://github.com/nikita-volkov/hasql-pool/issues/27.
-- The old issue still describes the server-error retry pattern, even though
-- this module now uses hasql-resource-pool.
useWithResetAndRetry :: forall a. HasqlPoolExt.Pool -> Session a -> IO (Either Hasql.UsageError a)
useWithResetAndRetry pool sess = go maxRetries
  where
    maxRetries :: Int
    maxRetries = 5

    resettableErrors :: [ByteString]
    resettableErrors = [PostgreSQL.admin_shutdown, PostgreSQL.crash_shutdown, PostgreSQL.cannot_connect_now, PostgreSQL.database_dropped]

    go :: Int -> IO (Either Hasql.UsageError a)
    go 0 = useObservedNoRetry pool sess
    go n = do
      eithRes <- useObservedNoRetry pool sess
      case eithRes of
        Left (Hasql.SessionError (StatementSessionError _ _ _ _ _ (ServerStatementError (ServerError errCode _ _ _ _)))) -> do
          if (Text.encodeUtf8 errCode `elem` resettableErrors)
            then do
              Hasql.release pool.rawPool
              go (n - 1)
            else pure eithRes
        _ -> pure eithRes

    useObservedNoRetry :: HasqlPoolExt.Pool -> Session a -> IO (Either Hasql.UsageError a)
    useObservedNoRetry p s = do
      HasqlPoolExt.recordHasqlPoolSessionStarted p.metrics
      result <-
        Hasql.useWithObserverAndPoolAcquisitionTimeout
          (Just \observed -> HasqlPoolExt.recordHasqlPoolSessionDuration p.metrics (realToFrac $ HasqlObserver.latency observed))
          (durationToCeilingSeconds p.poolAcquisitionTimeout)
          p.rawPool
          s
      case result of
        Left (Hasql.ConnectionError _) -> HasqlPoolExt.recordHasqlPoolConnectionFailure p.metrics
        Left (Hasql.SessionError _) -> HasqlPoolExt.recordHasqlPoolSessionFailure p.metrics
        Left Hasql.AcquisitionTimeoutUsageError -> HasqlPoolExt.recordHasqlPoolAcquisitionTimeout p.metrics
        Right _ -> pure ()
      pure result

-- | Runs a 'Session' using the 'Hasql.Pool'. Retries on server errors due to
-- admin intervention. Things like server restart.
runSessionWithRetry ::
  (PGConstraints r) =>
  Session a ->
  Sem r a
runSessionWithRetry sess = do
  pool <- input
  liftIO (useWithResetAndRetry pool sess) >>= either throw pure

-- | Runs a 'Session' using the 'Hasql.Pool'. Unlike 'runSessionWithRetry' it
-- doesn't retry on server errors due to admin intervention. Things like server
-- restart.
--
-- This should only be used if a session cannot be retried due to some other
-- 'IO' happening within the session, which cannot be repeated.
runSession :: (PGConstraints r) => Session a -> Sem r a
runSession sess = do
  pool <- input
  liftIO (useObserved pool sess) >>= either throw pure

useObserved :: HasqlPoolExt.Pool -> Session a -> IO (Either Hasql.UsageError a)
useObserved pool sess = do
  HasqlPoolExt.recordHasqlPoolSessionStarted pool.metrics
  result <-
    Hasql.useWithObserverAndPoolAcquisitionTimeout
      (Just \observed -> HasqlPoolExt.recordHasqlPoolSessionDuration pool.metrics (realToFrac $ HasqlObserver.latency observed))
      (durationToCeilingSeconds pool.poolAcquisitionTimeout)
      pool.rawPool
      sess
  case result of
    Left (Hasql.ConnectionError _) -> HasqlPoolExt.recordHasqlPoolConnectionFailure pool.metrics
    Left (Hasql.SessionError _) -> HasqlPoolExt.recordHasqlPoolSessionFailure pool.metrics
    Left Hasql.AcquisitionTimeoutUsageError -> HasqlPoolExt.recordHasqlPoolAcquisitionTimeout pool.metrics
    Right _ -> pure ()
  pure result

-- | Runs a 'Statement' using the 'Hasql.Pool'. Always retries on server errors
-- due to admin intervention. Things like server restart.
runStatement ::
  (PGConstraints r) =>
  a ->
  Statement a b ->
  Sem r b
runStatement a stmt =
  runSessionWithRetry $ statement a stmt

-- | Runs a 'Transaction' using the 'Hasql.Pool'. Unlike
-- 'runTransactionWithRetry' it doesn't retry on server errors due to admin
-- intervention. Things like server restart.
--
-- This should only be used if a transaction cannot be retried due to some other
-- 'IO' happening within the transaction, which cannot be repeated.
runTransaction ::
  (PGConstraints r) =>
  IsolationLevel ->
  Mode ->
  Transaction a ->
  Sem r a
runTransaction isolationLevel mode t =
  runSession $ Transaction.transaction isolationLevel mode t

-- | Runs a 'Transaction' using the 'Hasql.Pool'. Retries on server errors due
-- to admin intervention. Things like server restart.
runTransactionWithRetry ::
  (PGConstraints r) =>
  IsolationLevel ->
  Mode ->
  Transaction a ->
  Sem r a
runTransactionWithRetry isolationLevel mode t =
  runSessionWithRetry $ Transaction.transaction isolationLevel mode t

-- | Runs a 'Pipeline' using the 'Hasql.Pool'. Always retries on server errors
-- due to admin intervention. Things like server restart.
runPipeline ::
  (PGConstraints r) =>
  Pipeline a ->
  Sem r a
runPipeline p =
  runSession $ pipeline p

class PostgresValue a where
  postgresType :: Text
  postgresValue :: a -> Enc.Value ()

  valueEncoder :: a -> Enc.Params ()
  valueEncoder = Enc.param . Enc.nonNullable . postgresValue

instance PostgresValue (Id a) where
  postgresType = "uuid"
  postgresValue u = const (toUUID u) >$< Enc.uuid

instance PostgresValue Text where
  postgresType = "text"
  postgresValue x = const x >$< Enc.text

instance PostgresValue UTCTime where
  postgresType = "timestamptz"
  postgresValue t = const t >$< Enc.timestamptz

instance PostgresValue Int32 where
  postgresType = "int"
  postgresValue n = const n >$< Enc.int4

-- | Parse count result returned by Postgres.
parseCount :: Int64 -> Either Text Int
parseCount = \case
  n | n < 0 -> Left "Negative count from database"
  n | n > fromIntegral (maxBound :: Int) -> Left "Count from database too large"
  n -> Right $ fromIntegral n

--------------------------------------------------------------------------------
-- Query builder DSL

data QueryFragment = QueryFragment
  { query :: State Int Text,
    encoder :: Enc.Params ()
  }

joinFragments :: Text -> QueryFragment -> QueryFragment -> QueryFragment
joinFragments sep f1 f2 =
  QueryFragment
    { query = separate <$> f1.query <*> f2.query,
      encoder = f1.encoder <> f2.encoder
    }
  where
    separate "" q = q
    separate q "" = q
    separate q1 q2 = q1 <> sep <> q2

instance Semigroup QueryFragment where
  (<>) = joinFragments " "

instance Monoid QueryFragment where
  mempty =
    QueryFragment
      { query = pure "",
        encoder = mempty
      }

literal :: Text -> QueryFragment
literal q =
  QueryFragment
    { query = pure q,
      encoder = mempty
    }

-- | Helper to construct a fragment with a single parameter.
paramLiteral :: Enc.Params () -> (Int -> Text) -> QueryFragment
paramLiteral encoder q =
  QueryFragment
    { query = q <$> nextIndex,
      encoder
    }

argPattern0 :: Text -> Int -> Text
argPattern0 t i = "$" <> Text.pack (show i) <> " :: " <> t

argPattern :: Text -> Int -> Text
argPattern t i = "(" <> argPattern0 t i <> ")"

-- | Construct a WHERE clause from a list of fragments.
where_ :: [QueryFragment] -> QueryFragment
where_ frags = literal "where" <> foldr (joinFragments " and ") mempty frags

-- | Case-insensitive literal substring match (@field ILIKE '%pat%'@). @pat@ is
-- escaped with 'escapeLike', so @%@ and @_@ in it match literally instead of as
-- wildcards.
like :: Text -> Text -> QueryFragment
like field = ilike field . fuzzy . escapeLike

-- | Case-insensitive equality: @ilike@ with the value's pattern characters
-- escaped, so it matches literally.
eqCaseInsensitive :: Text -> Text -> QueryFragment
eqCaseInsensitive field = ilike field . escapeLike

-- | @field ILIKE pat@; @pat@ is passed through unescaped.
ilike :: Text -> Text -> QueryFragment
ilike field pat = paramLiteral
  (const pat >$< Enc.param (Enc.nonNullable Enc.text))
  $ \i ->
    field <> " ilike " <> argPattern "text" i

-- | A portion of a WHERE clause with multiple values. The monoidal operation
-- of this type can be used to combine values into one clause. For example:
--
-- > clause "=" (mkClause "foo" 3 <> mkClause "bar" 4)
--
-- generates a pattern that will end up being expanded as @"(foo, bar) = (3, 4)"@.
data Clause = Clause
  { fields :: [Text],
    types :: [Text],
    encoder :: Enc.Params ()
  }

instance Semigroup Clause where
  cl1 <> cl2 =
    Clause
      { fields = cl1.fields <> cl2.fields,
        types = cl1.types <> cl2.types,
        encoder = cl1.encoder <> cl2.encoder
      }

instance Monoid Clause where
  mempty =
    Clause
      { fields = mempty,
        types = mempty,
        encoder = mempty
      }

mkClause :: forall a. (PostgresValue a) => Text -> a -> Clause
mkClause field value =
  Clause
    { fields = [field],
      types = [postgresType @a],
      encoder = valueEncoder value
    }

-- | Convert a 'Clause' to a 'QueryFragment'.
clause :: Text -> Clause -> QueryFragment
clause op cl =
  QueryFragment
    { query = do
        types <-
          fmap wrap $
            for cl.types $
              \ty -> argPattern0 ty <$> nextIndex
        let fields = wrap cl.fields
        pure $ fields <> " " <> op <> " " <> types,
      encoder = cl.encoder
    }
  where
    wrap :: [Text] -> Text
    wrap xs = "(" <> Text.intercalate ", " xs <> ")"

-- | Fragment for a clause with a single value.
clause1 :: forall a. (PostgresValue a) => Text -> Text -> a -> QueryFragment
clause1 field op value = clause op (mkClause field value)

orderBy :: [(Text, SortOrder)] -> QueryFragment
orderBy os =
  literal $
    "order by "
      <> Text.intercalate ", " (map (\(field, o) -> field <> " " <> sortOrderClause o) os)

limit :: forall a. (PostgresValue a) => a -> QueryFragment
limit n = paramLiteral (valueEncoder n) $ \i ->
  "limit " <> argPattern (postgresType @a) i

offset :: forall a. (PostgresValue a) => a -> QueryFragment
offset n = paramLiteral (valueEncoder n) $ \i ->
  "offset " <> argPattern (postgresType @a) i

buildStatement :: QueryFragment -> Dec.Result b -> Statement () b
buildStatement frag dec =
  preparable
    (evalState frag.query 1)
    frag.encoder
    dec

nextIndex :: State Int Int
nextIndex = get <* modify succ

fuzzy :: Text -> Text
fuzzy x = "%" <> x <> "%"

-- | Escape @like@/@ilike@ pattern characters (default escape character @\\@).
escapeLike :: Text -> Text
escapeLike = Text.concatMap $ \c ->
  if c `elem` ['\\', '%', '_'] then Text.pack ['\\', c] else Text.singleton c
