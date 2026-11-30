{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

-- | This module exports components from Cassandra's Database.CQL.IO, adding a few functions we find useful, that are built on top of it.
module Cassandra.Exec
  ( params,
    paramsP,
    x5,
    x1,
    paginateC,
    GeneralPaginationState (..),
    paginationStateCassandra,
    paginationStatePostgres,
    PageWithState (..),
    paginateWithState,
    paginateWithStateC,
    paramsPagingState,
    pwsHasMore,
    transBatch,
    BatchQuery (..),
    lwtOutcomeUnknown,
    paramsSerial,
    module C,
  )
where

import Cassandra.CQL (Consistency, R)
import Control.Monad.Catch
import Data.Conduit
-- We only use these locally.
import Database.CQL.IO (ConnectionError (ResponseTimeout), ProtocolError (UnexpectedResponse), ResponseError (..), RetrySettings, RunQ, defRetrySettings, eagerRetrySettings, getResult, hrHost, hrResponse, request, runQ)
-- Things we just import and re-export.
import Database.CQL.IO as C (BatchM, Client, ClientState, MonadClient, Page (..), PrepQuery, Row, addPrepQuery, addQuery, adjustConsistency, adjustResponseTimeout, adjustSendTimeout, batch, emptyPage, init, liftClient, localState, paginate, prepared, query, query1, queryString, retry, runClient, schema, setConsistency, setSerialConsistency, setType, shutdown, trans, write)
import Database.CQL.Protocol (BatchQuery (..), Error, QueryParams (QueryParams), SerialConsistency, Tuple, W, pagingState)
import Database.CQL.Protocol qualified as Protocol
import Imports hiding (init)

params :: Consistency -> a -> QueryParams a
params c p = QueryParams c False p Nothing Nothing Nothing Nothing
{-# INLINE params #-}

paramsP :: Consistency -> a -> Int32 -> QueryParams a
paramsP c p n = QueryParams c False p (Just n) Nothing Nothing Nothing
{-# INLINE paramsP #-}

-- | 'x5' must only be used for idempotent queries, or for cases
-- when a duplicate write has no severe consequences in
-- the context of the application's data model.
-- For more info see e.g.
-- https://docs.datastax.com/en/developer/java-driver//3.6/manual/idempotence/
--
-- The eager retry policy permits 5 retries with exponential
-- backoff (base-2) with an initial delay of 100ms, i.e. the
-- retries will be performed with 100ms, 200ms, 400ms, 800ms
-- and 1.6s delay, respectively, for a maximum delay of ~3s.
x5 :: RetrySettings
x5 = eagerRetrySettings
{-# INLINE x5 #-}

-- | Single, immediate retry, always safe.
-- The 'defRetryHandlers' used are safe also with non-idempotent queries.
x1 :: RetrySettings
x1 = defRetrySettings
{-# INLINE x1 #-}

-- | Run a conditional batch (a lightweight transaction spanning several
-- statements) and return its result rows, whose first column is
-- @[applied]@. 'batch' cannot be used for it, as it fails on any result
-- other than void. As any conditional batch, it must stay within a single
-- partition of a single table, and it is not retried.
transBatch :: (MonadClient m) => Consistency -> SerialConsistency -> [BatchQuery] -> m [Row]
transBatch c sc qs = do
  r <- request (Protocol.RqBatch (Protocol.Batch Protocol.BatchLogged qs c (Just sc)) :: Protocol.Request W () Row)
  getResult r >>= \case
    Protocol.RowsResult _ rows -> pure rows
    _ -> throwM $ UnexpectedResponse (hrHost r) (hrResponse r)

-- | Whether an exception leaves the outcome of a lightweight transaction
-- unknown: it may or may not have been applied. Reading the affected rows
-- with 'paramsSerial' then tells whether it was applied, as a serial read
-- completes any lightweight transaction accepted by a coordinator (on
-- Cassandra 3.0.24, 3.11.10, 4.0 and later, see CASSANDRA-12126). If it was
-- not, it may still be pending, after a client-side timeout.
lwtOutcomeUnknown :: SomeException -> Bool
lwtOutcomeUnknown e
  | Just ResponseError {reCause = Protocol.WriteTimeout {}} <- fromException e = True
  | Just (ResponseTimeout _) <- fromException e = True
  | otherwise = False

-- | Parameters for a read at local serial consistency, see 'lwtOutcomeUnknown'.
paramsSerial :: a -> QueryParams a
paramsSerial = params Protocol.LocalSerial

data CassandraError
  = Cassandra !Error
  | Comm !IOException
  | InvalidData !Text
  | Other !SomeException
  deriving (Show)

-- | Stream results of a query.
--
-- You can execute this conduit by doing @transPipe (runClient ...)@.
paginateC ::
  (Tuple a, Tuple b, RunQ q, MonadClient m) =>
  q R a b ->
  QueryParams a ->
  RetrySettings ->
  ConduitM () [b] m ()
paginateC q p r = go =<< lift (retry r (paginate q p))
  where
    go page = do
      unless (null (result page)) $
        yield (result page)
      when (hasMore page) $
        go =<< lift (retry r (liftClient (nextPage page)))

data GeneralPaginationState a
  = PaginationStateCassandra Protocol.PagingState
  | PaginationStatePostgres a

paginationStateCassandra :: GeneralPaginationState pgState -> Maybe Protocol.PagingState
paginationStateCassandra = \case
  PaginationStateCassandra state -> Just state
  PaginationStatePostgres {} -> Nothing

paginationStatePostgres :: GeneralPaginationState pgState -> Maybe pgState
paginationStatePostgres = \case
  PaginationStatePostgres pgState -> Just pgState
  PaginationStateCassandra {} -> Nothing

data PageWithState state res = PageWithState
  { pwsResults :: [res],
    pwsState :: Maybe (GeneralPaginationState state)
  }
  deriving (Functor)

-- | Like 'paginate' but exposes the paging state. This paging state can be
-- serialised and sent to consumers of the API. The state is not good for long
-- term storage as the bytestring format may change when the schema of a table
-- changes or when cassandra is upgraded.
paginateWithState :: (MonadClient m, Tuple a, Tuple b, RunQ q) => q R a b -> QueryParams a -> RetrySettings -> m (PageWithState x b)
paginateWithState q p retrySettings = do
  let p' = p {Protocol.pageSize = Protocol.pageSize p <|> Just 10000}
  r <- runQ q p'
  retry retrySettings (getResult r) >>= \case
    Protocol.RowsResult m b ->
      pure $ PageWithState b (PaginationStateCassandra <$> pagingState m)
    _ -> throwM $ UnexpectedResponse (hrHost r) (hrResponse r)

-- | Like 'paginateWithState' but returns a conduit instead of one page.
--
-- This can be used with 'paginateWithState' like this:
-- @
--   main :: IO ()
--   main = do
--     runConduit $
--       paginateWithStateC getUsers
--       .| mapC doSomethingWithAPageOfUsers
--   where
--     getUsers state = paginateWithState getUsersQuery (paramsPagingState Quorum () 10000 state)
-- @
paginateWithStateC :: forall m res state. (Monad m) => (Maybe (GeneralPaginationState state) -> m (PageWithState state res)) -> ConduitT () [res] m ()
paginateWithStateC getPage = do
  go =<< lift (getPage Nothing)
  where
    go :: PageWithState state res -> ConduitT () [res] m ()
    go page = do
      unless (null page.pwsResults) $
        yield (page.pwsResults)
      when (pwsHasMore page) $
        go =<< lift (getPage $ page.pwsState)

paramsPagingState :: Consistency -> a -> Int32 -> Maybe Protocol.PagingState -> QueryParams a
paramsPagingState c p n state = QueryParams c False p (Just n) state Nothing Nothing
{-# INLINE paramsPagingState #-}

pwsHasMore :: PageWithState a b -> Bool
pwsHasMore = isJust . pwsState
