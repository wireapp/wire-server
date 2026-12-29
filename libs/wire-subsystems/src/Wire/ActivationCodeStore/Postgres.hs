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

module Wire.ActivationCodeStore.Postgres
  ( interpretActivationCodeStoreToPostgres,
    deleteExpiredActivationKeys,
  )
where

import Data.Id (UserId)
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Hasql.Transaction qualified as Transaction
import Hasql.Transaction.Sessions (IsolationLevel (ReadCommitted), Mode (..))
import Imports
import Polysemy
import Wire.API.PostgresMarshall
import Wire.API.User.Activation
import Wire.ActivationCodeStore
import Wire.Postgres

interpretActivationCodeStoreToPostgres ::
  (PGConstraints r) =>
  InterpreterFor ActivationCodeStore r
interpretActivationCodeStoreToPostgres = interpret $ \case
  LookupActivationCode key -> runStatement key lookupCode
  NewActivationCode key keyText timeout uid code ->
    runStatement (key, keyText, code, uid, maxAttempts, round timeout) insertWithTtl
  DeleteActivationCode key -> runStatement key deleteCode
  CheckActivationCode key code ->
    -- Consuming the last retry and deleting the exhausted row happen in one
    -- transaction, so a failure cannot leave an exhausted row behind.
    runTransactionWithRetry ReadCommitted Write $
      Transaction.statement (key, code) checkCode >>= \case
        Nothing -> pure ActivationKeyNotFound
        Just (keyText, user, matches, retriesLeft)
          | matches -> pure $ ActivationCodeMatches ActivationKeyRow {keyText, user}
          | retriesLeft >= 0 -> pure ActivationCodeMismatch
          | otherwise -> Transaction.statement key deleteCode $> ActivationRetriesExhausted

-- | Deletes at most @batchSize@ activation keys that have expired (they are
-- invisible to every read path) and returns how many were deleted. The
-- @expire-activation-keys@ background-worker job calls this once per run with
-- a fixed batch size. The predicate is served by
-- @activation_keys_expires_at_idx@; rows locked by a concurrent writer are
-- skipped and picked up by a later run.
deleteExpiredActivationKeys :: (PGConstraints r) => Word32 -> Sem r Int64
deleteExpiredActivationKeys batchSize = runStatement (fromIntegral batchSize) deleteExpiredStatement
  where
    deleteExpiredStatement :: Hasql.Statement Int32 Int64
    deleteExpiredStatement =
      [rowsAffectedStatement|
      DELETE FROM activation_keys
      WHERE key IN (
        SELECT key FROM activation_keys
        WHERE expires_at < now()
        LIMIT ($1 :: int4)
        FOR UPDATE SKIP LOCKED
      )
    |]

lookupCode :: Hasql.Statement ActivationKey (Maybe (Maybe UserId, ActivationCode))
lookupCode =
  dimapPG
    [maybeStatement|
      SELECT user_id :: uuid?, code :: text
      FROM activation_keys
      WHERE key = ($1 :: text) AND expires_at > now()
    |]

------
-- Statements

insertWithTtl ::
  Hasql.Statement (ActivationKey, Text, ActivationCode, Maybe UserId, Int32, Int32) ()
insertWithTtl =
  lmapPG
    [resultlessStatement|
      INSERT INTO activation_keys (key, key_text, code, user_id, retries, expires_at)
      VALUES ($1 :: text, $2 :: text, $3 :: text, $4 :: uuid?, $5 :: int4, now() + make_interval(secs => $6 :: int4))
      ON CONFLICT (key) DO UPDATE
      SET key_text = ($2 :: text),
          code = ($3 :: text),
          user_id = ($4 :: uuid?),
          retries = ($5 :: int4),
          expires_at = now() + make_interval(secs => $6 :: int4)
    |]

-- | Compare the code and, on a mismatch, consume one retry, all in a single
-- statement: the row lock serialises concurrent attempts, so at most
-- 'maxAttempts' + 1 mismatching codes are ever compared. A mismatch with no
-- retries left drives the counter to -1, which makes the row invisible to
-- further checks; the interpreter deletes it in the same transaction.
checkCode ::
  Hasql.Statement (ActivationKey, ActivationCode) (Maybe (Text, Maybe UserId, Bool, Int32))
checkCode =
  dimapPG
    [maybeStatement|
      UPDATE activation_keys
      SET retries = CASE WHEN code = ($2 :: text) THEN retries ELSE retries - 1 END
      WHERE key = ($1 :: text) AND retries >= 0 AND expires_at > now()
      RETURNING key_text :: text, user_id :: uuid?, (code = ($2 :: text)) :: bool, retries :: int4
    |]

deleteCode :: Hasql.Statement ActivationKey ()
deleteCode =
  lmapPG
    [resultlessStatement|
      DELETE FROM activation_keys WHERE key = ($1 :: text)
    |]
