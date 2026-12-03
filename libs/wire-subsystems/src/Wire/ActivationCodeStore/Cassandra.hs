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

module Wire.ActivationCodeStore.Cassandra (interpretActivationCodeStoreToCassandra) where

import Cassandra
import Data.Id
import Imports
import Polysemy
import Polysemy.Embed
import Wire.API.User.Activation
import Wire.ActivationCodeStore

interpretActivationCodeStoreToCassandra :: (Member (Embed IO) r) => ClientState -> InterpreterFor ActivationCodeStore r
interpretActivationCodeStoreToCassandra casClient =
  interpret $
    runEmbedded (runClient casClient) . embed . \case
      LookupActivationCode key -> retry x1 . query1 lookupCode . params LocalQuorum . Identity $ key
      NewActivationCode key keyText timeout uid code ->
        retry x5 . write keyInsert $ params LocalQuorum (key, "email", keyText, code, uid, maxAttempts, round timeout)
      DeleteActivationCode key -> retry x5 . write keyDelete $ params LocalQuorum (Identity key)
      CheckActivationCode key code -> checkActivationCodeImpl key code
      DeleteActivationKey key -> retry x5 . write keyDelete $ params LocalQuorum (Identity key)
  where
    lookupCode :: PrepQuery R (Identity ActivationKey) (Maybe UserId, ActivationCode)
    lookupCode =
      [sql|
      SELECT user, code FROM activation_keys WHERE key = ?
      |]

-- | Check a code against the row of an opaque 'ActivationKey'. Expired rows
-- are dropped by Cassandra's TTL, so no expiry filter is needed. A mismatch
-- rewrites the row with one retry less, keeping the remaining TTL read along
-- with the row.
checkActivationCodeImpl ::
  (MonadClient m) =>
  ActivationKey ->
  ActivationCode ->
  m ActivationCodeCheck
checkActivationCodeImpl key code = do
  s <- retry x1 . query1 keySelect $ params LocalQuorum (Identity key)
  case s of
    Nothing -> pure ActivationKeyNotFound
    Just (ttl, Ascii t, k, c, u, r)
      | c == code -> pure $ ActivationCodeMatches (ActivationKeyRow t k u)
      | r >= 1 -> do
          retry x5 . write keyInsert $ params LocalQuorum (key, t, k, c, u, r - 1, ttl)
          pure ActivationCodeMismatch
      | otherwise -> pure ActivationRetriesExhausted

------
-- CQL queries

keySelect :: PrepQuery R (Identity ActivationKey) (Int32, Ascii, Text, ActivationCode, Maybe UserId, Int32)
keySelect = "SELECT ttl(code) as ttl, key_type, key_text, code, user, retries FROM activation_keys WHERE key = ?"

keyInsert :: PrepQuery W (ActivationKey, Text, Text, ActivationCode, Maybe UserId, Int32, Int32) ()
keyInsert =
  "INSERT INTO activation_keys \
  \(key, key_type, key_text, code, user, retries) VALUES \
  \(?  , ?       , ?       , ?   , ?   , ?      ) USING TTL ?"

keyDelete :: PrepQuery W (Identity ActivationKey) ()
keyDelete = "DELETE FROM activation_keys WHERE key = ?"
