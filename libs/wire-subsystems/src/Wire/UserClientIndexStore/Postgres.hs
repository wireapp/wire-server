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

-- | PostgreSQL interpreter for 'UserClientIndexStore'.
--
-- Galley keeps an index entry until it completes conversation cleanup for the
-- client. Brig can delete its client record before that cleanup runs.
module Wire.UserClientIndexStore.Postgres
  ( interpretUserClientIndexStoreToPostgres,
  )
where

import Data.Id (ClientId, UserId)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Galley.Types.Clients qualified as Clients
import Hasql.Statement qualified as Hasql
import Hasql.TH (resultlessStatement, singletonStatement, vectorStatement)
import Imports
import Polysemy (InterpreterFor, interpret)
import Wire.API.PostgresMarshall (dimapPG, lmapPG)
import Wire.ClientStore.Postgres (groupClientIdsByUser)
import Wire.Postgres (PGConstraints, runStatement)
import Wire.UserClientIndexStore (UserClientIndexStore (..))

interpretUserClientIndexStoreToPostgres ::
  (PGConstraints r) =>
  InterpreterFor UserClientIndexStore r
interpretUserClientIndexStoreToPostgres = interpret $ \case
  GetClients [] -> pure mempty
  GetClients uids -> do
    rows <- runStatement uids selectClientsStatement
    pure $ Clients.fromUserClients (groupClientIdsByUser uids (V.toList rows))
  CreateClient uid cid -> runStatement (uid, cid) insertClientStatement
  DeleteClient uid cid -> runStatement (uid, cid) deleteClientStatement
  DeleteClients uid -> runStatement uid deleteClientsStatement
  ShouldRemoveClient uid cid -> runStatement (uid, cid) clientExistsStatement

selectClientsStatement :: Hasql.Statement [UserId] (Vector (UserId, ClientId))
selectClientsStatement =
  dimapPG @(Vector _)
    [vectorStatement|SELECT user_id :: uuid, client_id :: text
                     FROM user_client_index
                     WHERE user_id = ANY ($1 :: uuid[])
                     ORDER BY user_id, client_id
                    |]

insertClientStatement :: Hasql.Statement (UserId, ClientId) ()
insertClientStatement =
  lmapPG
    [resultlessStatement|INSERT INTO user_client_index (user_id, client_id)
                         VALUES ($1 :: uuid, $2 :: text)
                         ON CONFLICT DO NOTHING
                        |]

deleteClientStatement :: Hasql.Statement (UserId, ClientId) ()
deleteClientStatement =
  lmapPG
    [resultlessStatement|DELETE FROM user_client_index
                         WHERE user_id = ($1 :: uuid) AND client_id = ($2 :: text)
                        |]

deleteClientsStatement :: Hasql.Statement UserId ()
deleteClientsStatement =
  lmapPG
    [resultlessStatement|DELETE FROM user_client_index
                         WHERE user_id = ($1 :: uuid)
                        |]

clientExistsStatement :: Hasql.Statement (UserId, ClientId) Bool
clientExistsStatement =
  lmapPG
    [singletonStatement|SELECT EXISTS (
                          SELECT 1 FROM user_client_index
                          WHERE user_id = ($1 :: uuid) AND client_id = ($2 :: text)
                        ) :: bool
                       |]
