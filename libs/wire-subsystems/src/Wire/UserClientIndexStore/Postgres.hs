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
-- Reads directly from brig's shared @clients@ table (Index-Only Scan on
-- @clients_pkey@). Brig owns all mutations to @clients@, so 'CreateClient',
-- 'DeleteClient', and 'DeleteClients' are no-ops here; in particular, keeping
-- 'DeleteClients' a no-op is required because brig's bot/account deletion
-- notifies galley before looking up and deleting the user's clients and
-- prekeys.
module Wire.UserClientIndexStore.Postgres
  ( interpretUserClientIndexStoreToPostgres,
  )
where

import Galley.Types.Clients qualified as Clients
import Imports
import Polysemy (InterpreterFor, interpret)
import Wire.ClientStore.Postgres (lookupClientIdsBulkPostgres)
import Wire.Postgres (PGConstraints)
import Wire.UserClientIndexStore (UserClientIndexStore (..))

interpretUserClientIndexStoreToPostgres ::
  (PGConstraints r) =>
  InterpreterFor UserClientIndexStore r
interpretUserClientIndexStoreToPostgres = interpret $ \case
  GetClients uids -> Clients.fromUserClients <$> lookupClientIdsBulkPostgres uids
  CreateClient _ _ -> pure ()
  DeleteClient _ _ -> pure ()
  DeleteClients _ -> pure ()
  ShouldRemoveClient _ _ -> pure True
