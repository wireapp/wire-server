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

-- | Run a 'ScimTokenStore' against a primary store while also applying every
-- deletion to a secondary store.
--
-- Spar uses this when @postgresMigration.scimTokens@ is @postgresql@: Postgres
-- is the only store read from and written to, but revocations are mirrored to
-- Cassandra so that switching back to @cassandra@ does not revive tokens that
-- were revoked in the meantime.
module Wire.ScimTokenStore.DeleteMirroring
  ( interpretScimTokenStoreMirroringDeletes,
  )
where

import Imports hiding (lookup)
import Polysemy
import Wire.ScimTokenStore

-- | Reads and non-deleting writes only go to @primary@. Deletions are applied
-- to @secondary@ first and then to @primary@: if the secondary deletion fails,
-- the token is still visible in the primary store and the deletion can simply
-- be retried.
interpretScimTokenStoreMirroringDeletes ::
  -- | primary (source of truth)
  (forall x. Sem (ScimTokenStore ': r) x -> Sem r x) ->
  -- | secondary (only receives deletions)
  (forall x. Sem (ScimTokenStore ': r) x -> Sem r x) ->
  InterpreterFor ScimTokenStore r
interpretScimTokenStoreMirroringDeletes primary secondary = interpret $ \case
  Insert st sti -> primary $ insert st sti
  Lookup st -> primary $ lookup st
  LookupByTeam tid -> primary $ lookupByTeam tid
  UpdateName tid stid name -> primary $ updateName tid stid name
  Delete tid stid -> do
    secondary $ delete tid stid
    primary $ delete tid stid
  DeleteByTeam tid -> do
    secondary $ deleteByTeam tid
    primary $ deleteByTeam tid
