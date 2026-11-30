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

-- | Run a 'ScimExternalIdStore' against a primary store while also applying
-- every deletion to a secondary store.
--
-- Spar uses this when @postgresMigration.scimExternalIds@ is @postgresql@:
-- Postgres is the only store read from and written to, but deletions are
-- mirrored to Cassandra so that switching back to @cassandra@ does not revive
-- external-id mappings that were deleted in the meantime.
module Wire.ScimExternalIdStore.DeleteMirroring
  ( interpretScimExternalIdStoreMirroringDeletes,
  )
where

import Imports hiding (lookup)
import Polysemy
import Wire.ScimExternalIdStore

-- | Reads and non-deleting writes only go to @primary@. Deletions are applied
-- to @secondary@ first and then to @primary@: if the secondary deletion fails,
-- the mapping is still present in the primary store and the deletion can
-- simply be retried.
interpretScimExternalIdStoreMirroringDeletes ::
  -- | primary (source of truth)
  (forall x. Sem (ScimExternalIdStore ': r) x -> Sem r x) ->
  -- | secondary (only receives deletions)
  (forall x. Sem (ScimExternalIdStore ': r) x -> Sem r x) ->
  InterpreterFor ScimExternalIdStore r
interpretScimExternalIdStoreMirroringDeletes primary secondary = interpret $ \case
  Insert tid eid uid -> primary $ insert tid eid uid
  Lookup tid eid -> primary $ lookup tid eid
  Delete tid eid -> do
    secondary $ delete tid eid
    primary $ delete tid eid
  InsertStatus tid veid uid status -> primary $ insertStatus tid veid uid status
  LookupStatus tid veid -> primary $ lookupStatus tid veid
