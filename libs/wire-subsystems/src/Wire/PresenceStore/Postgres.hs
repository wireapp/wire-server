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

-- | Maintenance of gundeck's @presence@ table. Reads and writes live in
-- gundeck ("Gundeck.Presence.Data"); this module only holds the periodic TTL
-- deletion run by the background-worker.
module Wire.PresenceStore.Postgres
  ( deleteExpiredPresences,
  )
where

import Hasql.Statement qualified as Hasql
import Hasql.TH
import Imports
import Polysemy
import Wire.Postgres

-- | Delete at most @batchSize@ expired presences and return the number of
-- deleted rows. Gundeck ignores expired rows on read and deletes a user's
-- expired rows on that user's next registration; this removes the rows of
-- users who never come back. The @expire-presences@ background-worker job
-- calls this once per run; the @LIMIT@ keeps each transaction short, the
-- @expires_at@ index makes the lookup cheap when nothing has expired, and rows
-- locked by a concurrent writer are skipped and picked up by a later run.
deleteExpiredPresences :: (PGConstraints r) => Word32 -> Sem r Int64
deleteExpiredPresences batchSize = runStatement (fromIntegral batchSize) deleteExpired
  where
    deleteExpired :: Hasql.Statement Int32 Int64
    deleteExpired =
      [rowsAffectedStatement|
        DELETE FROM presence
        WHERE (user_id, conn_id) IN (
          SELECT user_id, conn_id FROM presence
          WHERE expires_at < now()
          LIMIT ($1 :: int4)
          FOR UPDATE SKIP LOCKED
        )
      |]
