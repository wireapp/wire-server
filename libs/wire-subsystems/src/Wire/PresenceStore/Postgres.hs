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

-- | Delete every expired presence in one statement and return the number of
-- deleted rows. Gundeck ignores expired rows on read and deletes a user's
-- expired rows on that user's next registration; this removes the rows of
-- users who never come back.
deleteExpiredPresences :: (PGConstraints r) => Sem r Int64
deleteExpiredPresences = runStatement () deleteExpiredPresencesStatement

deleteExpiredPresencesStatement :: Hasql.Statement () Int64
deleteExpiredPresencesStatement =
  [rowsAffectedStatement|
      DELETE FROM presence WHERE expires_at < now()
    |]
