{-# LANGUAGE QuasiQuotes #-}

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
module Brig.Schema.V96_AddMLSKeyPackagesByRevision (migration) where

import Cassandra.Schema
import Imports
import Text.RawString.QQ

migration :: Migration
migration =
  Migration 96 "Store MLS key packages by key revision" $
    schema'
      [r|
        CREATE TABLE mls_key_packages_by_revision (
          user uuid,
          client text,
          revision uuid,
          cipher_suite int,
          ref blob,
          data blob,
          PRIMARY KEY ((user, client, revision), cipher_suite, ref)
        ) WITH compaction = {'class': 'LeveledCompactionStrategy'}
      |]
