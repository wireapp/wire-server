{-# LANGUAGE TemplateHaskell #-}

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

module Wire.UserClientIndexStore where

import Data.Id
import Galley.Types.Clients
import Imports (Bool)
import Polysemy

data UserClientIndexStore m a where
  GetClients :: [UserId] -> UserClientIndexStore m Clients
  CreateClient :: UserId -> ClientId -> UserClientIndexStore m ()
  DeleteClient :: UserId -> ClientId -> UserClientIndexStore m ()
  DeleteClients :: UserId -> UserClientIndexStore m ()
  -- | Whether 'Wire.ConversationSubsystem.Clients.rmClient' should remove the
  -- client from conversations. On Cassandra this checks galley's separate
  -- @clients@ index for early-exit on duplicate deletions; on PostgreSQL the
  -- shared @clients@ table is already updated by brig before async cleanup
  -- runs, so this returns 'True'.
  ShouldRemoveClient :: UserId -> ClientId -> UserClientIndexStore m Bool

makeSem ''UserClientIndexStore
