{-# LANGUAGE TemplateHaskell #-}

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

module Wire.CallGuestStore
  ( CallGuestStore (..),
    StoredCallGuest (..),
    upsertCallGuests,
    getCallGuests,
    deleteCallGuest,
    deleteCallGuests,
    getCallGuestSubConversations,
  )
where

import Data.Id
import Data.Qualified
import Data.Time.Clock
import Imports
import Polysemy
import Wire.API.MLS.SubConversation

-- | A local user invited into the call (subconversation) of a conversation.
-- Rows past 'expiresAt' are stale; readers treat them as absent.
data StoredCallGuest = StoredCallGuest
  { user :: UserId,
    inviter :: Qualified UserId,
    createdAt :: UTCTime,
    expiresAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- | Call guests per subconversation. 'UpsertCallGuests' overwrites existing
-- rows of the same users, provided that the subconversation then has at most
-- the given number of guests active at the given time, and returns whether it
-- did; it is atomic per subconversation. It may purge rows of the
-- subconversation that expired at the given time, except those of the given
-- users (guests whose clients are still in the call, so that members can
-- still remove them). 'GetCallGuests' returns expired rows too.
data CallGuestStore m a where
  UpsertCallGuests :: ConvId -> SubConvId -> UTCTime -> Int -> [UserId] -> [StoredCallGuest] -> CallGuestStore m Bool
  GetCallGuests :: ConvId -> SubConvId -> CallGuestStore m [StoredCallGuest]
  DeleteCallGuest :: ConvId -> SubConvId -> UserId -> CallGuestStore m ()
  DeleteCallGuests :: ConvId -> SubConvId -> CallGuestStore m ()
  -- | The subconversations the user has a row in, expired or not.
  GetCallGuestSubConversations :: UserId -> CallGuestStore m [(ConvId, SubConvId)]

makeSem ''CallGuestStore
