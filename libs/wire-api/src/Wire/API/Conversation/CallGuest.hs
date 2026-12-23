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

-- | Call guests: local users invited into the conference subconversation of an
-- MLS 1:1 conversation without being members of the 1:1 itself.
module Wire.API.Conversation.CallGuest
  ( CallGuest (..),
    CallGuestList (..),
    AddCallGuestsRequest (..),
    CallGuestAdd (..),
    CallGuestRemove (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Id
import Data.Json.Util
import Data.OpenApi qualified as S
import Data.Qualified
import Data.Schema
import Imports
import Wire.API.MLS.SubConversation
import Wire.Arbitrary (Arbitrary, GenericUniform (..))

-- | A user invited into the call of a conversation.
data CallGuest = CallGuest
  { qualifiedId :: Qualified UserId,
    inviter :: Qualified UserId,
    createdAt :: UTCTimeMillis,
    expiresAt :: UTCTimeMillis
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform CallGuest)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema CallGuest

instance ToSchema CallGuest where
  schema =
    object $
      CallGuest
        <$> (.qualifiedId) .= field "qualified_id" schema
        <*> (.inviter) .= field "inviter" schema
        <*> (.createdAt) .= field "created_at" schema
        <*> (.expiresAt) .= field "expires_at" schema

-- | The current (non-expired) guests of a call.
newtype CallGuestList = CallGuestList
  { guests :: [CallGuest]
  }
  deriving stock (Eq, Show, Generic)
  deriving newtype (Arbitrary)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema CallGuestList

instance ToSchema CallGuestList where
  schema =
    object $
      CallGuestList
        <$> (.guests) .= field "guests" (array schema)

-- | Request body to invite users into a call.
newtype AddCallGuestsRequest = AddCallGuestsRequest
  { qualifiedUsers :: [Qualified UserId]
  }
  deriving stock (Eq, Show, Generic)
  deriving newtype (Arbitrary)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema AddCallGuestsRequest

instance ToSchema AddCallGuestsRequest where
  schema =
    object $
      AddCallGuestsRequest
        <$> (.qualifiedUsers) .= field "qualified_users" (array schema)

-- | Data of the @conversation.call-guest-add@ event: the newly added guests.
data CallGuestAdd = CallGuestAdd
  { subconv :: SubConvId,
    guests :: [CallGuest]
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform CallGuestAdd)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema CallGuestAdd

instance ToSchema CallGuestAdd where
  schema =
    object $
      CallGuestAdd
        <$> (.subconv) .= field "subconv" schema
        <*> (.guests) .= field "guests" (array schema)

-- | Data of the @conversation.call-guest-remove@ event: the removed guests.
data CallGuestRemove = CallGuestRemove
  { subconv :: SubConvId,
    qualifiedUsers :: [Qualified UserId]
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform CallGuestRemove)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema CallGuestRemove

instance ToSchema CallGuestRemove where
  schema =
    object $
      CallGuestRemove
        <$> (.subconv) .= field "subconv" schema
        <*> (.qualifiedUsers) .= field "qualified_users" (array schema)
