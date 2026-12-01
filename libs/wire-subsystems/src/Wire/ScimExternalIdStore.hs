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

module Wire.ScimExternalIdStore
  ( ScimExternalIdStore (..),
    insert,
    lookup,
    delete,
    insertStatus,
    lookupStatus,
    reserveCreation,
    cancelCreation,
    completeCreation,
  )
where

import Data.Id (TeamId, UserId)
import Data.Text
import Imports (Bool, Maybe, Show)
import Polysemy
import Polysemy.Check (deriveGenericK)
import Wire.API.User.Scim

data ScimExternalIdStore m a where
  Insert :: TeamId -> Text -> UserId -> ScimExternalIdStore m ()
  Lookup :: TeamId -> Text -> ScimExternalIdStore m (Maybe UserId)
  Delete :: TeamId -> Text -> ScimExternalIdStore m ()
  -- NB: the fact that we are using `Email` in some cases here and `ValidScimId` in others has historical reasons (this table was only used for non-saml accounts in the past, now it is used for *all* scim-managed accounts).  the interface would work equally well with just `Text` here (for unvalidated scim external id).
  InsertStatus :: TeamId -> ValidScimId -> UserId -> ScimUserCreationStatus -> ScimExternalIdStore m ()
  LookupStatus :: TeamId -> ValidScimId -> ScimExternalIdStore m (Maybe (UserId, ScimUserCreationStatus))
  -- | Claim a team's external ID for the new user ID.  Pass 'Nothing'
  -- to claim only an unused ID, or pass the previously mapped user ID
  -- after verifying that Brig reports that user as missing or
  -- deleted.  For example, an unaccepted invitation can expire and
  -- leave a stale mapping.  The replacement succeeds only if the
  -- mapping still points to that previous user.
  ReserveCreation :: TeamId -> ValidScimId -> Maybe UserId -> UserId -> ScimExternalIdStore m Bool
  -- | Release an in-progress reservation after a confirmed side-effect-free rejection.
  CancelCreation :: TeamId -> ValidScimId -> UserId -> ScimExternalIdStore m ()
  -- | Publish a completed creation only if it still owns the reservation.
  CompleteCreation :: TeamId -> ValidScimId -> UserId -> ScimExternalIdStore m Bool

deriving instance Show (ScimExternalIdStore m a)

makeSem ''ScimExternalIdStore
deriveGenericK ''ScimExternalIdStore
