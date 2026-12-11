-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.MockInterpreters.InvitationStore where

import Data.Id (InvitationId, TeamId, UserId)
import Data.Map (alter, elems, (!?))
import Data.Map qualified as M
import Data.Range (fromRange)
import Imports hiding ((!?))
import Polysemy
import Polysemy.State (State, get, gets, modify)
import Wire.API.User (EmailAddress, InvitationCode (..))
import Wire.InvitationStore
import Wire.InvitationStore qualified as Stored (StoredInvitation (role))
import Wire.UserKeyStore (emailKeyUniq, mkEmailKey)

inMemoryInvitationStoreInterpreter ::
  forall r.
  ( Member (State (Map (TeamId, InvitationId) StoredInvitation)) r,
    Member (State (Map (InvitationCode) StoredInvitation)) r,
    Member (State (Map (TeamId, EmailAddress) [UserId])) r,
    Member (State (Map (TeamId, Text) (InvitationId, Bool))) r
  ) =>
  InterpreterFor InvitationStore r
inMemoryInvitationStoreInterpreter = interpret \case
  InsertInvitation inv _timeout ->
    let -- NB: timeout is not taken into account, mock invitations live forever.
        modByIds :: Map (TeamId, InvitationId) StoredInvitation -> Map (TeamId, InvitationId) StoredInvitation
        modByIds = alter (\_ -> Just $ insertInvToStoredInv inv) (inv.teamId, inv.invitationId)

        modByCode :: Map (InvitationCode) StoredInvitation -> Map (InvitationCode) StoredInvitation
        modByCode = alter (\_ -> Just $ insertInvToStoredInv inv) inv.code
     in do
          modify modByIds
          modify modByCode
          fromJust <$> gets (!? inv.code)
  LookupInvitation tid iid -> gets (!? (tid, iid))
  UpdateInvitationRole tid iid role -> do
    inv <- gets @(Map (TeamId, InvitationId) StoredInvitation) (!? (tid, iid))
    for_ inv $ \i -> do
      let updated = i {Stored.role = Just role}
      modify @(Map (TeamId, InvitationId) StoredInvitation) (M.insert (tid, iid) updated)
      modify @(Map InvitationCode StoredInvitation) (M.insert i.code updated)
  LookupInvitationByCode iid -> gets (!? iid)
  LookupInvitationsByEmail em ->
    let c i = guard (i.email == em) $> i
     in mapMaybe c . elems <$> get @(Map (TeamId, InvitationId) _)
  CleanupInvitationEmailClaims _ -> error "CleanupInvitationEmailClaims"
  ReserveInvitationEmail tid email iid _expiresAt -> do
    let key = (tid, emailKeyUniq (mkEmailKey email))
    previous <- gets (!? key)
    available <- case previous of
      Nothing -> pure True
      Just (old, True) -> gets @(Map (TeamId, InvitationId) StoredInvitation) (M.notMember (tid, old))
      Just (_, False) -> pure False
    when available $ modify (M.insert key (iid, False))
    pure available
  CompleteInvitationEmailClaim tid email iid ->
    modify $ M.adjust (\claim@(owner, _) -> if owner == iid then (iid, True) else claim) (tid, emailKeyUniq (mkEmailKey email))
  CancelInvitationEmailClaim tid email iid ->
    modify $ M.update (\claim -> if claim == (iid, False) then Nothing else Just claim) (tid, emailKeyUniq (mkEmailKey email))
  InsertPendingScimUser tid email uid ->
    modify @(Map (TeamId, EmailAddress) [UserId]) (M.insertWith (++) (tid, email) [uid])
  LookupPendingScimUsers tid email ->
    gets @(Map (TeamId, EmailAddress) [UserId]) (fromMaybe [] . (!? (tid, email)))
  DeletePendingScimUser tid email uid ->
    modify @(Map (TeamId, EmailAddress) [UserId]) $
      M.alter
        ( \case
            Nothing -> Nothing
            Just uids -> case filter (/= uid) uids of
              [] -> Nothing
              remaining -> Just remaining
        )
        (tid, email)
  LookupInvitationsPaginated mSize tid cursor -> do
    invitations <- gets @(Map (TeamId, InvitationId) StoredInvitation) elems
    let matching = sortOn (.invitationId) $ filter (\inv -> inv.teamId == tid && maybe True (< inv.invitationId) cursor) invitations
        size = fromIntegral $ maybe 100 fromRange mSize
        page = take size matching
    pure $ if length matching > size then PaginatedResultHasMore page else PaginatedResult page
  CountInvitations tid ->
    gets @(Map (TeamId, InvitationId) StoredInvitation)
      (fromIntegral . M.size . M.filterWithKey (\(tid', _) _v -> tid == tid'))
  DeleteInvitation _tid _invId -> error "DeleteInvitation"
  DeleteAllTeamInvitations _tid -> error "DeleteAllTeamInvitations"
