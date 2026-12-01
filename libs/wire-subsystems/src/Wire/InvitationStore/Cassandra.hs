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
{-# LANGUAGE QuasiQuotes #-}

module Wire.InvitationStore.Cassandra
  ( interpretInvitationStore,
  )
where

import Cassandra
import Control.Monad.Trans.Maybe
import Data.Conduit (runConduit, (.|))
import Data.Conduit.List qualified as Conduit
import Data.Id
import Data.Json.Util (UTCTimeMillis)
import Data.Range (Range, fromRange)
import Database.CQL.Protocol (Record (..), TupleType, asRecord)
import Data.Vector qualified as Vector
import Hasql.TH (maybeStatement, resultlessStatement, vectorStatement)
import Imports
import Polysemy
import UnliftIO.Async (pooledMapConcurrentlyN_)
import UnliftIO.Exception (tryAny)
import Util.Timeout
import Wire.API.Team.Role (Role)
import Wire.API.User
import Wire.InvitationStore
import Wire.Postgres (PGConstraints, runStatement)
import Wire.UserKeyStore (emailKeyUniq, mkEmailKey)

-- | Invitation records are in Cassandra; new SCIM address claims are in Postgres.
interpretInvitationStore :: forall r. (PGConstraints r) => ClientState -> InterpreterFor InvitationStore r
interpretInvitationStore casClient = interpret $ \case
  InsertInvitation newInv timeout -> runCas $ insertInvitationImpl newInv timeout
  LookupInvitation tid iid -> runCas $ lookupInvitationImpl tid iid
  UpdateInvitationRole tid iid role -> runCas $ updateInvitationRoleImpl tid iid role
  LookupInvitationsByEmail email -> runCas $ lookupInvitationsByEmailImpl email
  ReserveScimInvitation tid email iid expiresAt -> reserveScimInvitationImpl casClient tid email iid expiresAt
  CleanupScimInvitationClaims now -> cleanupScimInvitationClaimsImpl casClient now
  CompleteScimInvitation tid email iid -> completeScimInvitationImpl tid email iid
  CancelScimInvitation tid email iid -> cancelScimInvitationImpl tid email iid
  InsertPendingScimUser tid email uid -> runCas $ insertPendingScimUserImpl tid email uid
  LookupPendingScimUsers tid email -> runCas $ lookupPendingScimUsersImpl tid email
  DeletePendingScimUser tid email uid -> runCas $ deletePendingScimUserImpl tid email uid
  LookupInvitationByCode code -> runCas $ lookupInvitationByCodeImpl code
  LookupInvitationsPaginated mSize tid miid -> runCas $ lookupInvitationsPaginatedImpl mSize tid miid
  CountInvitations tid -> runCas $ countInvitationsImpl tid
  DeleteInvitation tid invId -> runCas $ deleteInvitationImpl tid invId
  DeleteAllTeamInvitations tid -> runCas $ deleteInvitationsImpl tid
  where
    runCas :: Client a -> Sem r a
    runCas = embed . runClient casClient

insertInvitationImpl ::
  InsertInvitation ->
  -- | The timeout for the invitation code.
  Timeout ->
  Client StoredInvitation
insertInvitationImpl (insertInvToStoredInv -> inv@(MkStoredInvitation teamId role invId now uid email name code)) timeout = do
  retry x5 . batch $ do
    setType BatchLogged
    setConsistency LocalQuorum
    addPrepQuery cqlInsert (teamId, role, invId, now, uid, email, name, code, round timeout)
    addPrepQuery cqlInsertInfo (code, teamId, invId, round timeout)
    addPrepQuery cqlInsertByEmail (email, teamId, invId, code, round timeout)
  pure inv
  where
    cqlInsert :: PrepQuery W (TeamId, Maybe Role, InvitationId, UTCTimeMillis, Maybe UserId, EmailAddress, Maybe Name, InvitationCode, Int32) ()
    cqlInsert =
      [sql|
        INSERT INTO team_invitation (team, role, id, created_at, created_by, email, name, code) VALUES (?, ?, ?, ?, ?, ?, ?, ?) USING TTL ?
      |]
    cqlInsertInfo :: PrepQuery W (InvitationCode, TeamId, InvitationId, Int32) ()
    cqlInsertInfo =
      [sql|
            INSERT INTO team_invitation_info (code, team, id) VALUES (?, ?, ?) USING TTL ?
          |]
    -- Note: the edge case of multiple invites to the same team by different admins from the
    -- same team results in last-invite-wins in the team_invitation_email table.
    cqlInsertByEmail :: PrepQuery W (EmailAddress, TeamId, InvitationId, InvitationCode, Int32) ()
    cqlInsertByEmail =
      [sql|
            INSERT INTO team_invitation_email (email, team, invitation, code) VALUES (?, ?, ?, ?) USING TTL ?
          |]

-- Do not rewrite the invitation: that would renew its code's lifetime. The
-- conditional update also prevents recreating a concurrently deleted invitation.
updateInvitationRoleImpl :: TeamId -> InvitationId -> Role -> Client ()
updateInvitationRoleImpl tid iid role = do
  remaining <- retry x1 $ query1 ttlQuery (params LocalQuorum (tid, iid))
  for_ (remaining >>= runIdentity) $ \ttl ->
    when (ttl > 0) $
      void . retry x5 $
        trans updateQuery (params LocalQuorum (ttl, role, tid, iid))
  where
    ttlQuery :: PrepQuery R (TeamId, InvitationId) (Identity (Maybe Int32))
    ttlQuery = "SELECT TTL(code) FROM team_invitation WHERE team = ? AND id = ?"
    updateQuery :: PrepQuery W (Int32, Role, TeamId, InvitationId) Row
    updateQuery = "UPDATE team_invitation USING TTL ? SET role = ? WHERE team = ? AND id = ? IF EXISTS"

lookupInvitationsPaginatedImpl :: Maybe (Range 1 500 Int32) -> TeamId -> Maybe InvitationId -> Client (PaginatedResult [StoredInvitation])
lookupInvitationsPaginatedImpl mSize tid miid = do
  page <- retry x1 case miid of
    Just ref -> paginate cqlSelectFrom (paramsP LocalQuorum (tid, ref) (pageSize + 1))
    Nothing -> paginate cqlSelect (paramsP LocalQuorum (Identity tid) (pageSize + 1))
  pure $ mkPage (hasMore page) $ map asRecord $ trim page
  where
    pageSize :: Int32
    pageSize = maybe 100 fromRange mSize

    trim :: Page a -> [a]
    trim p = take (fromIntegral pageSize) (result p)

    mkPage more invs = if more then PaginatedResultHasMore invs else PaginatedResult invs

    cqlSelect :: PrepQuery R (Identity TeamId) (TeamId, Maybe Role, InvitationId, UTCTimeMillis, Maybe UserId, EmailAddress, Maybe Name, InvitationCode)
    cqlSelect =
      [sql|
      SELECT team, role, id, created_at, created_by, email, name, code FROM team_invitation WHERE team = ? ORDER BY id ASC
      |]
    cqlSelectFrom :: PrepQuery R (TeamId, InvitationId) (TeamId, Maybe Role, InvitationId, UTCTimeMillis, Maybe UserId, EmailAddress, Maybe Name, InvitationCode)
    cqlSelectFrom =
      [sql|
      SELECT team, role, id, created_at, created_by, email, name, code FROM team_invitation WHERE team = ? AND id > ? ORDER BY id ASC
      |]

countInvitationsImpl :: TeamId -> Client (Int64)
countInvitationsImpl t =
  maybe 0 runIdentity
    <$> retry x1 (query1 cql (params LocalQuorum (Identity t)))
  where
    cql :: PrepQuery R (Identity TeamId) (Identity Int64)
    cql = [sql| SELECT count(*) FROM team_invitation WHERE team = ?|]

lookupInvitationByCodeImpl :: InvitationCode -> Client (Maybe StoredInvitation)
lookupInvitationByCodeImpl code = runMaybeT do
  (teamId, invId, _) <-
    MaybeT $
      retry x1 (query1 cqlInfo (params LocalQuorum (Identity code)))
  MaybeT $ fmap asRecord <$> retry x1 (query1 cqlMain (params LocalQuorum (teamId, invId)))
  where
    cqlInfo :: PrepQuery R (Identity InvitationCode) (TeamId, InvitationId, InvitationCode)
    cqlInfo =
      [sql|
      SELECT team, id, code FROM team_invitation_info WHERE code = ?
      |]
    cqlMain :: PrepQuery R (TeamId, InvitationId) (TupleType StoredInvitation)
    cqlMain =
      [sql|
      SELECT team, role, id, created_at, created_by, email, name, code FROM team_invitation WHERE team = ? AND id = ?
      |]

lookupInvitationsByEmailImpl :: EmailAddress -> Client [StoredInvitation]
lookupInvitationsByEmailImpl email = do
  infoList <-
    retry x1 (query cqlInfo (params LocalQuorum (Identity email)))
  fmap catMaybes $ forM infoList $ \(tid, invId, _invCode) ->
    fmap asRecord <$> retry x1 (query1 cqlMain (params LocalQuorum (tid, invId)))
  where
    cqlInfo :: PrepQuery R (Identity EmailAddress) (TeamId, InvitationId, InvitationCode)
    cqlInfo =
      [sql|
      SELECT team, invitation, code FROM team_invitation_email WHERE email = ?
      |]
    cqlMain :: PrepQuery R (TeamId, InvitationId) (TupleType StoredInvitation)
    cqlMain =
      [sql|
      SELECT team, role, id, created_at, created_by, email, name, code FROM team_invitation WHERE team = ? AND id = ?
      |]

reserveScimInvitationImpl :: (PGConstraints r) => ClientState -> TeamId -> EmailAddress -> InvitationId -> UTCTime -> Sem r Bool
reserveScimInvitationImpl casClient tid email iid expiresAt = do
  let team = toUUID tid
      key = emailKeyUniq (mkEmailKey email)
      invitation = toUUID iid
  current <-
    runStatement (team, key) $
      [maybeStatement|
        SELECT invitation :: uuid, claim_status :: int4
        FROM scim_invitation_claim WHERE team = $1 :: uuid AND email = $2 :: text
      |]
  case current of
    Nothing ->
      isJust
        <$> runStatement
          (team, key, invitation, expiresAt)
          [maybeStatement|
          INSERT INTO scim_invitation_claim (team, email, invitation, claim_status, expires_at)
          VALUES ($1 :: uuid, $2 :: text, $3 :: uuid, 0, $4 :: timestamptz)
          ON CONFLICT (team, email) DO NOTHING
          RETURNING invitation :: uuid
        |]
    Just (previous, 1) -> do
      -- A completed invitation can disappear through expiry, revocation or registration.
      -- A missing invitation says nothing about whether an unfinished claim is still live.
      existing <- embed $ runClient casClient (lookupInvitationImpl tid (Id previous))
      if isNothing existing
        then
          isJust
            <$> runStatement
              (team, key, invitation, previous, expiresAt)
              [maybeStatement|
            UPDATE scim_invitation_claim SET invitation = $3 :: uuid, claim_status = 0, expires_at = $5 :: timestamptz
            WHERE team = $1 :: uuid AND email = $2 :: text
              AND invitation = $4 :: uuid AND claim_status = 1
            RETURNING invitation :: uuid
          |]
        else pure False
    Just _ -> pure False

-- | Page by the last checked row, including when it was retained, so old
-- live invitations or failed lookups do not starve the rest of the sweep.
cleanupScimInvitationClaimsImpl :: (PGConstraints r) => ClientState -> UTCTime -> Sem r ()
cleanupScimInvitationClaimsImpl casClient now = do
  firstPage <-
    runStatement now $
      [vectorStatement|
        SELECT expires_at :: timestamptz, team :: uuid, email :: text, invitation :: uuid, claim_status :: int4
        FROM scim_invitation_claim
        WHERE expires_at <= $1 :: timestamptz
        ORDER BY expires_at, team, email LIMIT 100
      |]
  go firstPage
  where
    go page = do
      for_ page $ \(expiresAt, team, email, invitation, status) -> do
        -- tryAny catches synchronous lookup failures, not worker cancellation.
        found <- embed $ tryAny $ runClient casClient (lookupInvitationImpl (Id team) (Id invitation))
        case found of
          Right Nothing ->
            runStatement (team, email, invitation, status, expiresAt) $
              [resultlessStatement|
                DELETE FROM scim_invitation_claim
                WHERE team = $1 :: uuid AND email = $2 :: text AND invitation = $3 :: uuid
                  AND claim_status = $4 :: int4 AND expires_at = $5 :: timestamptz
              |]
          _ -> pure ()
      when (Vector.length page == 100) $ do
        let (expiresAt, team, email, _, _) = Vector.last page
        nextPage <-
          runStatement (now, expiresAt, team, email) $
            [vectorStatement|
              SELECT expires_at :: timestamptz, team :: uuid, email :: text, invitation :: uuid, claim_status :: int4
              FROM scim_invitation_claim
              WHERE expires_at <= $1 :: timestamptz
                AND (expires_at, team, email) > ($2 :: timestamptz, $3 :: uuid, $4 :: text)
              ORDER BY expires_at, team, email LIMIT 100
            |]
        go nextPage

cancelScimInvitationImpl :: (PGConstraints r) => TeamId -> EmailAddress -> InvitationId -> Sem r ()
cancelScimInvitationImpl tid email iid =
  runStatement (toUUID tid, emailKeyUniq (mkEmailKey email), toUUID iid) $
    [resultlessStatement|
      DELETE FROM scim_invitation_claim
      WHERE team = $1 :: uuid AND email = $2 :: text
        AND invitation = $3 :: uuid AND claim_status = 0
    |]

completeScimInvitationImpl :: (PGConstraints r) => TeamId -> EmailAddress -> InvitationId -> Sem r ()
completeScimInvitationImpl tid email iid =
  runStatement (toUUID tid, emailKeyUniq (mkEmailKey email), toUUID iid) $
    [resultlessStatement|
      UPDATE scim_invitation_claim SET claim_status = 1
      WHERE team = $1 :: uuid AND email = $2 :: text
        AND invitation = $3 :: uuid AND claim_status = 0
    |]

insertPendingScimUserImpl :: TeamId -> EmailAddress -> UserId -> Client ()
insertPendingScimUserImpl team email uid =
  retry x5 $ write cql (params LocalQuorum (team, email, uid))
  where
    cql :: PrepQuery W (TeamId, EmailAddress, UserId) ()
    cql =
      [sql|
        INSERT INTO team_scim_pending_user_email (team, email, user) VALUES (?, ?, ?)
      |]

lookupPendingScimUsersImpl :: TeamId -> EmailAddress -> Client [UserId]
lookupPendingScimUsersImpl team email =
  map runIdentity <$> retry x1 (query cql (params LocalQuorum (team, email)))
  where
    cql :: PrepQuery R (TeamId, EmailAddress) (Identity UserId)
    cql =
      [sql|
        SELECT user FROM team_scim_pending_user_email WHERE team = ? AND email = ?
      |]

deletePendingScimUserImpl :: TeamId -> EmailAddress -> UserId -> Client ()
deletePendingScimUserImpl team email uid =
  retry x5 $ write cql (params LocalQuorum (team, email, uid))
  where
    cql :: PrepQuery W (TeamId, EmailAddress, UserId) ()
    cql =
      [sql|
        DELETE FROM team_scim_pending_user_email WHERE team = ? AND email = ? AND user = ?
      |]

lookupInvitationImpl :: TeamId -> InvitationId -> Client (Maybe StoredInvitation)
lookupInvitationImpl tid iid =
  fmap asRecord
    <$> retry x1 (query1 cql (params LocalQuorum (tid, iid)))
  where
    cql :: PrepQuery R (TeamId, InvitationId) (TupleType StoredInvitation)
    cql =
      [sql|
      SELECT team, role, id, created_at, created_by, email, name, code FROM team_invitation WHERE team = ? AND id = ?
      |]

deleteInvitationImpl :: TeamId -> InvitationId -> Client ()
deleteInvitationImpl teamId invId = do
  codeEmail <- lookupInvitationCodeEmail
  case codeEmail of
    Just (invCode, invEmail) -> retry x5 . batch $ do
      setType BatchLogged
      setConsistency LocalQuorum
      addPrepQuery cqlInvitation (teamId, invId)
      addPrepQuery cqlInvitationInfo (Identity invCode)
      addPrepQuery cqlInvitationEmail (invEmail, teamId)
    Nothing ->
      retry x5 $ write cqlInvitation (params LocalQuorum (teamId, invId))
  where
    lookupInvitationCodeEmail :: Client (Maybe (InvitationCode, EmailAddress))
    lookupInvitationCodeEmail = retry x1 (query1 cqlInvitationCodeEmail (params LocalQuorum (teamId, invId)))

    cqlInvitation :: PrepQuery W (TeamId, InvitationId) ()
    cqlInvitation =
      [sql|
        DELETE FROM team_invitation where team = ? AND id = ?
      |]

    cqlInvitationInfo :: PrepQuery W (Identity InvitationCode) ()
    cqlInvitationInfo =
      [sql|
        DELETE FROM team_invitation_info WHERE code = ?
      |]

    cqlInvitationEmail :: PrepQuery W (EmailAddress, TeamId) ()
    cqlInvitationEmail =
      [sql|
        DELETE FROM team_invitation_email WHERE email = ? AND team = ?
      |]

    cqlInvitationCodeEmail :: PrepQuery R (TeamId, InvitationId) (InvitationCode, EmailAddress)
    cqlInvitationCodeEmail =
      [sql|
        SELECT code, email FROM team_invitation WHERE team = ? AND id = ?
      |]

deleteInvitationsImpl :: TeamId -> Client ()
deleteInvitationsImpl teamId =
  runConduit $
    paginateC cqlSelect (paramsP LocalQuorum (Identity teamId) 100) x1
      .| Conduit.mapM_ (pooledMapConcurrentlyN_ 16 (deleteInvitationImpl teamId . runIdentity))
  where
    cqlSelect :: PrepQuery R (Identity TeamId) (Identity InvitationId)
    cqlSelect = "SELECT id FROM team_invitation WHERE team = ? ORDER BY id ASC"
