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

-- | Postgres storage for team invitations and pending SCIM users.
--
-- Cassandra stores invitations with a row TTL (the invitation-code timeout)
-- and collapses multiple invites to the same (email, team) pair into a single
-- row (last invite wins).  Here the main @team_invitation@ table keeps every
-- invitation and carries an @expires_at@ column; the @expires_at > now()@
-- guard reproduces Cassandra's vanished-row semantics, and lookups by email
-- pick the latest invitation per (email, team) via @DISTINCT ON@.  The
-- denormalized @team_invitation_info@ and @team_invitation_email@ Cassandra
-- tables become plain indexes on @code@ and @email@.
--
-- Expired rows stay invisible to all reads via the @expires_at > now()@
-- predicates and are deleted by the background-worker job
-- @expire-team-invitations@ (Arbiter @expirations@ queue, garbage collection
-- only) via 'deleteExpiredTeamInvitations'.
-- Cassandra's @team_invitation_email@ index deletes hid newer invitations of
-- an (email, team) pair; the Postgres port intentionally keeps them visible.
--
-- SCIM invitation address claims (@scim_invitation_claim@) are always in
-- Postgres, whichever store holds the invitations themselves.
module Wire.InvitationStore.Postgres
  ( interpretInvitationStore,
    interpretInvitationStoreToPostgres,
    deleteExpiredTeamInvitations,
  )
where

import Cassandra (Client, ClientState, runClient)
import Data.Id (Id (..), InvitationId, TeamId, UserId)
import Data.Json.Util (toUTCTimeMillis)
import Data.Range (Range, fromRange)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Hasql.Pool (UsageError)
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Imports
import Polysemy
import Polysemy.Error (catch)
import UnliftIO.Exception (tryAny)
import Wire.API.PostgresMarshall
import Wire.API.Team.Role (Role)
import Wire.API.User (EmailAddress, InvitationCode, Name)
import Wire.API.User.EmailAddress ()
import Wire.InvitationStore
import Wire.InvitationStore.Cassandra qualified as Cas
import Wire.Postgres
import Wire.UserKeyStore (emailKeyUniq, mkEmailKey)

-- | The @team_invitation@ row as written by 'InsertInvitation'.
type InvitationRow =
  ( UUID, -- team
    UUID, -- invitation id
    Maybe Int32, -- role
    UTCTime, -- created_at
    Maybe UUID, -- created_by
    Text, -- email
    Maybe Text, -- name
    Text, -- code
    Int32 -- ttl seconds (expires_at = now() + ttl)
  )

-- | The @team_invitation@ row as read back from Postgres, before decoding
-- into 'StoredInvitation'.
type InvitationRowDb =
  ( UUID, -- team
    Maybe Int32, -- role
    UUID, -- invitation id
    UTCTime, -- created_at
    Maybe UUID, -- created_by
    Text, -- email
    Maybe Text, -- name
    Text -- code
  )

-- | Invitation records are in Cassandra; SCIM address claims are in Postgres.
interpretInvitationStore :: forall r. (PGConstraints r) => ClientState -> InterpreterFor InvitationStore r
interpretInvitationStore casClient = interpret $ \case
  InsertInvitation newInv timeout -> runCas $ Cas.insertInvitationImpl newInv timeout
  LookupInvitation tid iid -> runCas $ Cas.lookupInvitationImpl tid iid
  UpdateInvitationRole tid iid role -> runCas $ Cas.updateInvitationRoleImpl tid iid role
  LookupInvitationsByEmail email -> runCas $ Cas.lookupInvitationsByEmailImpl email
  ReserveScimInvitation tid email iid expiresAt ->
    reserveScimInvitationImpl (\t i -> runCas $ Cas.lookupInvitationImpl t i) tid email iid expiresAt
  CleanupScimInvitationClaims now ->
    -- tryAny catches synchronous lookup failures, not worker cancellation.
    cleanupScimInvitationClaimsImpl
      (\t i -> either (const False) isNothing <$> embed (tryAny (runClient casClient (Cas.lookupInvitationImpl t i))))
      now
  CompleteScimInvitation tid email iid -> completeScimInvitationImpl tid email iid
  CancelScimInvitation tid email iid -> cancelScimInvitationImpl tid email iid
  InsertPendingScimUser tid email uid -> runCas $ Cas.insertPendingScimUserImpl tid email uid
  LookupPendingScimUsers tid email -> runCas $ Cas.lookupPendingScimUsersImpl tid email
  DeletePendingScimUser tid email uid -> runCas $ Cas.deletePendingScimUserImpl tid email uid
  LookupInvitationByCode code -> runCas $ Cas.lookupInvitationByCodeImpl code
  LookupInvitationsPaginated mSize tid miid -> runCas $ Cas.lookupInvitationsPaginatedImpl mSize tid miid
  CountInvitations tid -> runCas $ Cas.countInvitationsImpl tid
  DeleteInvitation tid invId -> runCas $ Cas.deleteInvitationImpl tid invId
  DeleteAllTeamInvitations tid -> runCas $ Cas.deleteInvitationsImpl tid
  where
    runCas :: Client a -> Sem r a
    runCas = embed . runClient casClient

-- | Invitation records and SCIM address claims are both in Postgres.
interpretInvitationStoreToPostgres ::
  (PGConstraints r) =>
  InterpreterFor InvitationStore r
interpretInvitationStoreToPostgres = interpret $ \case
  InsertInvitation inv timeout -> do
    insertInvitationImpl (invitationTuple inv (round timeout))
    pure (insertInvToStoredInv inv)
  LookupInvitation tid iid ->
    lookupInvitationImpl (toUUID tid, toUUID iid)
  LookupInvitationByCode code ->
    lookupInvitationByCodeImpl code
  LookupInvitationsByEmail email ->
    lookupInvitationsByEmailImpl email
  InsertPendingScimUser tid email uid ->
    insertPendingScimUserImpl (toUUID tid, postgresMarshall email, toUUID uid)
  LookupPendingScimUsers tid email ->
    lookupPendingScimUsersImpl (toUUID tid, postgresMarshall email)
  DeletePendingScimUser tid email uid ->
    deletePendingScimUserImpl (toUUID tid, postgresMarshall email, toUUID uid)
  LookupInvitationsPaginated mSize tid miid ->
    lookupInvitationsPaginatedImpl mSize tid miid
  CountInvitations tid ->
    countInvitationImpl tid
  DeleteInvitation tid invId ->
    deleteInvitationImpl (toUUID tid, toUUID invId)
  DeleteAllTeamInvitations tid ->
    deleteInvitationsImpl tid
  UpdateInvitationRole tid iid role ->
    updateInvitationRoleImpl (toUUID tid, toUUID iid, postgresMarshall role)
  ReserveScimInvitation tid email iid expiresAt ->
    reserveScimInvitationImpl lookupPgInvitation tid email iid expiresAt
  CleanupScimInvitationClaims now ->
    -- A failed lookup keeps the claim, like the Cassandra lookup above.
    cleanupScimInvitationClaimsImpl
      (\t i -> (isNothing <$> lookupPgInvitation t i) `catch` \(_ :: UsageError) -> pure False)
      now
  CompleteScimInvitation tid email iid -> completeScimInvitationImpl tid email iid
  CancelScimInvitation tid email iid -> cancelScimInvitationImpl tid email iid
  where
    lookupPgInvitation tid iid = lookupInvitationImpl (toUUID tid, toUUID iid)

-- | Flatten an 'InsertInvitation' (plus the code timeout in seconds) into the
-- canonical row tuple.
invitationTuple :: InsertInvitation -> Int32 -> InvitationRow
invitationTuple (MkInsertInvitation invId teamId role createdAt createdBy email name code) ttl =
  ( toUUID teamId,
    toUUID invId,
    Just (postgresMarshall role),
    createdAt,
    toUUID <$> createdBy,
    postgresMarshall email,
    postgresMarshall <$> name,
    postgresMarshall code,
    ttl
  )

-- | Turn a raw row into a 'StoredInvitation'.
toStoredInvitation :: InvitationRowDb -> Either Text StoredInvitation
toStoredInvitation (team, role, invId, createdAt, createdBy, email, name, code) =
  MkStoredInvitation
    <$> Right (Id team)
    <*> traverse (postgresUnmarshall @Int32 @Role) role
    <*> Right (Id invId)
    <*> Right (toUTCTimeMillis createdAt)
    <*> Right (Id <$> createdBy)
    <*> postgresUnmarshall @Text @EmailAddress email
    <*> traverse (postgresUnmarshall @Text @Name) name
    <*> postgresUnmarshall @Text @InvitationCode code

-- | A row whose payload fails to decode is a schema drift, not a per-request
-- condition; surface it as an IO error.
decodeOrDie :: (Member (Embed IO) r) => Either Text StoredInvitation -> Sem r StoredInvitation
decodeOrDie = either (embed . fail . Text.unpack) pure

insertInvitationImpl :: (PGConstraints r) => InvitationRow -> Sem r ()
insertInvitationImpl = flip runStatement insertInvitationStatement

insertInvitationStatement :: Hasql.Statement InvitationRow ()
insertInvitationStatement =
  -- Invitation ids are freshly generated, so a conflict is not expected.
  -- Should one occur anyway, DO UPDATE (rather than DO NOTHING) keeps
  -- Cassandra's upsert semantics and guarantees that the row matches the
  -- 'StoredInvitation' returned by 'InsertInvitation'.
  [resultlessStatement|INSERT INTO team_invitation
                         (team, invitation_id, role, created_at, created_by, email, name, code, expires_at)
                       VALUES
                         ($1 :: uuid, $2 :: uuid, $3 :: int4?, $4 :: timestamptz, $5 :: uuid?, $6 :: text, $7 :: text?, $8 :: text, now() + make_interval(secs => $9 :: int4))
                       ON CONFLICT (team, invitation_id) DO UPDATE
                       SET role = ($3 :: int4?),
                           created_at = ($4 :: timestamptz),
                           created_by = ($5 :: uuid?),
                           email = ($6 :: text),
                           name = ($7 :: text?),
                           code = ($8 :: text),
                           expires_at = now() + make_interval(secs => $9 :: int4)
     |]

lookupInvitationImpl :: (PGConstraints r) => (UUID, UUID) -> Sem r (Maybe StoredInvitation)
lookupInvitationImpl key = do
  mRow <- runStatement key selectInvitationStatement
  traverse (decodeOrDie . toStoredInvitation) mRow

selectInvitationStatement :: Hasql.Statement (UUID, UUID) (Maybe InvitationRowDb)
selectInvitationStatement =
  [maybeStatement|SELECT (team :: uuid), (role :: int4?), (invitation_id :: uuid), (created_at :: timestamptz), (created_by :: uuid?), (email :: text), (name :: text?), (code :: text)
                  FROM team_invitation
                  WHERE team = ($1 :: uuid) AND invitation_id = ($2 :: uuid) AND expires_at > now()
                 |]

lookupInvitationByCodeImpl :: (PGConstraints r) => InvitationCode -> Sem r (Maybe StoredInvitation)
lookupInvitationByCodeImpl code = do
  mRow <- runStatement (postgresMarshall code) selectInvitationByCodeStatement
  traverse (decodeOrDie . toStoredInvitation) mRow

selectInvitationByCodeStatement :: Hasql.Statement Text (Maybe InvitationRowDb)
selectInvitationByCodeStatement =
  [maybeStatement|SELECT (team :: uuid), (role :: int4?), (invitation_id :: uuid), (created_at :: timestamptz), (created_by :: uuid?), (email :: text), (name :: text?), (code :: text)
                  FROM team_invitation
                  WHERE code = ($1 :: text) AND expires_at > now()
                  ORDER BY created_at DESC, invitation_id DESC
                  LIMIT 1
                 |]

lookupInvitationsByEmailImpl :: (PGConstraints r) => EmailAddress -> Sem r [StoredInvitation]
lookupInvitationsByEmailImpl email = do
  rows <- runStatement (postgresMarshall email) selectInvitationsByEmailStatement
  traverse (decodeOrDie . toStoredInvitation) (toList rows)

-- | One invitation per (email, team) pair — the latest one — reproducing
-- Cassandra's last-invite-wins @team_invitation_email@ table.
selectInvitationsByEmailStatement :: Hasql.Statement Text (Vector InvitationRowDb)
selectInvitationsByEmailStatement =
  [vectorStatement|SELECT DISTINCT ON (email, team) (team :: uuid), (role :: int4?), (invitation_id :: uuid), (created_at :: timestamptz), (created_by :: uuid?), (email :: text), (name :: text?), (code :: text)
                   FROM team_invitation
                   WHERE email = ($1 :: text) AND expires_at > now()
                   ORDER BY email, team, created_at DESC, invitation_id DESC
                  |]

lookupInvitationsPaginatedImpl ::
  (PGConstraints r) =>
  Maybe (Range 1 500 Int32) ->
  TeamId ->
  Maybe InvitationId ->
  Sem r (PaginatedResult [StoredInvitation])
lookupInvitationsPaginatedImpl mSize tid miid = do
  let pageSize = maybe 100 fromRange mSize
      fetchLimit = pageSize + 1
  rows <- case miid of
    Just ref ->
      runStatement
        (toUUID tid, toUUID ref, fetchLimit)
        selectInvitationsPaginatedFromStatement
    Nothing ->
      runStatement
        (toUUID tid, fetchLimit)
        selectInvitationsPaginatedStatement
  invitations <- traverse (decodeOrDie . toStoredInvitation) (take (fromIntegral pageSize) (toList rows))
  pure $
    if Vector.length rows > fromIntegral pageSize
      then PaginatedResultHasMore invitations
      else PaginatedResult invitations

selectInvitationsPaginatedStatement :: Hasql.Statement (UUID, Int32) (Vector InvitationRowDb)
selectInvitationsPaginatedStatement =
  [vectorStatement|SELECT (team :: uuid), (role :: int4?), (invitation_id :: uuid), (created_at :: timestamptz), (created_by :: uuid?), (email :: text), (name :: text?), (code :: text)
                   FROM team_invitation
                   WHERE team = ($1 :: uuid) AND expires_at > now()
                   ORDER BY invitation_id ASC
                   LIMIT ($2 :: int4)
                  |]

selectInvitationsPaginatedFromStatement :: Hasql.Statement (UUID, UUID, Int32) (Vector InvitationRowDb)
selectInvitationsPaginatedFromStatement =
  [vectorStatement|SELECT (team :: uuid), (role :: int4?), (invitation_id :: uuid), (created_at :: timestamptz), (created_by :: uuid?), (email :: text), (name :: text?), (code :: text)
                   FROM team_invitation
                   WHERE team = ($1 :: uuid) AND invitation_id > ($2 :: uuid) AND expires_at > now()
                   ORDER BY invitation_id ASC
                   LIMIT ($3 :: int4)
                  |]

countInvitationImpl :: (PGConstraints r) => TeamId -> Sem r Int64
countInvitationImpl = flip runStatement countInvitationStatement

countInvitationStatement :: Hasql.Statement TeamId Int64
countInvitationStatement =
  lmapPG
    [singletonStatement|SELECT count(*) :: int8 FROM team_invitation WHERE team = ($1 :: uuid) AND expires_at > now()
       |]

deleteInvitationImpl :: (PGConstraints r) => (UUID, UUID) -> Sem r ()
deleteInvitationImpl = flip runStatement deleteInvitationStatement

deleteInvitationStatement :: Hasql.Statement (UUID, UUID) ()
deleteInvitationStatement =
  [resultlessStatement|DELETE FROM team_invitation WHERE team = ($1 :: uuid) AND invitation_id = ($2 :: uuid)
     |]

-- | Only the role changes: the expiry is kept (the code's lifetime is not
-- renewed) and an expired or concurrently deleted invitation is not recreated.
updateInvitationRoleImpl :: (PGConstraints r) => (UUID, UUID, Int32) -> Sem r ()
updateInvitationRoleImpl = flip runStatement updateInvitationRoleStatement

updateInvitationRoleStatement :: Hasql.Statement (UUID, UUID, Int32) ()
updateInvitationRoleStatement =
  [resultlessStatement|UPDATE team_invitation SET role = ($3 :: int4)
     WHERE team = ($1 :: uuid) AND invitation_id = ($2 :: uuid) AND expires_at > now()
     |]

deleteInvitationsImpl :: (PGConstraints r) => TeamId -> Sem r ()
deleteInvitationsImpl = flip runStatement deleteInvitationsStatement

deleteInvitationsStatement :: Hasql.Statement TeamId ()
deleteInvitationsStatement =
  lmapPG
    [resultlessStatement|DELETE FROM team_invitation WHERE team = ($1 :: uuid)
     |]

insertPendingScimUserImpl :: (PGConstraints r) => (UUID, Text, UUID) -> Sem r ()
insertPendingScimUserImpl = flip runStatement insertPendingScimUserStatement

insertPendingScimUserStatement :: Hasql.Statement (UUID, Text, UUID) ()
insertPendingScimUserStatement =
  [resultlessStatement|INSERT INTO team_scim_pending_user_email (team, email, user_id)
                       VALUES ($1 :: uuid, $2 :: text, $3 :: uuid)
                       ON CONFLICT (team, email, user_id) DO NOTHING
     |]

lookupPendingScimUsersImpl :: (PGConstraints r) => (UUID, Text) -> Sem r [UserId]
lookupPendingScimUsersImpl key = map Id . toList <$> runStatement key lookupPendingScimUsersStatement

lookupPendingScimUsersStatement :: Hasql.Statement (UUID, Text) (Vector UUID)
lookupPendingScimUsersStatement =
  lmapPG
    [vectorStatement|SELECT (user_id :: uuid) FROM team_scim_pending_user_email
                     WHERE team = ($1 :: uuid) AND email = ($2 :: text)
                     ORDER BY user_id ASC
                    |]

deletePendingScimUserImpl :: (PGConstraints r) => (UUID, Text, UUID) -> Sem r ()
deletePendingScimUserImpl = flip runStatement deletePendingScimUserStatement

deletePendingScimUserStatement :: Hasql.Statement (UUID, Text, UUID) ()
deletePendingScimUserStatement =
  [resultlessStatement|DELETE FROM team_scim_pending_user_email
                       WHERE team = ($1 :: uuid) AND email = ($2 :: text) AND user_id = ($3 :: uuid)
     |]

-- | Claim the SCIM invitation slot of an (email, team) pair. A completed
-- claim is taken over only when its invitation, looked up with the given
-- function, has disappeared.
reserveScimInvitationImpl ::
  (PGConstraints r) =>
  (TeamId -> InvitationId -> Sem r (Maybe StoredInvitation)) ->
  TeamId ->
  EmailAddress ->
  InvitationId ->
  UTCTime ->
  Sem r Bool
reserveScimInvitationImpl lookupInv tid email iid expiresAt = do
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
      existing <- lookupInv tid (Id previous)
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

-- | Delete the expired claims whose invitation is gone, as told by the given
-- function (which answers 'False' when the lookup fails). Page by the last
-- checked row, including when it was retained, so old live invitations or
-- failed lookups do not starve the rest of the sweep.
cleanupScimInvitationClaimsImpl ::
  (PGConstraints r) =>
  (TeamId -> InvitationId -> Sem r Bool) ->
  UTCTime ->
  Sem r ()
cleanupScimInvitationClaimsImpl invitationIsGone now = do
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
        gone <- invitationIsGone (Id team) (Id invitation)
        when gone $
          runStatement (team, email, invitation, status, expiresAt) $
            [resultlessStatement|
              DELETE FROM scim_invitation_claim
              WHERE team = $1 :: uuid AND email = $2 :: text AND invitation = $3 :: uuid
                AND claim_status = $4 :: int4 AND expires_at = $5 :: timestamptz
            |]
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

-- | Deletes at most @batchSize@ team invitations whose code has expired (they
-- are invisible to every read path) and returns how many were deleted. The
-- @expire-team-invitations@ background-worker job calls this once per run
-- with a fixed batch size. The predicate is served by
-- @team_invitation_expires_at_idx@; rows locked by a concurrent writer are
-- skipped and picked up by a later run.
deleteExpiredTeamInvitations :: (PGConstraints r) => Word32 -> Sem r Int64
deleteExpiredTeamInvitations batchSize = runStatement (fromIntegral batchSize) deleteExpiredStatement
  where
    deleteExpiredStatement :: Hasql.Statement Int32 Int64
    deleteExpiredStatement =
      [rowsAffectedStatement|
      DELETE FROM team_invitation
      WHERE (team, invitation_id) IN (
        SELECT team, invitation_id FROM team_invitation
        WHERE expires_at < now()
        LIMIT ($1 :: int4)
        FOR UPDATE SKIP LOCKED
      )
    |]
