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
{-# LANGUAGE QuasiQuotes #-}

module Wire.InvitationStore.Postgres
  ( interpretInvitationStore,
  )
where

import Cassandra (Client, ClientState, runClient)
import Data.Id
import Data.Time.Clock (UTCTime)
import Data.Vector qualified as Vector
import Hasql.TH (maybeStatement, resultlessStatement, vectorStatement)
import Imports
import Polysemy
import UnliftIO.Exception (tryAny)
import Wire.API.User (EmailAddress)
import Wire.InvitationStore
import Wire.InvitationStore.Cassandra
import Wire.Postgres (PGConstraints, runStatement)
import Wire.UserKeyStore (emailKeyUniq, mkEmailKey)

-- | Invitation records are still in Cassandra; manual and SCIM address claims are in Postgres.
-- Keep the physical table name @scim_invitation_claim@ so old and new Brig
-- versions can use the same claims during a rollout.
interpretInvitationStore :: forall r. (PGConstraints r) => ClientState -> InterpreterFor InvitationStore r
interpretInvitationStore casClient = interpret $ \case
  InsertInvitation newInv timeout -> runCas $ insertInvitationImpl newInv timeout
  LookupInvitation tid iid -> runCas $ lookupInvitationImpl tid iid
  UpdateInvitationRole tid iid role -> runCas $ updateInvitationRoleImpl tid iid role
  LookupInvitationsByEmail email -> runCas $ lookupInvitationsByEmailImpl email
  ReserveInvitationEmail tid email iid expiresAt -> reserveInvitationEmailImpl casClient tid email iid expiresAt
  CleanupInvitationEmailClaims now -> cleanupInvitationEmailClaimsImpl casClient now
  CompleteInvitationEmailClaim tid email iid -> completeInvitationEmailClaimImpl tid email iid
  CancelInvitationEmailClaim tid email iid -> cancelInvitationEmailClaimImpl tid email iid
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

reserveInvitationEmailImpl :: (PGConstraints r) => ClientState -> TeamId -> EmailAddress -> InvitationId -> UTCTime -> Sem r Bool
reserveInvitationEmailImpl casClient tid email iid expiresAt = do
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
cleanupInvitationEmailClaimsImpl :: (PGConstraints r) => ClientState -> UTCTime -> Sem r ()
cleanupInvitationEmailClaimsImpl casClient now = do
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

cancelInvitationEmailClaimImpl :: (PGConstraints r) => TeamId -> EmailAddress -> InvitationId -> Sem r ()
cancelInvitationEmailClaimImpl tid email iid =
  runStatement (toUUID tid, emailKeyUniq (mkEmailKey email), toUUID iid) $
    [resultlessStatement|
      DELETE FROM scim_invitation_claim
      WHERE team = $1 :: uuid AND email = $2 :: text
        AND invitation = $3 :: uuid AND claim_status = 0
    |]

completeInvitationEmailClaimImpl :: (PGConstraints r) => TeamId -> EmailAddress -> InvitationId -> Sem r ()
completeInvitationEmailClaimImpl tid email iid =
  runStatement (toUUID tid, emailKeyUniq (mkEmailKey email), toUUID iid) $
    [resultlessStatement|
      UPDATE scim_invitation_claim SET claim_status = 1
      WHERE team = $1 :: uuid AND email = $2 :: text
        AND invitation = $3 :: uuid AND claim_status = 0
    |]
