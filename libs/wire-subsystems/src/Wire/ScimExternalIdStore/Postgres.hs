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

module Wire.ScimExternalIdStore.Postgres
  ( interpretScimExternalIdStoreToPostgres,
    upsertScimExternalId,
  )
where

import Data.Id
import Data.UUID (UUID)
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Imports
import Polysemy
import Wire.API.PostgresMarshall
import Wire.API.User.Scim (ScimUserCreationStatus (..), ValidScimId (..))
import Wire.Postgres
import Wire.ScimExternalIdStore (ScimExternalIdStore (..))

interpretScimExternalIdStoreToPostgres :: (PGConstraints r) => InterpreterFor ScimExternalIdStore r
interpretScimExternalIdStoreToPostgres = interpret $ \case
  Insert tid eid uid -> upsertScimExternalId tid eid uid Nothing
  Lookup tid eid -> lookupScimExternalId tid eid
  Delete tid eid -> deleteScimExternalId tid eid
  LookupStatus tid veid -> lookupScimExternalIdStatus tid (validScimIdExternal veid)
  ReserveCreation tid veid previous uid -> reserveCreation tid (validScimIdExternal veid) previous uid
  CancelCreation tid veid uid -> cancelCreation tid (validScimIdExternal veid) uid
  CompleteCreation tid veid uid -> completeCreation tid (validScimIdExternal veid) uid

-- | Upsert a full row; used by the effect interpreter ('Insert') and the
-- migration worker. @Nothing@ for the status leaves the stored status
-- untouched, like the C* insert.
upsertScimExternalId :: (PGConstraints r) => TeamId -> Text -> UserId -> Maybe ScimUserCreationStatus -> Sem r ()
upsertScimExternalId tid eid uid status =
  runStatement (toUUID tid, eid, toUUID uid, postgresMarshall status) upsertStatement
  where
    upsertStatement :: Hasql.Statement (UUID, Text, UUID, Maybe Int32) ()
    upsertStatement =
      [resultlessStatement|INSERT INTO scim_external
                             (team, external_id, user_id, creation_status)
                           VALUES
                             ($1 :: uuid, $2 :: text, $3 :: uuid, $4 :: int?)
                           ON CONFLICT (team, external_id) DO UPDATE
                           SET user_id = excluded.user_id,
                               creation_status = coalesce (excluded.creation_status, scim_external.creation_status)
       |]

-- | Claim the external id for @uid@ in state 'ScimUserCreating'. Without a
-- previous user the row must not exist yet; with one, the row must still point
-- to it. Each case is a single statement, so concurrent claims are decided by
-- the row lock and the primary key, like the C* lightweight transactions.
reserveCreation :: (PGConstraints r) => TeamId -> Text -> Maybe UserId -> UserId -> Sem r Bool
reserveCreation tid eid previous uid =
  (== 1) <$> case previous of
    Nothing -> runStatement (toUUID tid, eid, toUUID uid, creating) reserveStatement
    Just old -> runStatement (toUUID tid, eid, toUUID uid, creating, toUUID old) replaceStatement
  where
    reserveStatement :: Hasql.Statement (UUID, Text, UUID, Int32) Int64
    reserveStatement =
      [rowsAffectedStatement|INSERT INTO scim_external
                               (team, external_id, user_id, creation_status)
                             VALUES
                               ($1 :: uuid, $2 :: text, $3 :: uuid, $4 :: int4)
                             ON CONFLICT (team, external_id) DO NOTHING
       |]
    replaceStatement :: Hasql.Statement (UUID, Text, UUID, Int32, UUID) Int64
    replaceStatement =
      [rowsAffectedStatement|UPDATE scim_external
                             SET user_id = ($3 :: uuid), creation_status = ($4 :: int4)
                             WHERE team = ($1 :: uuid) AND external_id = ($2 :: text)
                               AND user_id = ($5 :: uuid)
       |]

-- | Drop the reservation, only if @uid@ still holds it and has not completed.
cancelCreation :: (PGConstraints r) => TeamId -> Text -> UserId -> Sem r ()
cancelCreation tid eid uid =
  runStatement (toUUID tid, eid, toUUID uid, creating) cancelStatement
  where
    cancelStatement :: Hasql.Statement (UUID, Text, UUID, Int32) ()
    cancelStatement =
      [resultlessStatement|DELETE FROM scim_external
                           WHERE team = ($1 :: uuid) AND external_id = ($2 :: text)
                             AND user_id = ($3 :: uuid) AND creation_status = ($4 :: int4)
       |]

-- | Mark the creation as done, only if @uid@ still holds the reservation.
completeCreation :: (PGConstraints r) => TeamId -> Text -> UserId -> Sem r Bool
completeCreation tid eid uid =
  (== 1) <$> runStatement (postgresMarshall ScimUserCreated, toUUID tid, eid, toUUID uid, creating) completeStatement
  where
    completeStatement :: Hasql.Statement (Int32, UUID, Text, UUID, Int32) Int64
    completeStatement =
      [rowsAffectedStatement|UPDATE scim_external
                             SET creation_status = ($1 :: int4)
                             WHERE team = ($2 :: uuid) AND external_id = ($3 :: text)
                               AND user_id = ($4 :: uuid) AND creation_status = ($5 :: int4)
       |]

creating :: Int32
creating = postgresMarshall ScimUserCreating

-- | Same row as 'lookupScimExternalIdStatus', but kept as a separate query on
-- purpose: 'Lookup' must return the user id even if @creation_status@ holds an
-- unknown code, which 'lookupScimExternalIdStatus' would map to 'Nothing'.
lookupScimExternalId :: (PGConstraints r) => TeamId -> Text -> Sem r (Maybe UserId)
lookupScimExternalId tid eid =
  fmap Id <$> runStatement (toUUID tid, eid) selectStatement
  where
    selectStatement :: Hasql.Statement (UUID, Text) (Maybe UUID)
    selectStatement =
      [maybeStatement|SELECT user_id :: uuid
                       FROM scim_external
                       WHERE team = ($1 :: uuid) AND external_id = ($2 :: text)
                      |]

deleteScimExternalId :: (PGConstraints r) => TeamId -> Text -> Sem r ()
deleteScimExternalId tid eid =
  runStatement (toUUID tid, eid) deleteStatement
  where
    deleteStatement :: Hasql.Statement (UUID, Text) ()
    deleteStatement =
      [resultlessStatement|DELETE FROM scim_external
                           WHERE team = ($1 :: uuid) AND external_id = ($2 :: text)
                          |]

lookupScimExternalIdStatus :: (PGConstraints r) => TeamId -> Text -> Sem r (Maybe (UserId, ScimUserCreationStatus))
lookupScimExternalIdStatus tid eid = do
  mRow <- runStatement (toUUID tid, eid) selectStatusStatement
  pure $
    mRow >>= \(uid, status) -> do
      -- a missing creation_status means the user was created (pre-status rows)
      status' <- either (const Nothing) Just (traverse postgresUnmarshall status)
      pure (Id uid, fromMaybe ScimUserCreated status')
  where
    selectStatusStatement :: Hasql.Statement (UUID, Text) (Maybe (UUID, Maybe Int32))
    selectStatusStatement =
      [maybeStatement|SELECT user_id :: uuid, creation_status :: int?
                       FROM scim_external
                       WHERE team = ($1 :: uuid) AND external_id = ($2 :: text)
                      |]
