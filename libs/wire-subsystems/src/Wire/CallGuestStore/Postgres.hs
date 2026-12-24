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

module Wire.CallGuestStore.Postgres
  ( interpretCallGuestStoreToPostgres,
    deleteExpiredCallGuests,
    callGuestCleanupGrace,
  )
where

import Data.Domain
import Data.Id
import Data.Profunctor
import Data.Qualified
import Data.Time.Clock
import Data.UUID (UUID)
import Data.Vector qualified as V
import Hasql.Statement
import Hasql.TH
import Hasql.Transaction qualified as Tx
import Hasql.Transaction.Sessions qualified as Tx (IsolationLevel (..), Mode (..))
import Imports
import Polysemy
import Wire.API.MLS.SubConversation
import Wire.CallGuestStore
import Wire.Postgres

-- All statements are parameterised; no SQL is assembled from input values.
interpretCallGuestStoreToPostgres ::
  (PGConstraints r) =>
  InterpreterFor CallGuestStore r
interpretCallGuestStoreToPostgres =
  interpret $ \case
    UpsertCallGuests cid sub now cap keep guests -> upsertCallGuestsImpl cid sub now cap keep guests
    GetCallGuests cid sub -> getCallGuestsImpl cid sub
    DeleteCallGuest cid sub uid -> deleteCallGuestImpl cid sub uid
    DeleteCallGuests cid sub -> deleteCallGuestsImpl cid sub
    GetCallGuestSubConversations uid -> getCallGuestSubConversationsImpl uid

type GuestRow = (UUID, UUID, Text, UTCTime, UTCTime)

upsertCallGuestsImpl ::
  (PGConstraints r) =>
  ConvId ->
  SubConvId ->
  UTCTime ->
  Int ->
  [UserId] ->
  [StoredCallGuest] ->
  Sem r Bool
upsertCallGuestsImpl cid sub now cap keep guests
  | null guests = pure True
  | otherwise =
      runTransactionWithRetry Tx.ReadCommitted Tx.Write $ do
        -- serialise the invitations of the subconversation until the commit,
        -- so that concurrent ones cannot exceed the cap together
        void $ Tx.statement (cid, sub) lockStatement
        Tx.statement (cid, sub, now, keep) purgeExpiredStatement
        active <- Tx.statement (cid, sub, now, map (.user) guests) countActiveStatement
        if fromIntegral active + length guests > cap
          then pure False
          else Tx.statement (cid, sub, guests) upsertStatement $> True
  where
    lockStatement :: Statement (ConvId, SubConvId) Int64
    lockStatement =
      lmap
        (bimap toUUID unSubConvId)
        $ [singletonStatement|
          select count(*) :: int8
          from (select pg_advisory_xact_lock(hashtextextended(($1 :: uuid) :: text || '/' || ($2 :: text), 0))) as lock
          |]
    countActiveStatement :: Statement (ConvId, SubConvId, UTCTime, [UserId]) Int64
    countActiveStatement =
      lmap
        (\(c, s, t, us) -> (toUUID c, unSubConvId s, t, V.fromList (map toUUID us)))
        $ [singletonStatement|
          select count(*) :: int8 from subconversation_guests
          where conv = ($1 :: uuid) and subconv = ($2 :: text) and expires_at > ($3 :: timestamptz)
            and not (user_id = any ($4 :: uuid[]))
          |]
    purgeExpiredStatement :: Statement (ConvId, SubConvId, UTCTime, [UserId]) ()
    purgeExpiredStatement =
      lmap
        (\(c, s, t, us) -> (toUUID c, unSubConvId s, t, V.fromList (map toUUID us)))
        $ [resultlessStatement|
          delete from subconversation_guests
          where conv = ($1 :: uuid) and subconv = ($2 :: text) and expires_at <= ($3 :: timestamptz)
            and not (user_id = any ($4 :: uuid[]))
          |]
    upsertStatement :: Statement (ConvId, SubConvId, [StoredCallGuest]) ()
    upsertStatement =
      lmap
        ( \(c, s, gs) ->
            let n = length gs
             in ( V.replicate n (toUUID c),
                  V.replicate n (unSubConvId s),
                  V.fromList (map (toUUID . (.user)) gs),
                  V.fromList (map (toUUID . qUnqualified . (.inviter)) gs),
                  V.fromList (map (domainText . qDomain . (.inviter)) gs),
                  V.fromList (map (.createdAt) gs),
                  V.fromList (map (.expiresAt) gs)
                )
        )
        $ [resultlessStatement|
          insert into subconversation_guests (conv, subconv, user_id, inviter_id, inviter_domain, created_at, expires_at)
          select * from unnest ($1 :: uuid[], $2 :: text[], $3 :: uuid[], $4 :: uuid[], $5 :: text[], $6 :: timestamptz[], $7 :: timestamptz[])
          on conflict (conv, subconv, user_id) do update
            set inviter_id = excluded.inviter_id,
                inviter_domain = excluded.inviter_domain,
                created_at = excluded.created_at,
                expires_at = excluded.expires_at
          |]

getCallGuestsImpl ::
  (PGConstraints r) =>
  ConvId ->
  SubConvId ->
  Sem r [StoredCallGuest]
getCallGuestsImpl cid sub =
  runStatement (cid, sub) selectStatement
  where
    selectStatement :: Statement (ConvId, SubConvId) [StoredCallGuest]
    selectStatement =
      dimap
        (bimap toUUID unSubConvId)
        (V.toList . V.map toStoredCallGuest)
        $ [vectorStatement|
          select user_id :: uuid, inviter_id :: uuid, inviter_domain :: text, created_at :: timestamptz, expires_at :: timestamptz
          from subconversation_guests
          where conv = ($1 :: uuid) and subconv = ($2 :: text)
          |]

deleteCallGuestImpl ::
  (PGConstraints r) =>
  ConvId ->
  SubConvId ->
  UserId ->
  Sem r ()
deleteCallGuestImpl cid sub uid =
  runStatement (cid, sub, uid) deleteStatement
  where
    deleteStatement :: Statement (ConvId, SubConvId, UserId) ()
    deleteStatement =
      lmap
        (\(c, s, u) -> (toUUID c, unSubConvId s, toUUID u))
        $ [resultlessStatement|
          delete from subconversation_guests
          where conv = ($1 :: uuid) and subconv = ($2 :: text) and user_id = ($3 :: uuid)
          |]

deleteCallGuestsImpl ::
  (PGConstraints r) =>
  ConvId ->
  SubConvId ->
  Sem r ()
deleteCallGuestsImpl cid sub =
  runStatement (cid, sub) deleteStatement
  where
    deleteStatement :: Statement (ConvId, SubConvId) ()
    deleteStatement =
      lmap
        (bimap toUUID unSubConvId)
        $ [resultlessStatement|
          delete from subconversation_guests
          where conv = ($1 :: uuid) and subconv = ($2 :: text)
          |]

getCallGuestSubConversationsImpl ::
  (PGConstraints r) =>
  UserId ->
  Sem r [(ConvId, SubConvId)]
getCallGuestSubConversationsImpl uid =
  runStatement uid selectStatement
  where
    selectStatement :: Statement UserId [(ConvId, SubConvId)]
    selectStatement =
      dimap
        toUUID
        (V.toList . V.map (bimap Id SubConvId))
        $ [vectorStatement|
          select conv :: uuid, subconv :: text
          from subconversation_guests
          where user_id = ($1 :: uuid)
          |]

-- | How long after its expiry the cleanup leaves a guest row alone. Within
-- that time members can still remove an expired guest whose clients stayed in
-- the call (see 'Wire.CallGuestStore.UpsertCallGuests').
callGuestCleanupGrace :: NominalDiffTime
callGuestCleanupGrace = 7 * 24 * 60 * 60

-- | Deletes at most @batchSize@ guest rows that expired more than
-- 'callGuestCleanupGrace' ago and returns how many were deleted. The
-- @expire-call-guests@ background-worker job calls this once per run. The
-- predicate is served by @subconversation_guests_expires_at_idx@; rows locked
-- by a concurrent writer are skipped and picked up by a later run.
deleteExpiredCallGuests :: (PGConstraints r) => Word32 -> Sem r Int64
deleteExpiredCallGuests batchSize =
  runStatement (fromIntegral batchSize, realToFrac callGuestCleanupGrace) deleteExpiredStatement
  where
    deleteExpiredStatement :: Statement (Int32, DiffTime) Int64
    deleteExpiredStatement =
      [rowsAffectedStatement|
      DELETE FROM subconversation_guests
      WHERE (conv, subconv, user_id) IN (
        SELECT conv, subconv, user_id FROM subconversation_guests
        WHERE expires_at < now() - ($2 :: interval)
        LIMIT ($1 :: int4)
        FOR UPDATE SKIP LOCKED
      )
    |]

toStoredCallGuest :: GuestRow -> StoredCallGuest
toStoredCallGuest (uid, inviterId, inviterDomain, created, expires) =
  StoredCallGuest
    { user = Id uid,
      inviter = Qualified (Id inviterId) (Domain inviterDomain),
      createdAt = created,
      expiresAt = expires
    }
