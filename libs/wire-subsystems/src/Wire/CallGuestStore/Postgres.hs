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
    UpsertCallGuests cid sub now keep guests -> upsertCallGuestsImpl cid sub now keep guests
    GetCallGuests cid sub -> getCallGuestsImpl cid sub
    DeleteCallGuest cid sub uid -> deleteCallGuestImpl cid sub uid
    DeleteCallGuests cid sub -> deleteCallGuestsImpl cid sub

type GuestRow = (UUID, UUID, Text, UTCTime, UTCTime)

upsertCallGuestsImpl ::
  (PGConstraints r) =>
  ConvId ->
  SubConvId ->
  UTCTime ->
  [UserId] ->
  [StoredCallGuest] ->
  Sem r ()
upsertCallGuestsImpl cid sub now keep guests =
  unless (null guests) $ do
    runStatement (cid, sub, now, keep) purgeExpiredStatement
    runStatement (cid, sub, guests) upsertStatement
  where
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

toStoredCallGuest :: GuestRow -> StoredCallGuest
toStoredCallGuest (uid, inviterId, inviterDomain, created, expires) =
  StoredCallGuest
    { user = Id uid,
      inviter = Qualified (Id inviterId) (Domain inviterDomain),
      createdAt = created,
      expiresAt = expires
    }
