{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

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

module Wire.ScimExternalIdStore.Cassandra
  ( scimExternalIdStoreToCassandra,
  )
where

import Cassandra
import Cassandra.Settings qualified as C
import Data.Bifunctor (second)
import Data.Id
import Imports
import Polysemy
import Wire.API.User.Scim (ScimUserCreationStatus (..), ValidScimId (..))
import Wire.ScimExternalIdStore (ScimExternalIdStore (..))

-- This is the only consumer of the @scim_external.creation_status@ column,
-- so the Cql instance lives here.
instance Cql ScimUserCreationStatus where
  ctype = Tagged IntColumn

  toCql ScimUserCreated = CqlInt 0
  toCql ScimUserCreating = CqlInt 1

  fromCql (CqlInt i) = case i of
    0 -> pure ScimUserCreated
    1 -> pure ScimUserCreating
    n -> Left $ "unexpected ScimUserCreationStatus: " ++ show n
  fromCql _ = Left "int expected"

scimExternalIdStoreToCassandra ::
  forall m r a.
  (MonadClient m, Member (Embed m) r) =>
  Sem (ScimExternalIdStore ': r) a ->
  Sem r a
scimExternalIdStoreToCassandra =
  interpret $
    embed @m . \case
      Insert tid eid uid -> insertScimExternalId tid eid uid
      Lookup tid eid -> lookupScimExternalId tid eid
      Delete tid eid -> deleteScimExternalId tid eid
      InsertStatus tid veid buid status -> insertScimExternalIdStatus tid veid buid status
      LookupStatus tid veid -> lookupScimExternalIdStatus tid veid
      ReserveCreation tid veid previous uid -> reserveCreationImpl tid veid.validScimIdExternal previous uid
      CancelCreation tid veid uid -> cancelCreationImpl tid veid.validScimIdExternal uid
      CompleteCreation tid veid uid -> completeCreationImpl tid veid.validScimIdExternal uid

-- | If a scim externalId does not have an associated saml idp issuer, it cannot be stored in
-- table @spar.user@.  In those cases, and only in those cases, we store the mapping to
-- 'UserId' here.  (Note that since there is no associated IdP, the externalId is required to
-- be an email address, so we enforce that in the type signature, even though we only use it
-- as a 'Text'.)
insertScimExternalId :: (HasCallStack, MonadClient m) => TeamId -> Text -> UserId -> m ()
insertScimExternalId tid eid uid =
  retry x5 . write insert $ params LocalQuorum (tid, eid, uid)
  where
    insert :: PrepQuery W (TeamId, Text, UserId) ()
    insert = "INSERT INTO scim_external (team, external_id, user) VALUES (?, ?, ?)"

-- | The inverse of 'insertScimExternalId'.
lookupScimExternalId :: (HasCallStack, MonadClient m) => TeamId -> Text -> m (Maybe UserId)
lookupScimExternalId tid eid = runIdentity <$$> (retry x1 . query1 sel $ params LocalQuorum (tid, eid))
  where
    sel :: PrepQuery R (TeamId, Text) (Identity UserId)
    sel = "SELECT user FROM scim_external WHERE team = ? and external_id = ?"

-- | The other inverse of 'insertScimExternalId' :).
deleteScimExternalId :: (HasCallStack, MonadClient m) => TeamId -> Text -> m ()
deleteScimExternalId tid eid =
  retry x5 . write delete $ params LocalQuorum (tid, eid)
  where
    delete :: PrepQuery W (TeamId, Text) ()
    delete = "DELETE FROM scim_external WHERE team = ? and external_id = ?"

insertScimExternalIdStatus :: (HasCallStack, MonadClient m) => TeamId -> ValidScimId -> UserId -> ScimUserCreationStatus -> m ()
insertScimExternalIdStatus tid veid uid status =
  retry x5 . write insert $ params LocalQuorum (tid, validScimIdExternal veid, uid, status)
  where
    insert :: PrepQuery W (TeamId, Text, UserId, ScimUserCreationStatus) ()
    insert = "INSERT INTO scim_external (team, external_id, user, creation_status) VALUES (?, ?, ?, ?)"

lookupScimExternalIdStatus :: (HasCallStack, MonadClient m) => TeamId -> ValidScimId -> m (Maybe (UserId, ScimUserCreationStatus))
lookupScimExternalIdStatus tid veid = do
  mResult <- retry x1 . query1 sel $ params LocalQuorum (tid, validScimIdExternal veid)
  -- if the user exists and the status is not present, we assume the user was created successfully
  pure $ mResult <&> second (fromMaybe ScimUserCreated)
  where
    sel :: PrepQuery R (TeamId, Text) (UserId, Maybe ScimUserCreationStatus)
    sel = "SELECT user, creation_status FROM scim_external WHERE team = ? and external_id = ?"

reserveCreationImpl :: (MonadClient m) => TeamId -> Text -> Maybe UserId -> UserId -> m Bool
reserveCreationImpl tid eid previous uid =
  case previous of
    Nothing -> wasApplied <$> trans reserve (params LocalQuorum (tid, eid, uid, ScimUserCreating))
    Just old -> wasApplied <$> trans replace (params LocalQuorum (uid, ScimUserCreating, tid, eid, old))
  where
    reserve :: PrepQuery W (TeamId, Text, UserId, ScimUserCreationStatus) Row
    reserve = "INSERT INTO scim_external (team, external_id, user, creation_status) VALUES (?, ?, ?, ?) IF NOT EXISTS"

    replace :: PrepQuery W (UserId, ScimUserCreationStatus, TeamId, Text, UserId) Row
    replace = "UPDATE scim_external SET user = ?, creation_status = ? WHERE team = ? AND external_id = ? IF user = ?"

cancelCreationImpl :: (MonadClient m) => TeamId -> Text -> UserId -> m ()
cancelCreationImpl tid eid uid =
  void $ trans cancel (params LocalQuorum (tid, eid, uid, ScimUserCreating))
  where
    cancel :: PrepQuery W (TeamId, Text, UserId, ScimUserCreationStatus) Row
    cancel = "DELETE FROM scim_external WHERE team = ? AND external_id = ? IF user = ? AND creation_status = ?"

completeCreationImpl :: (MonadClient m) => TeamId -> Text -> UserId -> m Bool
completeCreationImpl tid eid uid =
  wasApplied <$> trans complete (params LocalQuorum (ScimUserCreated, tid, eid, uid, ScimUserCreating))
  where
    complete :: PrepQuery W (ScimUserCreationStatus, TeamId, Text, UserId, ScimUserCreationStatus) Row
    complete = "UPDATE scim_external SET creation_status = ? WHERE team = ? AND external_id = ? IF user = ? AND creation_status = ?"

wasApplied :: [Row] -> Bool
wasApplied [row] = C.fromRow 0 row == Right (Just True)
wasApplied _ = False
