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

module Wire.MockInterpreters.ClientStore where

import Data.ByteString.Lazy qualified as LBS
import Data.Id
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.UUID qualified as UUID
import Imports
import Polysemy
import Polysemy.State
import Wire.API.User.Client
import Wire.API.User.Client.Prekey
import Wire.API.UserMap
import Wire.ClientStore

data StoredClient = StoredClient
  { client :: Client,
    prekeys :: [UncheckedPrekeyBundle],
    mlsRevision :: Maybe MLSKeyRevision
  }

data ClientStoreState = ClientStoreState
  { byUser :: Map UserId (Map ClientId StoredClient),
    retirements :: Map (UserId, ClientId) MLSKeyRevision,
    retirementCount :: Word64
  }

emptyClientStoreState :: ClientStoreState
emptyClientStoreState = ClientStoreState mempty mempty 0

runInMemoryClientStoreInterpreter :: InterpreterFor ClientStore r
runInMemoryClientStoreInterpreter =
  evalState emptyClientStoreState . reinterpret handleClientStore

runInMemoryClientStoreInterpreterWithState :: (Member (State ClientStoreState) r) => InterpreterFor ClientStore r
runInMemoryClientStoreInterpreterWithState = interpret handleClientStore

handleClientStore :: (Member (State ClientStoreState) r) => ClientStore m a -> Sem r a
handleClientStore = \case
  Upsert uid cid now new -> do
    initialRevision <- gets (Map.lookup (uid, cid) . (.retirements))
    let client =
          Client
            { clientId = cid,
              clientType = new.newClientType,
              clientTime = now,
              clientClass = new.newClientClass,
              clientLabel = new.newClientLabel,
              clientCookie = new.newClientCookie,
              clientModel = new.newClientModel,
              clientCapabilities = fromMaybe mempty new.newClientCapabilities,
              clientMLSPublicKeys = new.newClientMLSPublicKeys,
              clientLastActive = Nothing
            }
        stored =
          StoredClient
            { client,
              prekeys = unpackLastPrekey new.newClientLastKey : new.newClientPrekeys,
              mlsRevision = initialRevision
            }
    modify \st ->
      st
        { byUser =
            Map.alter
              (Just . Map.insertWith (\replacement previous -> replacement {mlsRevision = previous.mlsRevision}) cid stored . fromMaybe mempty)
              uid
              st.byUser
        }
    pure Nothing
  Delete uid cid ->
    modify \st ->
      let existing = Map.lookup uid st.byUser >>= Map.lookup cid
          removed = st {byUser = Map.update (Just . Map.delete cid) uid st.byUser}
       in case existing of
            Just stored
              | isJust stored.mlsRevision || not (Map.null stored.client.clientMLSPublicKeys) ->
                  let generation = st.retirementCount + 1
                   in removed
                        { retirements = Map.insert (uid, cid) (Id (UUID.fromWords64 maxBound generation)) st.retirements,
                          retirementCount = generation
                        }
            _ -> removed
  UpdateLabel uid cid label ->
    modifyStoredClient uid cid \stored ->
      stored {client = stored.client {clientLabel = label}}
  UpdateCapabilities uid cid capabilities ->
    modifyStoredClient uid cid \stored -> stored {client = stored.client {clientCapabilities = fromMaybe mempty capabilities}}
  UpdateLastActive uid cid lastActive ->
    modifyStoredClient uid cid \stored -> stored {client = stored.client {clientLastActive = Just lastActive}}
  LookupClient uid cid ->
    gets $ fmap (.client) . Map.lookup cid . Map.findWithDefault mempty uid . (.byUser)
  LookupClients uid ->
    gets $ map (.client) . Map.elems . Map.findWithDefault mempty uid . (.byUser)
  LookupClientIds uid ->
    gets $ Map.keys . Map.findWithDefault mempty uid . (.byUser)
  LookupClientIdsBulk uids ->
    gets $ \st ->
      mkUserClients
        [ (uid, Map.keys $ Map.findWithDefault mempty uid st.byUser)
        | uid <- uids
        ]
  LookupClientsBulk uids ->
    gets $ \st ->
      UserMap $
        Map.fromList
          [ (uid, Set.fromList $ map (.client) $ Map.elems $ Map.findWithDefault mempty uid st.byUser)
          | uid <- uids
          ]
  LookupPubClientsBulk uids ->
    gets $ \st ->
      UserMap $
        Map.fromList
          [ (uid, Set.fromList $ toPubClient . (.client) <$> Map.elems (Map.findWithDefault mempty uid st.byUser))
          | uid <- uids
          ]
  LookupPrekeyIds uid cid ->
    gets $ maybe [] (map (.prekeyId) . (.prekeys)) . Map.lookup cid . Map.findWithDefault mempty uid . (.byUser)
  LookupPrekeyPresenceBulk pairs ->
    gets $ \st ->
      Set.fromList
        [ (uid, cid)
        | (uid, cid) <- pairs,
          maybe False (not . null . (.prekeys)) (Map.lookup cid (Map.findWithDefault mempty uid st.byUser))
        ]
  GetActivityTimestamps uid ->
    gets $ map (.client.clientLastActive) . Map.elems . Map.findWithDefault mempty uid . (.byUser)
  UpdatePrekeys uid cid prekeys ->
    modifyStoredClient uid cid \stored -> stored {prekeys}
  ClaimPrekey uid cid -> do
    mStored <- gets $ Map.lookup cid . Map.findWithDefault mempty uid . (.byUser)
    case mStored of
      Nothing -> pure Nothing
      Just stored -> case stored.prekeys of
        [] -> pure Nothing
        prekey : rest -> do
          modifyStoredClient uid cid \stored' -> stored' {prekeys = rest}
          pure (Just (ClientPrekey cid prekey))
  AddMLSPublicKeys uid cid keys -> do
    -- Like Cassandra, keys are inserted one by one with `IF NOT EXISTS`,
    -- stopping at the first scheme which already has a key.
    existing <-
      gets $
        foldMap (.client.clientMLSPublicKeys)
          . (Map.lookup cid . Map.findWithDefault mempty uid . (.byUser))
    let (added, rest) = break ((`Map.member` existing) . fst) keys
    modifyStoredClient uid cid \stored ->
      let merged = Map.union stored.client.clientMLSPublicKeys (Map.fromList added)
       in stored {client = stored.client {clientMLSPublicKeys = merged}}
    pure $ DuplicateMLSPublicKey <$ listToMaybe rest
  LookupMLSPublicKey uid cid scheme ->
    gets $
      fmap (LBS.fromStrict)
        . ( ( Map.lookup scheme
                . (.client.clientMLSPublicKeys)
            )
              <=< (Map.lookup cid . Map.findWithDefault mempty uid . (.byUser))
          )
  LookupMLSKeySnapshot uid cid ->
    gets $
      maybe (MLSKeySnapshot Nothing mempty) (\stored -> MLSKeySnapshot stored.mlsRevision stored.client.clientMLSPublicKeys)
        . Map.lookup cid
        . Map.findWithDefault mempty uid
        . (.byUser)
  LookupMLSKeySnapshotsBulk pairs -> do
    snapshots <- for pairs $ \pair@(uid, cid) -> (pair,) <$> handleClientStore (LookupMLSKeySnapshot uid cid)
    pure $ Map.fromList [(pair, snapshot) | (pair, snapshot) <- snapshots, not (Map.null snapshot.keys)]
  PublishMLSKeyRevision uid cid expected fresh changes -> do
    snapshot <- handleClientStore (LookupMLSKeySnapshot uid cid)
    if canPublishMLSKeyRevision expected fresh changes
      && snapshot.revision == expected
      && Map.isSubmapOf (Map.map fst changes) snapshot.keys
      then do
        modifyStoredClient uid cid \stored ->
          stored
            { client = stored.client {clientMLSPublicKeys = Map.union (Map.map snd changes) snapshot.keys},
              mlsRevision = Just fresh
            }
        pure True
      else pure False
  ReplaceMLSPublicKey uid cid scheme expected new -> do
    current <-
      gets $
        (Map.lookup scheme . (.client.clientMLSPublicKeys))
          <=< (Map.lookup cid . Map.findWithDefault mempty uid . (.byUser))
    snapshot <- handleClientStore (LookupMLSKeySnapshot uid cid)
    if current == Just expected && isNothing snapshot.revision
      then do
        modifyStoredClient uid cid \stored ->
          stored {client = stored.client {clientMLSPublicKeys = Map.insert scheme new stored.client.clientMLSPublicKeys}}
        pure (Right ())
      else pure (Left current)

modifyStoredClient ::
  (Member (State ClientStoreState) r) =>
  UserId ->
  ClientId ->
  (StoredClient -> StoredClient) ->
  Sem r ()
modifyStoredClient uid cid update =
  modify \st -> st {byUser = Map.adjust (Map.adjust update cid) uid st.byUser}
