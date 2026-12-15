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

module Wire.ClientStore.Cassandra
  ( ClientStoreCassandraEnv (..),
    interpretClientStoreCassandra,
  )
where

import Cassandra as C hiding (Client)
import Cassandra qualified as C
import Cassandra.Settings as C hiding (Client)
import Control.Error (atMay)
import Control.Monad.Random (randomRIO)
import Data.Bits ((.&.), (.|.))
import Data.ByteString.Conversion (toByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Id
import Data.Json.Util
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Time
import Data.UUID qualified as UUID
import Imports
import Polysemy
import Polysemy.Embed
import Polysemy.Error
import Polysemy.Input
import Polysemy.TinyLog (TinyLog)
import System.Logger.Message
import UnliftIO (pooledMapConcurrentlyN)
import Wire.API.MLS.CipherSuite
import Wire.API.User.Auth
import Wire.API.User.Client
import Wire.API.User.Client.Prekey
import Wire.API.UserMap
import Wire.ClientStore (ClientStore (..), DuplicateMLSPublicKey (..), MLSKeySnapshot (..), canPublishMLSKeyRevision)
import Wire.ClientStore.DynamoDB
import Wire.Sem.Logger qualified as Log
import Wire.Sem.Metrics (Metrics)

data ClientStoreCassandraEnv = ClientStoreCassandraEnv
  { casClient :: ClientState,
    prekeyLocking :: Either (MVar ()) OptimisticLockEnv
  }

interpretClientStoreCassandra ::
  ( Member TinyLog r,
    Member (Final IO) r,
    Member Metrics r
  ) =>
  Bool -> ClientStoreCassandraEnv -> InterpreterFor ClientStore r
interpretClientStoreCassandra publishRevisions env =
  interpret $
    runInputConst env . \case
      -- Lifecycle
      Upsert uid cid timestamp nc -> upsertImpl uid cid timestamp nc
      Delete uid cid -> deleteImpl publishRevisions uid cid
      UpdateLabel uid cid lbl -> runCasClient $ updateLabelImpl uid cid lbl
      UpdateCapabilities uid cid caps -> runCasClient $ updateCapabilitiesImpl uid cid caps
      UpdateLastActive uid cid timestamp -> runCasClient $ updateLastActiveImpl uid cid timestamp
      -- Lookups
      LookupClient uid cid -> runCasClient $ lookupClientImpl uid cid
      LookupClients uid -> runCasClient $ lookupClientsImpl uid
      LookupClientIds uid -> runCasClient $ lookupClientIdsImpl uid
      LookupClientIdsBulk uids -> runCasClient $ lookupClientIdsBulkImpl uids
      LookupClientsBulk uids -> runCasClient $ lookupClientsBulkImpl uids
      LookupPubClientsBulk uids -> runCasClient $ lookupPubClientsBulkImpl uids
      LookupPrekeyIds uid cid -> runCasClient $ lookupPrekeyIdsImpl uid cid
      LookupPrekeyPresenceBulk pairs -> runCasClient $ lookupPrekeyPresenceBulkImpl pairs
      GetActivityTimestamps uid -> runCasClient $ getActivityTimestampsImpl uid
      -- Proteus
      UpdatePrekeys uid cid prekeys -> runCasClient $ updatePrekeysImpl uid cid prekeys
      ClaimPrekey uid cid -> claimPrekeyImpl uid cid
      -- MLS
      AddMLSPublicKeys uid cid keys -> addMLSPublicKeysImpl False uid cid keys
      LookupMLSPublicKey uid cid scheme -> runCasClient $ lookupMLSPublicKeyImpl uid cid scheme
      LookupMLSKeySnapshot uid cid -> runCasClient $ lookupMLSKeySnapshotImpl uid cid
      LookupMLSKeySnapshotsBulk pairs -> runCasClient $ do
        snapshots <- pooledMapConcurrentlyN 16 (\pair@(uid, cid) -> (pair,) <$> lookupMLSKeySnapshotImpl uid cid) pairs
        pure $ Map.fromList [(pair, snapshot) | (pair, snapshot) <- snapshots, not (Map.null snapshot.keys)]
      PublishMLSKeyRevision uid cid expected fresh changes -> runCasClient $ publishMLSKeyRevisionImpl uid cid expected fresh changes
      ReplaceMLSPublicKey uid cid scheme expected new -> runCasClient $ replaceMLSPublicKeyImpl uid cid scheme expected new

runCasClient :: (Member (Input ClientStoreCassandraEnv) r, Member (Final IO) r) => C.Client a -> Sem r a
runCasClient action = do
  c <- inputs (.casClient)
  embedToFinal . runEmbedded (C.runClient c) . embed $ action

upsertImpl :: (Member (Input ClientStoreCassandraEnv) r, Member (Final IO) r) => UserId -> ClientId -> UTCTimeMillis -> NewClient -> Sem r (Maybe DuplicateMLSPublicKey)
upsertImpl uid newId now c = do
  let keys = unpackLastPrekey (newClientLastKey c) : newClientPrekeys c
  clientAlreadyExists <- runCasClient $ do
    snapshot <- lookupStoredMLSKeySnapshot uid newId
    exists <- isJust <$> retry x1 (query1 selectClient (params LocalQuorum (uid, newId)))
    -- Read the retirement token before checking for absence. A change
    -- of the token after that check must invalidate this activation attempt.
    when (not exists && maybe False isRetiredMLSRevision snapshot.revision) $ do
      fresh <- randomId
      let newKeys = newClientMLSPublicKeys c
          keyUpdates =
            [ BatchQuery clearMLSKeyQuery (uid, newId, scheme)
            | scheme <- Map.keys (snapshot.keys `Map.difference` newKeys)
            ]
              <> [ BatchQuery installMLSKeyQuery (uid, newId, scheme, Blob (LBS.fromStrict publicKey))
                 | (scheme, publicKey) <- Map.assocs newKeys
                 ]
      applied <- changeMLSRevisionWithKeys uid newId snapshot.revision (Just fresh) keyUpdates
      unless applied $ liftIO $ fail "Could not reactivate the MLS keys for this client"
    updatePrekeysImpl uid newId keys
    let prm = (uid, newId, now, newClientType c, newClientLabel c, newClientClass c, newClientCookie c, newClientModel c, C.Set . Set.toList . fromClientCapabilityList <$> newClientCapabilities c)
    retry x5 $ write insertClient (params LocalQuorum prm)
    pure exists
  addMLSPublicKeysImpl (not clientAlreadyExists) uid newId (Map.assocs (newClientMLSPublicKeys c))

lookupClientImpl :: (MonadClient m) => UserId -> ClientId -> m (Maybe Client)
lookupClientImpl u c = do
  keys <- retry x1 (query selectMLSPublicKeys (params LocalQuorum (u, c)))
  fmap (toClient [(scheme, publicKey) | (Just scheme, Just publicKey) <- keys])
    <$> retry x1 (query1 selectClient (params LocalQuorum (u, c)))

lookupClientsBulkImpl :: (MonadClient m) => [UserId] -> m (UserMap (Imports.Set Client))
lookupClientsBulkImpl uids = liftClient $ do
  userClientTuples <- pooledMapConcurrentlyN 50 getClientSetWithUser uids
  pure . UserMap $ Map.fromList userClientTuples
  where
    getClientSetWithUser :: (MonadClient m) => UserId -> m (UserId, Imports.Set Client)
    getClientSetWithUser u = fmap ((u,) . Set.fromList) . lookupClientsImpl $ u

lookupPubClientsBulkImpl :: (MonadClient m) => [UserId] -> m (UserMap (Imports.Set PubClient))
lookupPubClientsBulkImpl uids = liftClient $ do
  userClientTuples <- pooledMapConcurrentlyN 50 getClientSetWithUser uids
  pure . UserMap $ Map.fromList userClientTuples
  where
    getClientSetWithUser :: (MonadClient m) => UserId -> m (UserId, Imports.Set PubClient)
    getClientSetWithUser u = (u,) . Set.fromList . map mkPubClient <$> executeQuery u

    executeQuery :: (MonadClient m) => UserId -> m [(ClientId, Maybe ClientClass)]
    executeQuery u = retry x1 (query selectPubClients (params LocalQuorum (Identity u)))

    mkPubClient :: (ClientId, Maybe ClientClass) -> PubClient
    mkPubClient = uncurry PubClient

lookupClientsImpl :: (MonadClient m) => UserId -> m [Client]
lookupClientsImpl u = do
  keys <-
    retry x1 (query selectMLSPublicKeysByUser (params LocalQuorum (Identity u)))
  let keyMap = Map.fromListWith (<>) [(cid, [(ss, LBS.toStrict b)]) | (Just cid, Just ss, Just (Blob b)) <- keys]
      updateKeys c =
        c
          { clientMLSPublicKeys =
              Map.fromList $ Map.findWithDefault [] c.clientId keyMap
          }
  updateKeys . toClient []
    <$$> retry x1 (query selectClients (params LocalQuorum (Identity u)))

lookupClientIdsImpl :: (MonadClient m) => UserId -> m [ClientId]
lookupClientIdsImpl u =
  map runIdentity
    <$> retry x1 (query selectClientIds (params LocalQuorum (Identity u)))

lookupClientIdsBulkImpl :: (MonadClient m) => [UserId] -> m UserClients
lookupClientIdsBulkImpl us =
  UserClients . Map.fromList <$> liftClient (pooledMapConcurrentlyN 16 getClientIds us)
  where
    getClientIds u = (u,) <$> fmap Set.fromList (lookupClientIdsImpl u)

lookupPrekeyIdsImpl :: (MonadClient m) => UserId -> ClientId -> m [PrekeyId]
lookupPrekeyIdsImpl u c =
  map runIdentity
    <$> retry x1 (query selectPrekeyIds (params LocalQuorum (u, c)))

lookupPrekeyPresenceBulkImpl :: (MonadClient m, MonadUnliftIO m) => [(UserId, ClientId)] -> m (Set.Set (UserId, ClientId))
lookupPrekeyPresenceBulkImpl pairs =
  Set.fromList . map fst . filter snd
    <$> pooledMapConcurrentlyN 16 (\pair@(u, c) -> (pair,) <$> lookupPrekeyPresenceImpl u c) pairs

lookupPrekeyPresenceImpl :: (MonadClient m) => UserId -> ClientId -> m Bool
lookupPrekeyPresenceImpl u c =
  isJust <$> retry x1 (query1 selectPrekeyPresence (params LocalQuorum (u, c)))

getActivityTimestampsImpl :: (MonadClient m) => UserId -> m [Maybe UTCTime]
getActivityTimestampsImpl uid = do
  runIdentity <$$> retry x1 (query q (params LocalQuorum (Identity uid)))
  where
    q :: PrepQuery R (Identity UserId) (Identity (Maybe UTCTime))
    q = "SELECT last_active from clients where user = ?"

deleteImpl ::
  (Member (Input ClientStoreCassandraEnv) r, Member (Final IO) r) =>
  Bool ->
  UserId ->
  ClientId ->
  Sem r ()
deleteImpl publishRevisions u c = do
  runCasClient $ do
    retireMLSClient publishRevisions u c
    retry x5 $ write removeClient (params LocalQuorum (u, c))
    retry x5 $ write removeClientKeys (params LocalQuorum (u, c))
  inputs (.prekeyLocking) >>= \case
    Left _ -> pure ()
    Right optLockEnv ->
      embedToFinal . runInputConst optLockEnv $ deleteOptLock u c

-- Advance the package revision while retaining the public key rows. Keeping a
-- regular row in this partition is necessary because 'mls_revisions' is static:
-- deleting the final key row leaves a static-only partition, and Cassandra's
-- LWT response for a subsequent insert contains a null 'client' value.
retireMLSClient :: (MonadClient m) => Bool -> UserId -> ClientId -> m ()
retireMLSClient publishRevisions u c = go (3 :: Int)
  where
    go retries = do
      snapshot <- lookupStoredMLSKeySnapshot u c
      unless ((Map.null snapshot.keys && isNothing snapshot.revision) || maybe False isRetiredMLSRevision snapshot.revision) $ do
        fresh <- if publishRevisions || isJust snapshot.revision then Just . retireMLSRevision <$> randomId else pure Nothing
        applied <- changeMLSRevision u c snapshot.revision fresh
        unless applied $
          if retries > 0
            then go (retries - 1)
            else liftIO $ fail "Could not retire the MLS keys for this client"

-- Active revisions are random UUIDv4 values. Reserve version 8 for retired
-- revisions, preserving the random bits so each retirement has its own token.
retireMLSRevision :: MLSKeyRevision -> MLSKeyRevision
retireMLSRevision (Id uuid) =
  case UUID.toWords uuid of
    (a, b, c, d) -> Id $ UUID.fromWords a ((b .&. 0xffff0fff) .|. 0x8000) c d

isRetiredMLSRevision :: MLSKeyRevision -> Bool
isRetiredMLSRevision (Id uuid) =
  case UUID.toWords uuid of
    (_, b, _, _) -> b .&. 0xf000 == 0x8000

changeMLSRevision :: (MonadClient m) => UserId -> ClientId -> Maybe MLSKeyRevision -> Maybe MLSKeyRevision -> m Bool
changeMLSRevision u c expected fresh = changeMLSRevisionWithKeys u c expected fresh []

changeMLSRevisionWithKeys :: (MonadClient m) => UserId -> ClientId -> Maybe MLSKeyRevision -> Maybe MLSKeyRevision -> [BatchQuery] -> m Bool
changeMLSRevisionWithKeys u c expected fresh keyUpdates = do
  let client = clientToText c
  rows <- transBatch LocalQuorum LocalSerialConsistency (BatchQuery changeMLSRevisionQuery (client, fresh, u, client, expected) : keyUpdates)
  case rows of
    row : _ | Right (Just applied) <- C.fromRow 0 row -> pure applied
    _ -> liftIO $ fail "Missing applied status for MLS key revision change"

changeMLSRevisionQuery :: QueryString W (Text, Maybe MLSKeyRevision, UserId, Text, Maybe MLSKeyRevision) Row
changeMLSRevisionQuery =
  "UPDATE mls_public_keys SET mls_revisions[?] = ? WHERE user = ? IF mls_revisions[?] = ?"

updateLabelImpl :: (MonadClient m) => UserId -> ClientId -> Maybe Text -> m ()
updateLabelImpl u c l = retry x5 $ write updateClientLabelQuery (params LocalQuorum (l, u, c))

updateCapabilitiesImpl :: (MonadClient m) => UserId -> ClientId -> Maybe ClientCapabilityList -> m ()
updateCapabilitiesImpl u c fs = retry x5 $ write updateClientCapabilitiesQuery (params LocalQuorum (C.Set . Set.toList . fromClientCapabilityList <$> fs, u, c))

-- | If the update fails, which can happen if device does not exist, then ignore the error silently.
updateLastActiveImpl :: (MonadClient m) => UserId -> ClientId -> UTCTime -> m ()
updateLastActiveImpl u c t =
  void . retry x5 $
    trans
      updateClientLastActiveQuery
      (params LocalQuorum (t, u, c))

updatePrekeysImpl :: (MonadClient m) => UserId -> ClientId -> [UncheckedPrekeyBundle] -> m ()
updatePrekeysImpl u c pks = do
  for_ pks $ \k -> do
    let args = (u, c, prekeyId k, prekeyKey k)
    retry x5 $ write insertClientKey (params LocalQuorum args)

claimPrekeyImpl ::
  forall r.
  ( Member (Final IO) r,
    Member (Input ClientStoreCassandraEnv) r,
    Member Metrics r,
    Member TinyLog r
  ) =>
  UserId ->
  ClientId ->
  Sem r (Maybe ClientPrekey)
claimPrekeyImpl u c = do
  cas <- inputs (.casClient)
  mClaimedKey <-
    inputs (.prekeyLocking) >>= \case
      -- Use random prekey selection strategy
      Left localLock -> embedFinal $ withLocalLock localLock $ do
        prekeys <- C.runClient cas $ retry x1 $ query userPrekeys (params LocalQuorum (u, c))
        prekey <- pickRandomPrekey prekeys
        C.runClient cas $ traverse removeAndReturnPreKey prekey
      -- Use DynamoDB based optimistic locking strategy
      Right optLockEnv -> runInputConst optLockEnv . withOptLock u c . embedFinal . C.runClient cas $ do
        prekey <- retry x1 $ query1 userPrekey (params LocalQuorum (u, c))
        traverse removeAndReturnPreKey prekey
  when (fmap (.prekeyData.prekeyId) mClaimedKey == Just lastPrekeyId) $
    Log.debug $
      field "user" (toByteString u)
        . field "client" (toByteString c)
        . msg (val "last resort prekey used")
  pure mClaimedKey
  where
    removeAndReturnPreKey :: (PrekeyId, Text) -> C.Client ClientPrekey
    removeAndReturnPreKey (i, k) = do
      when (i /= lastPrekeyId) $
        retry x1 $
          write removePrekey (params LocalQuorum (u, c, i))
      pure $ ClientPrekey c (UncheckedPrekeyBundle i k)

    pickRandomPrekey :: [(PrekeyId, Text)] -> IO (Maybe (PrekeyId, Text))
    pickRandomPrekey [] = pure Nothing
    -- unless we only have one key left
    pickRandomPrekey [pk] = pure $ Just pk
    -- pick among list of keys, except lastPrekeyId
    pickRandomPrekey pks = do
      let pks' = filter (\k -> fst k /= lastPrekeyId) pks
      ind <- randomRIO (0, length pks' - 1)
      pure $ atMay pks' ind

lookupMLSPublicKeyImpl ::
  (MonadClient m) =>
  UserId ->
  ClientId ->
  SignatureSchemeTag ->
  m (Maybe LByteString)
lookupMLSPublicKeyImpl u c ss =
  do
    clientExists <- isJust <$> retry x1 (query1 selectClientPresence (params LocalQuorum (u, c)))
    if clientExists
      then fmap fromBlob . (>>= runIdentity) <$> retry x1 (query1 selectMLSPublicKey (params LocalQuorum (u, c, ss)))
      else pure Nothing

lookupMLSKeySnapshotImpl :: (MonadClient m) => UserId -> ClientId -> m MLSKeySnapshot
lookupMLSKeySnapshotImpl u c = do
  snapshot <- lookupStoredMLSKeySnapshot u c
  clientExists <- isJust <$> retry x1 (query1 selectClientPresence (params LocalQuorum (u, c)))
  pure $ if clientExists && not (maybe False isRetiredMLSRevision snapshot.revision) then snapshot else snapshot {keys = mempty}

lookupStoredMLSKeySnapshot :: (MonadClient m) => UserId -> ClientId -> m MLSKeySnapshot
lookupStoredMLSKeySnapshot u c = do
  rows <- retry x1 (query selectMLSKeySnapshot (params LocalSerial (clientToText c, u, c)))
  pure $
    MLSKeySnapshot
      { revision = listToMaybe rows >>= \(revision, _, _) -> revision,
        keys = Map.fromList [(scheme, LBS.toStrict (fromBlob publicKey)) | (_, Just scheme, Just publicKey) <- rows]
      }

addMLSPublicKeysImpl ::
  (Member (Input ClientStoreCassandraEnv) r, Member (Final IO) r) =>
  Bool ->
  UserId ->
  ClientId ->
  [(SignatureSchemeTag, ByteString)] ->
  Sem r (Maybe DuplicateMLSPublicKey)
addMLSPublicKeysImpl allowExisting u c keys =
  runError (traverse_ (uncurry (addMLSPublicKey allowExisting u c)) keys) >>= \case
    Left e -> pure $ Just e
    Right () -> pure Nothing

addMLSPublicKey ::
  (Member (Input ClientStoreCassandraEnv) r, Member (Final IO) r, Member (Error DuplicateMLSPublicKey) r) =>
  Bool ->
  UserId ->
  ClientId ->
  SignatureSchemeTag ->
  ByteString ->
  Sem r ()
addMLSPublicKey allowExisting u c ss pk = do
  rows <-
    runCasClient $
      trans
        insertMLSPublicKeys
        ( params
            LocalQuorum
            (u, c, ss, Blob (LBS.fromStrict pk))
        )
          { serialConsistency = Just LocalSerialConsistency
          }
  case rows of
    [row]
      | C.fromRow 0 row /= Right (Just True) -> do
          -- Activation can leave a row with an empty key to preserve the
          -- clustering row. Fill it only if it still has no key.
          filled <- runCasClient $ do
            result <-
              trans
                fillMLSKeyQuery
                (params LocalQuorum (Blob (LBS.fromStrict pk), u, c, ss))
                  { serialConsistency = Just LocalSerialConsistency
                  }
            pure $ case result of
              [r] -> C.fromRow 0 r == Right (Just True)
              _ -> False
          unless filled $ do
            existing <- if allowExisting then runCasClient (lookupMLSPublicKeyImpl u c ss) else pure Nothing
            unless (maybe False ((== pk) . LBS.toStrict) existing) $ throw DuplicateMLSPublicKey
    _ -> pure ()

-- | A lightweight transaction, so that concurrent rotations cannot both
-- succeed. When its outcome is unknown (e.g. on a timeout), the request fails,
-- and a retry finds either the expected or the new key.
replaceMLSPublicKeyImpl ::
  (MonadClient m) =>
  UserId ->
  ClientId ->
  SignatureSchemeTag ->
  ByteString ->
  ByteString ->
  m (Either (Maybe ByteString) ())
replaceMLSPublicKeyImpl u c ss expected new
  | expected == new = do
      mKey <- currentKey
      pure $ if mKey == Just expected then Right () else Left mKey
  | otherwise = do
      rows <-
        trans
          replaceMLSPublicKeyQuery
          ( params
              LocalQuorum
              (Blob (LBS.fromStrict new), u, c, ss, Blob (LBS.fromStrict expected), clientToText c, u, clientToText c)
          )
            { serialConsistency = Just LocalSerialConsistency
            }
      case rows of
        [row] | C.fromRow 0 row == Right (Just True) -> pure (Right ())
        _ -> Left <$> currentKey
  where
    currentKey = Map.lookup ss . (.keys) <$> lookupMLSKeySnapshotImpl u c

publishMLSKeyRevisionImpl ::
  (MonadClient m) =>
  UserId ->
  ClientId ->
  Maybe MLSKeyRevision ->
  MLSKeyRevision ->
  Map SignatureSchemeTag (ByteString, ByteString) ->
  m Bool
publishMLSKeyRevisionImpl u c expected fresh changes
  | not (canPublishMLSKeyRevision expected fresh changes) = pure False
  | maybe False isRetiredMLSRevision expected || isRetiredMLSRevision fresh = pure False
  | otherwise = do
      rows <- transBatch LocalQuorum LocalSerialConsistency (revisionChange : keyChanges)
      case rows of
        row : _ | Right (Just applied) <- C.fromRow 0 row -> pure applied
        _ -> liftIO $ fail "Missing applied status for MLS key revision publication"
  where
    client = clientToText c
    blob = Blob . LBS.fromStrict
    revisionChange = BatchQuery changeMLSRevisionQuery (client, Just fresh, u, client, expected)
    keyChanges =
      [ BatchQuery publishMLSPublicKeyQuery (blob new, u, c, scheme, blob old)
      | (scheme, (old, new)) <- Map.toList changes
      ]

publishMLSPublicKeyQuery :: QueryString W (Blob, UserId, ClientId, SignatureSchemeTag, Blob) Row
publishMLSPublicKeyQuery =
  "UPDATE mls_public_keys SET key = ? WHERE user = ? AND client = ? AND sig_scheme = ? IF key = ?"

-------------------------------------------------------------------------------
-- Queries

insertClient :: PrepQuery W (UserId, ClientId, UTCTimeMillis, ClientType, Maybe Text, Maybe ClientClass, Maybe CookieLabel, Maybe Text, Maybe (C.Set ClientCapability)) ()
insertClient = "INSERT INTO clients (user, client, tstamp, type, label, class, cookie, model, capabilities) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"

updateClientLabelQuery :: PrepQuery W (Maybe Text, UserId, ClientId) ()
updateClientLabelQuery = {- `IF EXISTS`, but that requires benchmarking -} "UPDATE clients SET label = ? WHERE user = ? AND client = ?"

updateClientCapabilitiesQuery :: PrepQuery W (Maybe (C.Set ClientCapability), UserId, ClientId) ()
updateClientCapabilitiesQuery = {- `IF EXISTS`, but that requires benchmarking -} "UPDATE clients SET capabilities = ? WHERE user = ? AND client = ?"

updateClientLastActiveQuery :: PrepQuery W (UTCTime, UserId, ClientId) Row
updateClientLastActiveQuery = "UPDATE clients SET last_active = ? WHERE user = ? AND client = ? IF EXISTS"

selectClientIds :: PrepQuery R (Identity UserId) (Identity ClientId)
selectClientIds = "SELECT client from clients where user = ?"

selectClients :: PrepQuery R (Identity UserId) (ClientId, ClientType, UTCTimeMillis, Maybe Text, Maybe ClientClass, Maybe CookieLabel, Maybe Text, Maybe (C.Set ClientCapability), Maybe UTCTime)
selectClients = "SELECT client, type, tstamp, label, class, cookie, model, capabilities, last_active from clients where user = ?"

selectPubClients :: PrepQuery R (Identity UserId) (ClientId, Maybe ClientClass)
selectPubClients = "SELECT client, class from clients where user = ?"

selectClient :: PrepQuery R (UserId, ClientId) (ClientId, ClientType, UTCTimeMillis, Maybe Text, Maybe ClientClass, Maybe CookieLabel, Maybe Text, Maybe (C.Set ClientCapability), Maybe UTCTime)
selectClient = "SELECT client, type, tstamp, label, class, cookie, model, capabilities, last_active from clients where user = ? and client = ?"

selectClientPresence :: PrepQuery R (UserId, ClientId) (Identity ClientId)
selectClientPresence = "SELECT client from clients where user = ? and client = ?"

insertClientKey :: PrepQuery W (UserId, ClientId, PrekeyId, Text) ()
insertClientKey = "INSERT INTO prekeys (user, client, key, data) VALUES (?, ?, ?, ?)"

removeClient :: PrepQuery W (UserId, ClientId) ()
removeClient = "DELETE FROM clients where user = ? and client = ?"

removeClientKeys :: PrepQuery W (UserId, ClientId) ()
removeClientKeys = "DELETE FROM prekeys where user = ? and client = ?"

userPrekey :: PrepQuery R (UserId, ClientId) (PrekeyId, Text)
userPrekey = "SELECT key, data FROM prekeys where user = ? and client = ? LIMIT 1"

userPrekeys :: PrepQuery R (UserId, ClientId) (PrekeyId, Text)
userPrekeys = "SELECT key, data FROM prekeys where user = ? and client = ?"

selectPrekeyIds :: PrepQuery R (UserId, ClientId) (Identity PrekeyId)
selectPrekeyIds = "SELECT key FROM prekeys where user = ? and client = ?"

selectPrekeyPresence :: PrepQuery R (UserId, ClientId) (Identity PrekeyId)
selectPrekeyPresence = "SELECT key FROM prekeys where user = ? and client = ? LIMIT 1"

removePrekey :: PrepQuery W (UserId, ClientId, PrekeyId) ()
removePrekey = "DELETE FROM prekeys where user = ? and client = ? and key = ?"

selectMLSPublicKey :: PrepQuery R (UserId, ClientId, SignatureSchemeTag) (Identity (Maybe Blob))
selectMLSPublicKey = "SELECT key from mls_public_keys where user = ? and client = ? and sig_scheme = ?"

selectMLSPublicKeys :: PrepQuery R (UserId, ClientId) (Maybe SignatureSchemeTag, Maybe Blob)
selectMLSPublicKeys = "SELECT sig_scheme, key from mls_public_keys where user = ? and client = ?"

selectMLSPublicKeysByUser :: PrepQuery R (Identity UserId) (Maybe ClientId, Maybe SignatureSchemeTag, Maybe Blob)
selectMLSPublicKeysByUser = "SELECT client, sig_scheme, key from mls_public_keys where user = ?"

insertMLSPublicKeys :: PrepQuery W (UserId, ClientId, SignatureSchemeTag, Blob) Row
insertMLSPublicKeys =
  "INSERT INTO mls_public_keys (user, client, sig_scheme, key) \
  \VALUES (?, ?, ?, ?) IF NOT EXISTS"

-- Keep the clustering row so that the static revision map never has to
-- stand alone when inserting a key for a recreated client.
clearMLSKeyQuery :: QueryString W (UserId, ClientId, SignatureSchemeTag) Row
clearMLSKeyQuery =
  "DELETE key FROM mls_public_keys WHERE user = ? AND client = ? AND sig_scheme = ?"

installMLSKeyQuery :: QueryString W (UserId, ClientId, SignatureSchemeTag, Blob) Row
installMLSKeyQuery =
  "INSERT INTO mls_public_keys (user, client, sig_scheme, key) VALUES (?, ?, ?, ?)"

fillMLSKeyQuery :: PrepQuery W (Blob, UserId, ClientId, SignatureSchemeTag) Row
fillMLSKeyQuery =
  "UPDATE mls_public_keys SET key = ? WHERE user = ? AND client = ? AND sig_scheme = ? IF key = null"

selectMLSKeySnapshot :: PrepQuery R (Text, UserId, ClientId) (Maybe MLSKeyRevision, Maybe SignatureSchemeTag, Maybe Blob)
selectMLSKeySnapshot =
  "SELECT mls_revisions[?], sig_scheme, key FROM mls_public_keys WHERE user = ? AND client = ?"

-- | The key row and the static revision map belong to the same user partition.
-- Use a prepared CQL batch with 'trans' to read the conditional result rows.
replaceMLSPublicKeyQuery :: PrepQuery W (Blob, UserId, ClientId, SignatureSchemeTag, Blob, Text, UserId, Text) Row
replaceMLSPublicKeyQuery =
  "BEGIN BATCH \
  \UPDATE mls_public_keys SET key = ? WHERE user = ? AND client = ? AND sig_scheme = ? IF key = ?; \
  \UPDATE mls_public_keys SET mls_revisions[?] = null WHERE user = ? IF mls_revisions[?] = null; \
  \APPLY BATCH"

-------------------------------------------------------------------------------
-- Conversions

toClient ::
  [(SignatureSchemeTag, Blob)] ->
  ( ClientId,
    ClientType,
    UTCTimeMillis,
    Maybe Text,
    Maybe ClientClass,
    Maybe CookieLabel,
    Maybe Text,
    Maybe (C.Set ClientCapability),
    Maybe UTCTime
  ) ->
  Client
toClient keys (cid, cty, tme, lbl, cls, cok, mdl, cps, lastActive) =
  Client
    { clientId = cid,
      clientType = cty,
      clientTime = tme,
      clientClass = cls,
      clientLabel = lbl,
      clientCookie = cok,
      clientModel = mdl,
      clientCapabilities = ClientCapabilityList $ maybe Set.empty (Set.fromList . C.fromSet) cps,
      clientMLSPublicKeys = fmap (LBS.toStrict . fromBlob) (Map.fromList keys),
      clientLastActive = lastActive
    }
