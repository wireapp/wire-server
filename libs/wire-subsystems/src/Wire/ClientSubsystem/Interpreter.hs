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

module Wire.ClientSubsystem.Interpreter
  ( runClientSubsystem,
    ClientError (..),
    ClientDataError (..),
    ClientSubsystemConfig (..),
  )
where

import Control.Monad
import Data.Bifunctor
import Data.ByteString.Conversion
import Data.Default
import Data.Domain
import Data.Id
import Data.Json.Util (ToJSONObject (..), toUTCTimeMillis)
import Data.List.Extra (chunksOf)
import Data.Map qualified as Map
import Data.Misc
import Data.Qualified
import Data.Set ((\\))
import Data.Set qualified as Set
import Data.Time.Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Imports hiding ((\\))
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.TinyLog (TinyLog)
import System.Logger.Message
import Wire.API.Federation.API
import Wire.API.Federation.API.Brig as FederatedBrig
import Wire.API.Federation.Error
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential (mkClientIdentity)
import Wire.API.MLS.KeyPackage (KeyPackageData (..), kpRef)
import Wire.API.MLS.KeyRotation
import Wire.API.MLS.Serialisation (RawMLS (..))
import Wire.API.Push.V2 qualified as V2
import Wire.API.Team.LegalHold
import Wire.API.Team.LegalHold.Internal
import Wire.API.User as User
import Wire.API.User.Client hiding (UpdateClient)
import Wire.API.User.Client qualified as Data
import Wire.API.User.Client.Prekey
import Wire.API.UserEvent
import Wire.API.UserMap
import Wire.AuthenticationSubsystem (AuthenticationSubsystem)
import Wire.AuthenticationSubsystem qualified as Authentication
import Wire.AuthenticationSubsystem.Error
import Wire.ClientStore (ClientStore, DuplicateMLSPublicKey (..))
import Wire.ClientStore qualified as ClientStore
import Wire.ClientSubsystem (ClientSubsystem (..), ReAuthPolicy (..))
import Wire.ClientSubsystem.Error
import Wire.DeleteQueue (DeleteQueue)
import Wire.DeleteQueue qualified as DeleteQueue
import Wire.EmailSubsystem (EmailSubsystem)
import Wire.EmailSubsystem qualified as Email
import Wire.Events as Events
import Wire.FederationAPIAccess
import Wire.GalleyAPIAccess as GalleyAPIAccess
import Wire.MlsKeyPackageSubsystem (MlsKeyPackageSubsystem, validateKeyPackageLifetime)
import Wire.MlsKeyPackageSubsystem qualified as Mls
import Wire.MlsKeyRotationSubsystem (MlsKeyRotationSubsystem, publishMLSKeyRotation)
import Wire.NotificationSubsystem
import Wire.Sem.Concurrency
import Wire.Sem.Logger qualified as Log
import Wire.Sem.Now qualified as Now
import Wire.UserSubsystem (UserSubsystem)
import Wire.UserSubsystem qualified as UserSubsystem
import Wire.Util

data ClientSubsystemConfig = ClientSubsystemConfig
  { userMaxPermClients :: Int,
    consumableNotificationsEnabled :: Bool,
    keyPackageMaximumLifetime :: Maybe NominalDiffTime,
    publishMlsKeyRevisions :: Bool
  }

runClientSubsystem ::
  ( Member ClientStore r,
    Member (Input (Local ())) r,
    Member TinyLog r,
    HasBrigFederationAccess m r,
    Member (Error ClientError) r,
    Member Now.Now r,
    Member NotificationSubsystem r,
    Member GalleyAPIAccess r,
    Member Events r,
    Member EmailSubsystem r,
    Member DeleteQueue r,
    Member (Input ClientSubsystemConfig) r,
    Member (Error FederationError) r,
    Member (Concurrency 'Unsafe) r,
    Member MlsKeyPackageSubsystem r,
    Member MlsKeyRotationSubsystem r
  ) =>
  InterpreterFor AuthenticationSubsystem (UserSubsystem ': r) ->
  InterpreterFor UserSubsystem r ->
  InterpreterFor ClientSubsystem r
runClientSubsystem runAuth runUser =
  interpret $
    runUser . runAuth . \case
      InternalGetActivityTimestamps uid -> internalGetActivityTimestamps uid
      LookupLocalClient uid cid -> lookupLocalClient uid cid
      LookupLocalClients uid -> lookupLocalClients uid
      LookupLocalPublicClientsBulk uids -> lookupLocalPublicClientsBulk uids
      LookupPublicClient quid cid -> lookupPubClient quid cid
      LookupPublicClients quid -> lookupPubClients quid
      LookupPublicClientsBulk quids -> lookupPubClientsBulk quids
      AddClient luid conn new -> addClient def luid conn new
      AddClientWithPolicy policy luid conn new -> addClient policy luid conn new
      UpsertClient luid client new capabilities -> mapError ClientDataError $ upsertClient def luid client new capabilities
      OnClientEvent uid con event -> onClientEvent uid con event
      EnqueueClientDeletion uid con client -> execDelete uid con client
      RemoveClient uid conn cid mPwd -> rmClient uid conn cid mPwd
      RemoveLegalHoldClient uid -> removeLegalHoldClient uid
      PublishLegalHoldClientRequested uid req -> publishLegalHoldClientRequested uid req
      UpdateClient uid cid payload -> updateClient uid cid payload
      ClaimPrekey protectee uid domain cid -> claimPrekey protectee uid domain cid
      ClaimLocalPrekey protectee uid cid -> claimLocalPrekey protectee uid cid
      ClaimPrekeyBundle protectee domain uid -> claimPrekeyBundle protectee domain uid
      ClaimLocalPrekeyBundle protectee uid -> claimLocalPrekeyBundle protectee uid
      ClaimMultiPrekeyBundlesV3 protectee qucs -> claimMultiPrekeyBundlesV3 protectee qucs
      ClaimMultiPrekeyBundles protectee qucs -> claimMultiPrekeyBundles protectee qucs
      ClaimLocalMultiPrekeyBundles protectee ucs -> claimLocalMultiPrekeyBundles protectee ucs

-- nb. We must ensure that the set of clients known to brig is always
-- a superset of the clients known to galley.
addClient ::
  ( Member UserSubsystem r,
    Member (Error ClientError) r,
    Member ClientStore r,
    Member Now.Now r,
    Member AuthenticationSubsystem r,
    Member NotificationSubsystem r,
    Member GalleyAPIAccess r,
    Member Events r,
    Member EmailSubsystem r,
    Member DeleteQueue r,
    Member (Input ClientSubsystemConfig) r
  ) =>
  ReAuthPolicy ->
  Local UserId ->
  Maybe ConnId ->
  NewClient ->
  Sem r Client
addClient policy luid@(tUnqualified -> uid) con new = do
  conf <- input
  usr <- UserSubsystem.getAccountNoFilter luid >>= maybe (throw (ClientUserNotFound uid)) pure
  verifyCode (newClientVerificationCode new)
  let mCapabilities :: Maybe ClientCapabilityList
      mCapabilities = updateLhDevice $ newClientCapabilities new
        where
          updateLhDevice :: Maybe ClientCapabilityList -> Maybe ClientCapabilityList
          updateLhDevice =
            if newClientType new == LegalHoldClientType
              then Just . ClientCapabilityList . maybe (Set.singleton implicitConsent) (Set.insert implicitConsent . fromClientCapabilityList)
              else id
          implicitConsent = ClientSupportsLegalholdImplicitConsent
  (client0, old, count) <- mapError ClientDataError (upsertClient policy luid clientId new mCapabilities)
  let client = client0 {clientMLSPublicKeys = newClientMLSPublicKeys new}
  when (conf.consumableNotificationsEnabled && supportsConsumableNotifications client) $
    setupConsumableNotifications uid client.clientId
  for_ old $ execDelete uid con
  GalleyAPIAccess.newClient uid client.clientId
  onClientEvent uid con (ClientAdded client)
  when (clientType client == LegalHoldClientType) $ Events.generateUserEvent uid con (UserLegalHoldEnabled uid)
  when (count > 1) $
    for_ (userEmail usr) $ \email ->
      Email.sendNewClientEmail email (userDisplayName usr) client (userLocale usr)
  pure client
  where
    clientId = clientIdFromPrekey (unpackLastPrekey $ newClientLastKey new)

    verifyCode mbCode =
      -- this only happens inside the login flow (in particular, when logging in from a new device)
      -- the code obtained for logging in is used a second time for adding the device
      Authentication.enforceVerificationCodeEither luid mbCode User.Login >>= \case
        Left VerificationCodeRequired -> throw ClientCodeAuthenticationRequired
        Left VerificationCodeNoPendingCode -> throw ClientCodeAuthenticationFailed
        Left VerificationCodeNoEmail -> throw ClientCodeAuthenticationFailed
        Right () -> pure ()

upsertClient ::
  forall r.
  ( Member AuthenticationSubsystem r,
    Member ClientStore r,
    Member Now.Now r,
    Member (Error ClientDataError) r,
    Member (Input ClientSubsystemConfig) r
  ) =>
  ReAuthPolicy ->
  Local UserId ->
  ClientId ->
  NewClient ->
  Maybe ClientCapabilityList ->
  Sem r (Client, [Client], Word)
upsertClient (ReAuthPolicy reAuthPolicy) u newId c caps = do
  conf <- input
  clients <- ClientStore.lookupClients (tUnqualified u)
  let typed = filter ((== newClientType c) . clientType) clients
      count = length typed
      upsert = any exists typed
  when (reAuthPolicy count upsert) do
    (Authentication.reauthenticateEither (tUnqualified u) (newClientPassword c))
      >>= either (throw . ClientReAuthError) pure
  let capacity = fmap (+ (-count)) (limit conf)
  unless (maybe True (> 0) capacity || upsert) $ throw TooManyClients
  new <- insert (tUnqualified u)
  let !total = fromIntegral (length clients + if upsert then 0 else 1)
      old = maybe (filter (not . exists) typed) (const []) (limit conf)
  pure (new, old, total)
  where
    limit :: ClientSubsystemConfig -> Maybe Int
    limit conf = case newClientType c of
      PermanentClientType -> Just conf.userMaxPermClients
      TemporaryClientType -> Nothing
      LegalHoldClientType -> Nothing

    exists :: Client -> Bool
    exists = (==) newId . (.clientId)

    insert uid = do
      now <- toUTCTimeMillis <$> Now.get
      let prekeys = unpackLastPrekey (newClientLastKey c) : newClientPrekeys c
      unless (all checkPrekeyBundle prekeys) $
        throw MalformedPrekeys
      mErr <- ClientStore.upsert uid newId now (c {newClientCapabilities = caps})
      case mErr of
        Just DuplicateMLSPublicKey -> throw MLSPublicKeyDuplicate
        Nothing ->
          pure $!
            Client
              { clientId = newId,
                clientType = newClientType c,
                clientTime = now,
                clientClass = newClientClass c,
                clientLabel = newClientLabel c,
                clientCookie = newClientCookie c,
                clientModel = newClientModel c,
                clientCapabilities = fromMaybe mempty caps,
                clientMLSPublicKeys = mempty,
                clientLastActive = Nothing
              }

internalGetActivityTimestamps :: (Member ClientStore r) => UserId -> Sem r [Maybe UTCTime]
internalGetActivityTimestamps = ClientStore.getActivityTimestamps

lookupLocalClient :: (Member ClientStore r) => UserId -> ClientId -> Sem r (Maybe Client)
lookupLocalClient uid = ClientStore.lookupClient uid

lookupLocalClients :: (Member ClientStore r) => UserId -> Sem r [Client]
lookupLocalClients = ClientStore.lookupClients

lookupPubClient ::
  ( Member ClientStore r,
    Member (Input (Local ())) r,
    Member TinyLog r,
    HasBrigFederationAccess m r
  ) =>
  Qualified UserId -> ClientId -> Sem r (Maybe PubClient)
lookupPubClient qid cid = do
  clients <- lookupPubClients qid
  pure $ find ((== cid) . pubClientId) clients

lookupPubClients ::
  ( Member ClientStore r,
    Member (Input (Local ())) r,
    Member TinyLog r,
    HasBrigFederationAccess m r
  ) =>
  Qualified UserId -> Sem r [PubClient]
lookupPubClients qid@(Qualified uid domain) = do
  getForUser <$> lookupPubClientsBulk [qid]
  where
    getForUser :: QualifiedUserMap (Set PubClient) -> [PubClient]
    getForUser qmap = fromMaybe [] $ do
      um <- userMap <$> Map.lookup domain (qualifiedUserMap qmap)
      Set.toList <$> Map.lookup uid um

lookupPubClientsBulk ::
  ( Member ClientStore r,
    Member (Input (Local ())) r,
    Member TinyLog r,
    HasBrigFederationAccess m r
  ) =>
  [Qualified UserId] -> Sem r (QualifiedUserMap (Set PubClient))
lookupPubClientsBulk qualifiedUids = do
  loc <- qualifyLocal ()
  let (localUsers, remoteUsers) = partitionQualified loc qualifiedUids
  remoteUserClientMap <- getRemoteClients $ indexQualified (fmap tUntagged remoteUsers)
  localUserClientMap <- Map.singleton (tDomain loc) <$> ClientStore.lookupPubClientsBulk localUsers
  pure $ QualifiedUserMap (Map.union localUserClientMap remoteUserClientMap)
  where
    getRemoteClients uids = do
      results <-
        traverse
          (\(d, ids) -> mapLeft (const d) . fmap (d,) <$> (getFederatedUserClients d (GetUserClients ids)))
          (Map.toList uids)
      forM_ (lefts results) $ \d ->
        Log.warn $
          field "remote_domain" (domainText d)
            ~~ msg (val "Failed to fetch clients for domain")
      pure $ Map.fromList (rights results)

lookupLocalPublicClientsBulk :: (Member ClientStore r) => [UserId] -> Sem r (UserMap (Set PubClient))
lookupLocalPublicClientsBulk = ClientStore.lookupPubClientsBulk

getFederatedUserClients ::
  ( Member TinyLog r,
    HasBrigFederationAccess m r
  ) =>
  Domain ->
  GetUserClients ->
  Sem r (Either FederationError (UserMap (Set PubClient)))
getFederatedUserClients domain guc = do
  Log.info $ msg @Text "Brig-federation: get users' clients from remote backend"
  runFederatedEither (toRemoteUnsafe domain ()) $ fedClient @'Brig @"get-user-clients" guc

onClientEvent ::
  (Member NotificationSubsystem r) =>
  -- | Originator of the event.
  UserId ->
  -- | Client connection ID.
  Maybe ConnId ->
  -- | The event.
  ClientEvent ->
  Sem r ()
onClientEvent orig conn e = do
  let event = ClientEvent e
  let rcpt = Recipient orig V2.RecipientClientsAll
  pushNotifications
    [ def
        { origin = Just orig,
          json = toJSONObject event,
          recipients = [rcpt],
          conn,
          apsData = toApsData event
        }
    ]

-- | Enqueue an orderly deletion of an existing client.
execDelete ::
  ( Member DeleteQueue r,
    Member AuthenticationSubsystem r,
    Member ClientStore r
  ) =>
  UserId ->
  Maybe ConnId ->
  Client ->
  Sem r ()
execDelete u con c = do
  for_ (clientCookie c) $ \l -> Authentication.revokeCookies u [] [l]
  DeleteQueue.enqueueClientDeletion c.clientId u con
  ClientStore.delete u c.clientId

-- nb. We must ensure that the set of clients known to brig is always
-- a superset of the clients known to galley.
rmClient ::
  ( Member AuthenticationSubsystem r,
    Member ClientStore r,
    Member (Error ClientError) r,
    Member DeleteQueue r
  ) =>
  UserId ->
  ConnId ->
  ClientId ->
  Maybe PlainTextPassword6 ->
  Sem r ()
rmClient u con clt pw =
  maybe (throw ClientNotFound) fn =<< ClientStore.lookupClient u clt
  where
    fn client = do
      case clientType client of
        -- Legal hold clients can't be removed
        LegalHoldClientType -> throw ClientLegalHoldCannotBeRemoved
        -- Temporary clients don't need to re-auth
        TemporaryClientType -> pure ()
        -- All other clients must authenticate
        _ ->
          (Authentication.reauthenticateEither u pw)
            >>= either (throw . ClientDataError . ClientReAuthError) (const $ pure ())
      execDelete u (Just con) client

removeLegalHoldClient ::
  ( Member Events r,
    Member ClientStore r,
    Member DeleteQueue r,
    Member AuthenticationSubsystem r
  ) =>
  UserId ->
  Sem r ()
removeLegalHoldClient uid = do
  clients <- ClientStore.lookupClients uid
  -- Should only be one; but just in case we'll treat it as a list
  let legalHoldClients = filter ((== LegalHoldClientType) . clientType) clients
  -- maybe log if this isn't the case
  forM_ legalHoldClients (execDelete uid Nothing)
  Events.generateUserEvent uid Nothing (UserLegalHoldDisabled uid)

publishLegalHoldClientRequested :: (Member Events r) => UserId -> LegalHoldClientRequest -> Sem r ()
publishLegalHoldClientRequested targetUser (LegalHoldClientRequest _requester lastPrekey') =
  Events.generateUserEvent targetUser Nothing lhClientEvent
  where
    clientId :: ClientId
    clientId = clientIdFromPrekey $ unpackLastPrekey lastPrekey'

    eventData :: LegalHoldClientRequestedData
    eventData = LegalHoldClientRequestedData targetUser lastPrekey' clientId

    lhClientEvent :: UserEvent
    lhClientEvent = LegalHoldClientRequested eventData

updateClient ::
  ( Member NotificationSubsystem r,
    Member ClientStore r,
    Member MlsKeyPackageSubsystem r,
    Member MlsKeyRotationSubsystem r,
    Member Now.Now r,
    Member (Input (Local ())) r,
    Member (Error ClientError) r,
    Member (Input ClientSubsystemConfig) r
  ) =>
  UserId ->
  ClientId ->
  Data.UpdateClient ->
  Sem r ()
updateClient uid cid req = do
  conf <- input @ClientSubsystemConfig
  client <- ClientStore.lookupClient uid cid >>= maybe (throw ClientNotFound) pure
  let lk = maybeToList (unpackLastPrekey <$> req.updateClientLastKey)
      prekeys = lk ++ req.updateClientPrekeys
  unless (all checkPrekeyBundle prekeys) $ throw (ClientDataError MalformedPrekeys)
  for_ req.updateClientCapabilities $ \caps ->
    unless (client.clientCapabilities.fromClientCapabilityList `Set.isSubsetOf` caps.fromClientCapabilityList) $
      throw ClientCapabilitiesCannotBeRemoved

  rotationSnapshot <-
    if Map.null req.updateClientMLSKeyRotations
      then pure Nothing
      else Just <$> ClientStore.lookupMLSKeySnapshot uid cid
  let registeredKeys = maybe client.clientMLSPublicKeys (.keys) rotationSnapshot
      newKeys =
        Map.differenceWith
          (\key registered -> key <$ guard (key /= registered))
          (req.updateClientMLSPublicKeys `Map.difference` req.updateClientMLSKeyRotations)
          registeredKeys
  unless (Map.null (Map.intersection newKeys registeredKeys)) $
    throw (ClientDataError MLSPublicKeyDuplicate)

  for_ rotationSnapshot $ \snapshot -> do
    rotations <- validateKeyRotations conf.keyPackageMaximumLifetime uid (client {clientMLSPublicKeys = snapshot.keys}) req
    if conf.publishMlsKeyRevisions || isJust snapshot.revision
      then publishRotations uid cid snapshot.revision rotations
      else traverse_ (rotateMLSKey uid cid) rotations

  for_ req.updateClientLabel $ ClientStore.updateLabel uid cid . Just
  for_ req.updateClientCapabilities $ \caps -> do
    let addedCapabilities = caps.fromClientCapabilityList \\ client.clientCapabilities.fromClientCapabilityList
    when (conf.consumableNotificationsEnabled && ClientSupportsConsumableNotifications `Set.member` addedCapabilities) $
      setupConsumableNotifications uid cid
    ClientStore.updateCapabilities uid cid (Just caps)
  ClientStore.updatePrekeys uid cid prekeys
  mErr <- ClientStore.addMLSPublicKeys uid cid (Map.assocs newKeys)
  case mErr of
    Just DuplicateMLSPublicKey -> throw (ClientDataError MLSPublicKeyDuplicate)
    Nothing -> pure ()

-- | A validated rotation of the MLS signature key of a client.
data ValidatedKeyRotation = ValidatedKeyRotation
  { scheme :: SignatureSchemeTag,
    registeredKey :: ByteString,
    newKey :: ByteString,
    cipherSuite :: CipherSuiteTag,
    keyPackage :: KeyPackageData
  }

validateKeyRotations ::
  ( Member Now.Now r,
    Member (Input (Local ())) r,
    Member (Error ClientError) r
  ) =>
  Maybe NominalDiffTime ->
  UserId ->
  Client ->
  Data.UpdateClient ->
  Sem r [ValidatedKeyRotation]
validateKeyRotations maxLifetime uid client req = do
  quid <- tUntagged <$> qualifyLocal uid
  now <- utcTimeToPOSIXSeconds <$> Now.get
  let identity = mkClientIdentity quid client.clientId
      rotationError = throw . ClientDataError . MLSKeyRotationError
  for (Map.assocs req.updateClientMLSKeyRotations) $ \(scheme, rotation) -> do
    newKey <-
      maybe (rotationError "The new key of a key rotation is missing from mls_public_keys") pure $
        Map.lookup scheme req.updateClientMLSPublicKeys
    registeredKey <-
      maybe (rotationError "No key is registered for the signature scheme of a key rotation") pure $
        Map.lookup scheme client.clientMLSPublicKeys
    (cipherSuite, lifetime) <-
      either (rotationError . keyRotationErrorText) pure $
        validateKeyRotationKeyPackage identity scheme newKey rotation
    either rotationError pure $
      validateKeyPackageLifetime now maxLifetime lifetime
    -- On a retry, the new key is already registered, and the signature, made
    -- with the replaced key, cannot be checked anymore. Skipping it is safe:
    -- the key package is still checked to be signed with the new key, which
    -- is then the registered one.
    unless (registeredKey == newKey) $
      either (rotationError . keyRotationErrorText) pure $
        verifyKeyRotationSignature cipherSuite registeredKey rotation
    pure
      ValidatedKeyRotation
        { scheme,
          registeredKey,
          newKey,
          cipherSuite,
          keyPackage = KeyPackageData rotation.keyPackage.raw
        }

publishRotations ::
  (Members '[ClientStore, MlsKeyRotationSubsystem, Error ClientError] r) =>
  UserId ->
  ClientId ->
  Maybe MLSKeyRevision ->
  [ValidatedKeyRotation] ->
  Sem r ()
publishRotations uid cid expected rotations = do
  let changed = filter (\r -> r.registeredKey /= r.newKey) rotations
      changes = Map.fromList [(r.scheme, (r.registeredKey, r.newKey)) | r <- changed]
      seeds = [(kpRef r.cipherSuite r.keyPackage, r.cipherSuite, r.keyPackage) | r <- changed]
  unless (null changed) $
    publishMLSKeyRotation uid cid expected changes seeds >>= \case
      Just _ -> pure ()
      Nothing -> do
        current <- ClientStore.lookupMLSKeySnapshot uid cid
        unless (isJust current.revision && Map.isSubmapOf (Map.map snd changes) current.keys) $
          throw . ClientDataError $
            MLSKeyRotationError "The registered key changed concurrently"

rotateMLSKey ::
  ( Member ClientStore r,
    Member MlsKeyPackageSubsystem r,
    Member (Error ClientError) r
  ) =>
  UserId ->
  ClientId ->
  ValidatedKeyRotation ->
  Sem r ()
rotateMLSKey uid cid rotation = do
  replaced <-
    if rotation.registeredKey == rotation.newKey
      then pure False
      else
        ClientStore.replaceMLSPublicKey uid cid rotation.scheme rotation.registeredKey rotation.newKey >>= \case
          Right () -> pure True
          -- a concurrent identical request replaced the key
          Left current | current == Just rotation.newKey -> pure False
          Left _ ->
            throw . ClientDataError $
              MLSKeyRotationError "The registered key changed concurrently"
  -- The key package is only stored by the request replacing the key: on a
  -- retry, it might have been claimed already. If it is lost (e.g. on a
  -- failure right after the replacement), the client uploads new ones.
  when replaced $
    Mls.insertMlsKeyPackages uid cid [(kpRef rotation.cipherSuite rotation.keyPackage, rotation.cipherSuite, rotation.keyPackage)]
  Mls.deleteMlsKeyPackagesNotSignedBy uid cid rotation.scheme rotation.newKey

---------------------------------------------------------------------------------------
-- Prekeys

claimPrekey ::
  ( Member (Input (Local ())) r,
    Member TinyLog r,
    Member ClientStore r,
    Member DeleteQueue r,
    Member AuthenticationSubsystem r,
    Member GalleyAPIAccess r,
    HasBrigFederationAccess m r,
    Member (Error FederationError) r
  ) =>
  LegalholdProtectee ->
  UserId ->
  Domain ->
  ClientId ->
  Sem r (Maybe ClientPrekey)
claimPrekey protectee uid domain cid = do
  isDomainLocal <- isLocalDomain domain
  if isDomainLocal
    then claimLocalPrekey protectee uid cid
    else claimRemotePrekey (Qualified uid domain) cid

claimLocalPrekey ::
  ( Member ClientStore r,
    Member TinyLog r,
    Member DeleteQueue r,
    Member AuthenticationSubsystem r,
    Member GalleyAPIAccess r
  ) =>
  LegalholdProtectee ->
  UserId ->
  ClientId ->
  Sem r (Maybe ClientPrekey)
claimLocalPrekey protectee user client = do
  GalleyAPIAccess.guardLegalHold protectee (mkUserClients [(user, [client])])
  prekey <- ClientStore.claimPrekey user client
  when (isNothing prekey) (noPrekeys user client)
  pure prekey

claimRemotePrekey ::
  ( Member TinyLog r,
    HasBrigFederationAccess m r,
    Member (Error FederationError) r
  ) =>
  Qualified UserId ->
  ClientId ->
  Sem r (Maybe ClientPrekey)
claimRemotePrekey (Qualified user domain) client = do
  Log.info $ msg @Text "Brig-federation: claiming remote prekey"
  runFederated (toRemoteUnsafe domain ()) $ fedClient @'Brig @"claim-prekey" (user, client)

claimPrekeyBundle ::
  ( Member ClientStore r,
    Member TinyLog r,
    HasBrigFederationAccess m r,
    Member GalleyAPIAccess r,
    Member (Input (Local ())) r,
    Member (Error ClientError) r
  ) =>
  LegalholdProtectee -> Domain -> UserId -> Sem r PrekeyBundle
claimPrekeyBundle protectee domain uid = do
  isDomainLocal <- isLocalDomain domain
  if isDomainLocal
    then claimLocalPrekeyBundle protectee uid
    else claimRemotePrekeyBundle (Qualified uid domain)

claimLocalPrekeyBundle :: (Member ClientStore r, Member GalleyAPIAccess r) => LegalholdProtectee -> UserId -> Sem r PrekeyBundle
claimLocalPrekeyBundle protectee u = do
  clients <- map (.clientId) <$> ClientStore.lookupClients u
  GalleyAPIAccess.guardLegalHold protectee (mkUserClients [(u, clients)])
  PrekeyBundle u . catMaybes <$> mapM (ClientStore.claimPrekey u) clients

claimRemotePrekeyBundle ::
  ( Member TinyLog r,
    HasBrigFederationAccess m r,
    Member (Error ClientError) r
  ) =>
  Qualified UserId ->
  Sem r PrekeyBundle
claimRemotePrekeyBundle (Qualified user domain) = do
  Log.info $ msg @Text "Brig-federation: claiming remote prekey bundle"
  mapError ClientFederationError $ runFederated (toRemoteUnsafe domain ()) $ fedClient @'Brig @"claim-prekey-bundle" user

claimMultiPrekeyBundlesInternal ::
  forall r.
  ( Member (Concurrency 'Unsafe) r,
    Member ClientStore r,
    Member (Input (Local ())) r,
    Member GalleyAPIAccess r,
    Member TinyLog r,
    Member DeleteQueue r,
    Member AuthenticationSubsystem r
  ) =>
  LegalholdProtectee ->
  QualifiedUserClients ->
  Sem r ([Qualified UserClientPrekeyMap], [Remote UserClients])
claimMultiPrekeyBundlesInternal protectee quc = do
  loc <- qualifyLocal ()
  let (locals, remotes) =
        partitionQualifiedAndTag
          loc
          ( map
              (fmap UserClients . uncurry (flip Qualified))
              (Map.assocs (qualifiedUserClients quc))
          )
  localPrekeys <- traverse claimLocal locals
  pure (localPrekeys, remotes)
  where
    claimLocal ::
      Local UserClients ->
      Sem r (Qualified UserClientPrekeyMap)
    claimLocal luc =
      tUntagged . qualifyAs luc
        <$> claimLocalMultiPrekeyBundles protectee (tUnqualified luc)

claimMultiPrekeyBundlesV3 ::
  forall r m.
  ( Member (Concurrency 'Unsafe) r,
    Member ClientStore r,
    Member GalleyAPIAccess r,
    Member TinyLog r,
    HasBrigFederationAccess m r,
    Member (Input (Local ())) r,
    Member AuthenticationSubsystem r,
    Member DeleteQueue r,
    Member (Error FederationError) r
  ) =>
  LegalholdProtectee ->
  QualifiedUserClients ->
  Sem r QualifiedUserClientPrekeyMap
claimMultiPrekeyBundlesV3 protectee quc = do
  (localPrekeys, remotes) <- claimMultiPrekeyBundlesInternal protectee quc
  Log.info $ msg @Text "Brig-federation: claiming remote multi-user prekey bundle"
  remotePrekeys :: [Remote UserClientPrekeyMap] <- runFederatedConcurrently remotes $ \rucs -> fedClient @'Brig @"claim-multi-prekey-bundle" (mconcat $ tUnqualified rucs)
  pure . qualifiedUserClientPrekeyMapFromList $ localPrekeys <> (fmap tUntagged remotePrekeys)

-- Similar to claimMultiPrekeyBundles except for the following changes
-- 1) A new return type that contains both the client map and a list of
--    users that prekeys couldn't be fetched for.
-- 2) A semantic change on federation errors when gathering remote clients.
--    Remote federation errors at this step no-longer cause the entire call
--    to fail, allowing partial results to be returned.
claimMultiPrekeyBundles ::
  forall r m.
  ( Member (Concurrency 'Unsafe) r,
    Member ClientStore r,
    Member GalleyAPIAccess r,
    Member TinyLog r,
    HasBrigFederationAccess m r,
    Member (Input (Local ())) r,
    Member AuthenticationSubsystem r,
    Member DeleteQueue r
  ) =>
  LegalholdProtectee ->
  QualifiedUserClients ->
  Sem r QualifiedUserClientPrekeyMapV4
claimMultiPrekeyBundles protectee quc = do
  (localPrekeys, remotes) <- claimMultiPrekeyBundlesInternal protectee quc
  Log.info $ msg @Text "Brig-federation: claiming remote multi-user prekey bundle"
  remotePrekeys <-
    fmap (fmap (bimap (first collapseRemoteUsers) tUntagged)) $
      runFederatedConcurrentlyEither remotes $ \rucs ->
        fedClient @'Brig @"claim-multi-prekey-bundle" (mconcat $ tUnqualified rucs)
  let prekeys =
        getQualifiedUserClientPrekeyMap $
          qualifiedUserClientPrekeyMapFromList $
            localPrekeys <> rights remotePrekeys
      failed = lefts remotePrekeys >>= toQualifiedUser . fst
  pure $
    QualifiedUserClientPrekeyMapV4 prekeys $
      if null failed
        then Nothing
        else pure failed
  where
    toQualifiedUser :: Remote UserClients -> [Qualified UserId]
    toQualifiedUser r = fmap (\u -> Qualified u $ tDomain r) . Map.keys . userClients . qUnqualified $ tUntagged r

    collapseRemoteUsers :: Remote [UserClients] -> Remote UserClients
    collapseRemoteUsers rucs = toRemoteUnsafe (tDomain rucs) (mconcat $ tUnqualified rucs)

claimLocalMultiPrekeyBundles ::
  forall r.
  ( Member (Concurrency 'Unsafe) r,
    Member ClientStore r,
    Member GalleyAPIAccess r,
    Member TinyLog r,
    Member DeleteQueue r,
    Member AuthenticationSubsystem r
  ) =>
  LegalholdProtectee ->
  UserClients ->
  Sem r UserClientPrekeyMap
claimLocalMultiPrekeyBundles protectee ucs = do
  GalleyAPIAccess.guardLegalHold protectee ucs
  fmap mkUserClientPrekeyMap
    . foldMap (getChunk . Map.fromList)
    . chunksOf 16
    . Map.toList
    . userClients
    $ ucs
  where
    getChunk :: Map UserId (Set ClientId) -> Sem r (Map UserId (Map ClientId (Maybe UncheckedPrekeyBundle)))
    getChunk m =
      Map.fromListWith (<>)
        <$> unsafePooledMapConcurrentlyN
          16
          (\(u, cids) -> (u,) <$> getUserKeys u cids)
          (Map.toList m)

    getUserKeys :: UserId -> Set ClientId -> Sem r (Map ClientId (Maybe UncheckedPrekeyBundle))
    getUserKeys u =
      sequenceA . Map.fromSet (getClientKeys u)

    getClientKeys :: UserId -> ClientId -> Sem r (Maybe UncheckedPrekeyBundle)
    getClientKeys u c = do
      key <- fmap prekeyData <$> ClientStore.claimPrekey u c
      when (isNothing key) $ noPrekeys u c
      pure key

-- Utilities

-- | Defensive measure when no prekey is found for a
-- requested client: Ensure that the client does indeed
-- not exist, since there must be no client without prekeys,
-- thus repairing any inconsistencies related to distributed
-- (and possibly duplicated) client data.
noPrekeys ::
  ( Member ClientStore r,
    Member TinyLog r,
    Member DeleteQueue r,
    Member AuthenticationSubsystem r
  ) =>
  UserId ->
  ClientId ->
  Sem r ()
noPrekeys uid cid = do
  mclient <- ClientStore.lookupClient uid cid
  case mclient of
    Nothing -> do
      Log.warn $
        field "user" (toByteString uid)
          ~~ field "client" (toByteString cid)
          ~~ msg (val "No prekey found. Client is missing, so doing nothing.")
    Just client -> do
      Log.warn $
        field "user" (toByteString uid)
          ~~ field "client" (toByteString cid)
          ~~ msg (val "No prekey found. Deleting client.")
      execDelete uid Nothing client
