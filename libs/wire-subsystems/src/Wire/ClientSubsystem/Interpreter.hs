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
    KeyRotationRefusal (..),
    KeyRotationCheck (..),
    checkMLSKeyRotationProof,
  )
where

import Control.Monad
import Data.Bifunctor
import Data.ByteString.Conversion
import Data.ByteString.Lazy qualified as LBS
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
import Imports hiding ((\\))
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.TinyLog (TinyLog)
import System.Logger.Message
import Wire.API.Federation.API
import Wire.API.Federation.API.Brig as FederatedBrig
import Wire.API.Federation.Error
import Wire.API.MLS.CipherSuite (SignatureSchemeTag, csSignatureScheme, signatureSchemeName)
import Wire.API.MLS.Credential (ClientIdentity, mkClientIdentity)
import Wire.API.MLS.KeyRotation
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
import Wire.ClientStore (ClientStore, DuplicateMLSPublicKey (..), MLSPublicKeyChange (..))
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
import Wire.MlsKeyPackageSubsystem (MlsKeyPackageSubsystem, deleteMlsKeyPackagesNotSignedWith)
import Wire.NotificationSubsystem
import Wire.Sem.Concurrency
import Wire.Sem.Logger qualified as Log
import Wire.Sem.Now qualified as Now
import Wire.UserSubsystem (UserSubsystem)
import Wire.UserSubsystem qualified as UserSubsystem
import Wire.Util

data ClientSubsystemConfig = ClientSubsystemConfig
  { userMaxPermClients :: Int,
    consumableNotificationsEnabled :: Bool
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
    Member MlsKeyPackageSubsystem r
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
    Member (Error ClientError) r,
    Member (Input ClientSubsystemConfig) r,
    Member (Input (Local ())) r,
    Member TinyLog r,
    Member MlsKeyPackageSubsystem r
  ) =>
  UserId ->
  ClientId ->
  Data.UpdateClient ->
  Sem r ()
updateClient uid cid req = do
  conf <- input @ClientSubsystemConfig
  client <- ClientStore.lookupClient uid cid >>= maybe (throw ClientNotFound) pure
  -- Check the whole request before writing anything, so that it is never
  -- partially applied by a refusal. The update is idempotent, so that a client
  -- can retry it after an infrastructure failure, which can interrupt the
  -- writes, or leave the outcome of the key changes unknown to the client.
  luid <- qualifyLocal uid
  rotations <-
    Map.traverseWithKey
      (checkMLSKeyRotation luid cid req.updateClientMLSPublicKeys)
      req.updateClientMLSKeyRotations
  addedKeys <- fmap catMaybes . for (Map.assocs (req.updateClientMLSPublicKeys `Map.difference` rotations)) $ \(scheme, new) ->
    ClientStore.lookupMLSPublicKey uid cid scheme >>= \case
      Nothing -> pure (Just (scheme, new))
      Just current
        -- already registered, e.g. by an earlier attempt of this update
        | LBS.toStrict current == new -> pure Nothing
        | otherwise -> throw (ClientDataError MLSPublicKeyDuplicate)
  let lk = maybeToList (unpackLastPrekey <$> req.updateClientLastKey)
      prekeys = lk ++ req.updateClientPrekeys
  unless (all checkPrekeyBundle prekeys) $ throw (ClientDataError MalformedPrekeys)
  for_ req.updateClientCapabilities $ \caps -> do
    unless (client.clientCapabilities.fromClientCapabilityList `Set.isSubsetOf` caps.fromClientCapabilityList) $
      throw ClientCapabilitiesCannotBeRemoved
    -- Set up the notification queues first: this is harmless if the update
    -- fails afterwards, and the capability is only stored below.
    let addedCapabilities = caps.fromClientCapabilityList \\ client.clientCapabilities.fromClientCapabilityList
    when (conf.consumableNotificationsEnabled && ClientSupportsConsumableNotifications `Set.member` addedCapabilities) $
      setupConsumableNotifications uid cid
  -- All key changes are applied atomically, each on the condition that the
  -- key is still the one checked above: a concurrent change makes them all
  -- fail.
  let changes =
        [MLSPublicKeyChange {scheme, expected = Just old, new} | (scheme, RotateKey old new) <- Map.assocs rotations]
          <> [MLSPublicKeyChange {scheme, expected = Nothing, new} | (scheme, new) <- addedKeys]
  applied <- ClientStore.setMLSPublicKeys uid cid changes
  unless applied $ do
    Log.info $
      logClient uid cid
        . msg (val "MLS public keys of the client changed concurrently, update refused")
    -- Without a key replaced (rotations already applied produce no change),
    -- only a key added concurrently can make it fail.
    throw . ClientDataError $
      if all (isNothing . (.expected)) changes then MLSPublicKeyDuplicate else MLSKeyRotationConflict
  for_ (Map.assocs rotations) $ \(scheme, rotation) -> do
    Log.info $
      logClient uid cid
        . field "signature_scheme" (signatureSchemeName scheme)
        . msg
          ( val $ case rotation of
              RotateKey {} -> "MLS public key of the client rotated"
              KeyAlreadyRotated {} -> "MLS public key of the client already rotated"
          )
    -- Key packages signed with a replaced key would be rejected when used.
    -- They are deleted right away, before the label, capabilities and prekeys
    -- are written, and again on a retry, as those signed with the new key are
    -- kept. If the key was replaced again in the meantime, they are left to
    -- that rotation.
    current <- ClientStore.lookupMLSPublicKey uid cid scheme
    when (fmap LBS.toStrict current == Just (rotationKey rotation)) $
      for_ (filter ((== scheme) . csSignatureScheme) [minBound ..]) $ \suite ->
        deleteMlsKeyPackagesNotSignedWith uid cid suite (rotationKey rotation)
  for_ req.updateClientCapabilities $ ClientStore.updateCapabilities uid cid . Just
  for_ req.updateClientLabel $ ClientStore.updateLabel uid cid . Just
  ClientStore.updatePrekeys uid cid prekeys

logClient :: UserId -> ClientId -> Msg -> Msg
logClient uid cid =
  field "user" (idToText uid)
    . field "client" (clientToText cid)

-- | Why a proof of possession for a key rotation was refused. The client only
-- gets a generic error; the reason is logged.
data KeyRotationRefusal
  = -- | no key given in mls_public_keys for the signature scheme of the proof
    KeyRotationMissingKey
  | KeyRotationInvalid MLSKeyRotationError
  | -- | the key package is for another signature scheme
    KeyRotationSchemeMismatch
  | -- | the key package is signed with another key than the one given
    KeyRotationKeyMismatch
  | KeyRotationNoRegisteredKey
  deriving stock (Eq, Show)

-- | What a valid proof of possession of the registered and the new key
-- allows.
data KeyRotationCheck
  = -- | replace the registered (first) key with the new (second) one
    RotateKey ByteString ByteString
  | -- | the new key is already registered: an earlier attempt of the update
    -- applied the rotation
    KeyAlreadyRotated ByteString
  deriving stock (Eq, Show)

rotationKey :: KeyRotationCheck -> ByteString
rotationKey = \case
  RotateKey _ new -> new
  KeyAlreadyRotated new -> new

-- | Check a proof of possession allowing the key given in mls_public_keys
-- for a signature scheme to replace the registered key.
--
-- When the new key is already registered, the proof of possession of the old
-- key cannot be checked anymore, and is not needed: nothing changes.
checkMLSKeyRotationProof ::
  ClientIdentity ->
  MLSPublicKeys ->
  SignatureSchemeTag ->
  -- | registered key
  Maybe ByteString ->
  MLSKeyRotation ->
  Either KeyRotationRefusal KeyRotationCheck
checkMLSKeyRotationProof identity keys scheme registered rotation = do
  new <- maybe (Left KeyRotationMissingKey) Right (Map.lookup scheme keys)
  (cs, kpKey) <- first KeyRotationInvalid $ validateKeyRotationKeyPackage identity rotation.keyPackage
  unless (csSignatureScheme cs == scheme) $ Left KeyRotationSchemeMismatch
  unless (kpKey == new) $ Left KeyRotationKeyMismatch
  case registered of
    Nothing -> Left KeyRotationNoRegisteredKey
    Just old
      | old == new -> pure (KeyAlreadyRotated new)
      | otherwise -> do
          first KeyRotationInvalid $ verifyKeyRotationSignature cs identity old new rotation.signature
          pure (RotateKey old new)

-- | A short description of a refusal: the details of an invalid key package
-- come from the request, and are not logged.
refusalReason :: KeyRotationRefusal -> Text
refusalReason = \case
  KeyRotationMissingKey -> "no new key in mls_public_keys"
  KeyRotationInvalid (KeyRotationInvalidKeyPackage _) -> "invalid key package"
  KeyRotationInvalid KeyRotationNotX509 -> "not an x509 credential"
  -- not reached: a rotation to the registered key is already applied
  KeyRotationInvalid KeyRotationSameKey -> "new key is the registered key"
  KeyRotationInvalid KeyRotationInvalidSignature -> "invalid signature"
  KeyRotationSchemeMismatch -> "key package for another signature scheme"
  KeyRotationKeyMismatch -> "key package signed with another key"
  KeyRotationNoRegisteredKey -> "no registered key"

-- | Check the proof of possession (see "Wire.API.MLS.KeyRotation") allowing
-- the key given for a signature scheme to replace the registered one, and
-- return the registered and the new key.
checkMLSKeyRotation ::
  ( Member ClientStore r,
    Member (Error ClientError) r,
    Member TinyLog r
  ) =>
  Local UserId ->
  ClientId ->
  MLSPublicKeys ->
  SignatureSchemeTag ->
  MLSKeyRotation ->
  Sem r KeyRotationCheck
checkMLSKeyRotation luid cid keys scheme rotation = do
  let identity = mkClientIdentity (tUntagged luid) cid
  registered <- ClientStore.lookupMLSPublicKey (tUnqualified luid) cid scheme
  either refuse pure $
    checkMLSKeyRotationProof identity keys scheme (LBS.toStrict <$> registered) rotation
  where
    refuse reason = do
      Log.info $
        logClient (tUnqualified luid) cid
          . field "signature_scheme" (signatureSchemeName scheme)
          . field "reason" (refusalReason reason)
          . msg (val "MLS key rotation refused")
      throw (ClientDataError MLSKeyRotationInvalid)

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
