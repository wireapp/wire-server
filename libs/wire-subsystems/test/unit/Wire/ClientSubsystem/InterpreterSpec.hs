{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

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

module Wire.ClientSubsystem.InterpreterSpec (spec) where

import Crypto.Error (throwCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.Aeson qualified as A
import Data.Bifunctor (first)
import Data.ByteArray (convert)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Default
import Data.Id
import Data.Json.Util (toUTCTimeMillis)
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.State
import System.Logger.Message (Msg)
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck qualified as QC
import Test.QuickCheck.Property
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error (FederationError)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential
import Wire.API.MLS.KeyPackage (KeyPackageData (..))
import Wire.API.MLS.KeyRotation
import Wire.API.MLS.Serialisation
import Wire.API.MLS.Validation.Error (ValidationError (IdentityMismatch))
import Wire.API.Push.V2 qualified as V2
import Wire.API.Team.LegalHold (LegalholdProtectee (..))
import Wire.API.Team.LegalHold.Internal
import Wire.API.User.Client
import Wire.API.User.Client.Prekey
import Wire.API.UserEvent
import Wire.Arbitrary
import Wire.ClientStore hiding (claimPrekey)
import Wire.ClientSubsystem
import Wire.ClientSubsystem.Error
import Wire.ClientSubsystem.Interpreter
import Wire.ClientSubsystem.MLSKeyRotationFixtures
import Wire.DeleteQueue
import Wire.DeleteQueue.InMemory
import Wire.EmailSubsystem
import Wire.Events
import Wire.FederationAPIAccess
import Wire.FederationAPIAccess.Interpreter
import Wire.GalleyAPIAccess hiding (newClient)
import Wire.InternalEvent
import Wire.MlsKeyPackageSubsystem
import Wire.MockInterpreters
import Wire.NotificationSubsystem
import Wire.Sem.Concurrency
import Wire.Sem.Concurrency.Sequential
import Wire.Sem.Logger
import Wire.Sem.Now (Now)
import Wire.StoredUser
import Wire.Util

data ClientSubsystemTestResult a = ClientSubsystemTestResult
  { authState :: MockAuthenticationState,
    result :: Either ClientError a,
    deletions :: [InternalNotification],
    events :: [MiniEvent],
    pushes :: [Push],
    keyPackageDeletions :: [(UserId, ClientId, CipherSuiteTag, ByteString)]
  }

type ClientSubsystemTestEffects = ClientStore ': ClientStoreDeps

type ClientStoreDeps =
  [ State ClientStoreState,
    MlsKeyPackageSubsystem,
    Now,
    NotificationSubsystem,
    GalleyAPIAccess,
    Events,
    EmailSubsystem,
    DeleteQueue,
    Input ClientSubsystemConfig,
    Input (Local ()),
    FederationAPIAccess FederatorClient,
    Logger (Msg -> Msg),
    Concurrency 'Unsafe,
    Error ClientError,
    Error FederationError,
    State [Push],
    State [MiniEvent],
    State [InternalNotification],
    State MockAuthenticationState,
    State [(UserId, ClientId, CipherSuiteTag, ByteString)]
  ]

runClientSubsystemTest ::
  forall a.
  [StoredUser] ->
  Sem (ClientSubsystem ': ClientSubsystemTestEffects) a ->
  ClientSubsystemTestResult a
runClientSubsystemTest = runClientSubsystemTestWith runInMemoryClientStoreInterpreterWithState

runClientSubsystemTestWith ::
  forall a.
  InterpreterFor ClientStore ClientStoreDeps ->
  [StoredUser] ->
  Sem (ClientSubsystem ': ClientSubsystemTestEffects) a ->
  ClientSubsystemTestResult a
runClientSubsystemTestWith runClientStore users action =
  let interpreted :: Sem ClientSubsystemTestEffects a
      interpreted =
        runClientSubsystem
          mockAuthenticationSubsystemInterpreter
          (runInMemoryUserSubsytemInterpreter users mempty)
          action
      (keyPackageDeletions, (authState, (deletions, (events, (pushes, result))))) =
        run
          . runState []
          . runState emptyMockAuthenticationState
          . runState @[InternalNotification] []
          . runState @[MiniEvent] []
          . runState @[Push] []
          . runError
          . runError
          . sequentiallyPerformConcurrency
          . noopLogger
          . noFederationAPIAccess @_ @FederatorClient
          . runInputConst (toLocalUnsafe testDomain ())
          . runInputConst (ClientSubsystemConfig 7 False)
          . inMemoryDeleteQueueInterpreter
          . noopEmailSubsystemInterpreter
          . miniEventInterpreter
          . miniGalleyAPIAccess mempty def
          . inMemoryNotificationSubsystemInterpreter
          . interpretNowConst defaultTime
          . recordKeyPackageDeletions
          . evalState emptyClientStoreState
          . runClientStore
          $ interpreted
   in ClientSubsystemTestResult {authState, result = fromRight (error "unexpected federation error") result, deletions, events, pushes, keyPackageDeletions}
  where
    recordKeyPackageDeletions :: (Member (State [(UserId, ClientId, CipherSuiteTag, ByteString)]) r) => InterpreterFor MlsKeyPackageSubsystem r
    recordKeyPackageDeletions = interpret \case
      DeleteMlsKeyPackagesNotSignedWith uid cid suite key -> modify (<> [(uid, cid, suite, key)])
      _ -> error "unexpected MlsKeyPackageSubsystem operation"

expectRight ::
  (Show e, Show a) =>
  Either e a ->
  (a -> Property) ->
  Property
expectRight result' assertRight =
  counterexample ("unexpected result: " <> show result') $
    case result' of
      Left resultErr -> counterexample ("unexpected error: " <> show resultErr) False
      Right value -> assertRight value

assertSingle ::
  (Show a) =>
  String ->
  [a] ->
  (a -> Property) ->
  Property
assertSingle what xs assertItem = case xs of
  [] -> counterexample ("expected one " <> what <> ", but got none") False
  [x] -> assertItem x
  _ : _ -> counterexample ("expected one " <> what <> ", but got many: " <> show xs) False

assertClientEvent :: UserId -> Maybe ConnId -> Event -> MiniEvent -> Property
assertClientEvent uid mConn expected miniEvent =
  conjoin
    [ miniEvent.userId === uid,
      miniEvent.mConnId === mConn,
      miniEvent.event === expected
    ]

assertClientPush :: UserId -> Maybe ConnId -> EventType -> Push -> Property
assertClientPush uid mConn expected push =
  case A.fromJSON @Event (A.Object push.json) of
    A.Success actual ->
      conjoin
        [ push.origin === Just uid,
          push.conn === mConn,
          push.transient === False,
          push.route === V2.RouteAny,
          push.nativePriority === Nothing,
          push.recipients === [Recipient uid V2.RecipientClientsAll],
          push.apsData === Nothing,
          push.isCellsEvent === False,
          eventType actual === expected
        ]
    _ -> counterexample ("Failed to decode push: " <> show push) False

spec :: Spec
spec = describe "ClientSubsystem.Interpreter" do
  mlsKeyRotationSpec
  prop "adds and looks up a client" $ \user (FakeLastPrekey lpk) ->
    let luid = toLocalUnsafe testDomain user.id
        new = newClient PermanentClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        expectedClient =
          Client
            { clientId,
              clientType = PermanentClientType,
              clientTime = toUTCTimeMillis defaultTime,
              clientClass = Nothing,
              clientLabel = Nothing,
              clientCookie = Nothing,
              clientModel = Nothing,
              clientCapabilities = mempty,
              clientMLSPublicKeys = mempty,
              clientLastActive = Nothing
            }
        testResult =
          runClientSubsystemTest [user] do
            added <- addClient luid Nothing new
            stored <- lookupLocalClients user.id
            pure (added, stored)
        auth = testResult.authState
     in expectRight testResult.result $ \value ->
          conjoin
            [ value === (expectedClient, [expectedClient]),
              auth.verificationCodeCalls === 1,
              auth.reAuthCalls === 0,
              auth.revokeCookiesCalls === 0,
              testResult.deletions === [],
              testResult.events === [],
              assertSingle "push" testResult.pushes (assertClientPush user.id Nothing EventTypeClientAdded)
            ]

  prop "removes client" $ \user conn (FakeLastPrekey lpk) ->
    let uid = user.id
        luid = toLocalUnsafe testDomain user.id
        new = newClient PermanentClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        expectedClient =
          Client
            { clientId,
              clientType = PermanentClientType,
              clientTime = toUTCTimeMillis defaultTime,
              clientClass = Nothing,
              clientLabel = Nothing,
              clientCookie = Nothing,
              clientModel = Nothing,
              clientCapabilities = mempty,
              clientMLSPublicKeys = mempty,
              clientLastActive = Nothing
            }
        testResult =
          runClientSubsystemTest [user] do
            added <- addClient luid Nothing new
            removeClient uid conn clientId Nothing
            stored <- lookupLocalClients user.id
            pure (added, stored)
        auth = testResult.authState
     in expectRight testResult.result $ \(added, clients) ->
          conjoin
            [ added === expectedClient,
              clients === [],
              auth.verificationCodeCalls === 1,
              auth.reAuthCalls === 1,
              auth.revokeCookiesCalls === 0,
              testResult.deletions === [DeleteClient clientId uid (Just conn)],
              testResult.events === [],
              assertSingle "push" testResult.pushes (assertClientPush uid Nothing EventTypeClientAdded)
            ]

  prop "legal hold client cannot be removed" $ \user conn (FakeLastPrekey lpk) ->
    let uid = user.id
        luid = toLocalUnsafe testDomain user.id
        new = newClient LegalHoldClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        testResult =
          runClientSubsystemTest [user] do
            void $ addClient luid Nothing new
            removeClient uid conn clientId Nothing
     in counterexample ("unexpected result: " <> show testResult.result) $
          case testResult.result of
            Left ClientLegalHoldCannotBeRemoved ->
              conjoin
                [ testResult.authState.verificationCodeCalls === 1,
                  testResult.authState.reAuthCalls === 0,
                  testResult.authState.revokeCookiesCalls === 0,
                  testResult.deletions === [],
                  assertSingle "event" testResult.events (assertClientEvent uid Nothing (UserEvent (UserLegalHoldEnabled uid))),
                  assertSingle "push" testResult.pushes (assertClientPush uid Nothing EventTypeClientAdded)
                ]
            Left clientErr ->
              counterexample ("unexpected ClientError: " <> show clientErr) False
            Right _ ->
              counterexample "legal hold client removal was expected to fail, but it succeeded" False

  prop "adds and removes legal hold client" $ \user (FakeLastPrekey lpk) ->
    let uid = user.id
        luid = toLocalUnsafe testDomain user.id
        new = newClient LegalHoldClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        expectedClient =
          Client
            { clientId,
              clientType = LegalHoldClientType,
              clientTime = toUTCTimeMillis defaultTime,
              clientClass = Just LegalHoldClient,
              clientLabel = Nothing,
              clientCookie = Nothing,
              clientModel = Nothing,
              clientCapabilities = ClientCapabilityList (Set.singleton ClientSupportsLegalholdImplicitConsent),
              clientMLSPublicKeys = mempty,
              clientLastActive = Nothing
            }
        testResult =
          runClientSubsystemTest [user] do
            added <- addClient luid Nothing new
            removeLegalHoldClient uid
            stored <- lookupLocalClients user.id
            pure (added, stored)
        auth = testResult.authState
     in expectRight testResult.result $ \(added, clients) ->
          conjoin
            [ added === expectedClient,
              clients === [],
              auth.verificationCodeCalls === 1,
              auth.reAuthCalls === 0,
              auth.revokeCookiesCalls === 0,
              testResult.deletions === [DeleteClient clientId uid Nothing],
              testResult.events
                === [ MkMiniEvent uid Nothing (UserEvent (UserLegalHoldDisabled uid)),
                      MkMiniEvent uid Nothing (UserEvent (UserLegalHoldEnabled uid))
                    ],
              assertSingle "push" testResult.pushes (assertClientPush uid Nothing EventTypeClientAdded)
            ]

  prop "requests a legal hold client" $ \user (FakeLastPrekey lpk) ->
    let uid = user.id
        req = LegalHoldClientRequest uid lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        expectedEvent =
          UserEvent
            ( LegalHoldClientRequested
                (LegalHoldClientRequestedData uid lpk clientId)
            )
        testResult =
          runClientSubsystemTest [user] do
            publishLegalHoldClientRequested uid req
     in expectRight testResult.result $ \() ->
          conjoin
            [ testResult.deletions === [],
              assertSingle "event" testResult.events (assertClientEvent uid Nothing expectedEvent),
              testResult.pushes === []
            ]

  prop "update client" $ \user (FakeUpdateClient update) (FakeLastPrekey lpk) ->
    let uid = user.id
        luid = toLocalUnsafe testDomain uid
        new = newClient PermanentClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        expectedClient =
          Client
            { clientId,
              clientType = PermanentClientType,
              clientTime = toUTCTimeMillis defaultTime,
              clientClass = Nothing,
              clientLabel = update.updateClientLabel,
              clientCookie = Nothing,
              clientModel = Nothing,
              clientCapabilities = fromMaybe mempty update.updateClientCapabilities,
              clientMLSPublicKeys = update.updateClientMLSPublicKeys,
              clientLastActive = Nothing
            }
        testResult =
          runClientSubsystemTest [user] do
            void $ addClient luid Nothing new
            updateClient uid clientId update
            stored <- lookupLocalClients user.id
            pure (head stored)
        auth = testResult.authState
     in expectRight testResult.result $ \value ->
          conjoin
            [ value === expectedClient,
              auth.verificationCodeCalls === 1,
              auth.reAuthCalls === 0,
              auth.revokeCookiesCalls === 0,
              testResult.deletions === [],
              testResult.events === [],
              assertSingle "push" testResult.pushes (assertClientPush uid Nothing EventTypeClientAdded)
            ]

  prop "claim prekey" $ \user (FakeLastPrekey lpk) ->
    let uid = user.id
        domain = testDomain
        luid = toLocalUnsafe domain uid
        new = newClient PermanentClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        testResult =
          runClientSubsystemTest [user] do
            void $ addClient luid Nothing new
            claimPrekey (ProtectedUser uid) uid domain clientId
     in expectRight testResult.result $ \case
          Nothing -> counterexample "expected a client prekey, but got nothing" False
          Just pk -> pk.prekeyClient === clientId

  prop "claim local prekey" $ \user (FakeLastPrekey lpk) ->
    let uid = user.id
        domain = testDomain
        luid = toLocalUnsafe domain uid
        new = newClient PermanentClientType lpk
        clientId = clientIdFromPrekey (unpackLastPrekey lpk)
        testResult =
          runClientSubsystemTest [user] do
            void $ addClient luid Nothing new
            claimLocalPrekey (ProtectedUser uid) uid clientId
     in expectRight testResult.result $ \case
          Nothing -> counterexample "expected a client prekey, but got nothing" False
          Just pk -> pk.prekeyClient === clientId

  prop "claim prekey bundle" $ \user (FakeLastPrekey lpk1) (FakeLastPrekey lpk2) ->
    (lpk1 /= lpk2)
      ==> let uid = user.id
              domain = testDomain
              luid = toLocalUnsafe domain uid
              new1 = newClient PermanentClientType lpk1
              new2 = newClient PermanentClientType lpk2
              clientId1 = clientIdFromPrekey (unpackLastPrekey lpk1)
              clientId2 = clientIdFromPrekey (unpackLastPrekey lpk2)
              expectedClientIds = Set.fromList [clientId1, clientId2]
              testResult =
                runClientSubsystemTest [user] do
                  void $ addClient luid Nothing new1
                  void $ addClient luid Nothing new2
                  claimPrekeyBundle (ProtectedUser uid) domain uid
           in expectRight testResult.result $ \bundle ->
                (bundle.prekeyUser === uid)
                  .&&. (Set.fromList (fmap (.prekeyClient) bundle.prekeyClients) === expectedClientIds)

  prop "claim local prekey bundle" $ \user (FakeLastPrekey lpk1) (FakeLastPrekey lpk2) ->
    (lpk1 /= lpk2)
      ==> let uid = user.id
              domain = testDomain
              luid = toLocalUnsafe domain uid
              new1 = newClient PermanentClientType lpk1
              new2 = newClient PermanentClientType lpk2
              clientId1 = clientIdFromPrekey (unpackLastPrekey lpk1)
              clientId2 = clientIdFromPrekey (unpackLastPrekey lpk2)
              expectedClientIds = Set.fromList [clientId1, clientId2]
              testResult =
                runClientSubsystemTest [user] do
                  void $ addClient luid Nothing new1
                  void $ addClient luid Nothing new2
                  claimLocalPrekeyBundle (ProtectedUser uid) uid
           in expectRight testResult.result $ \bundle ->
                (bundle.prekeyUser === uid)
                  .&&. (Set.fromList (fmap (.prekeyClient) bundle.prekeyClients) === expectedClientIds)

  prop "claim multi prekey bundles v3" $ \protectee testData ->
    (unique testData)
      ==> let domain = testDomain
              testResult =
                runClientSubsystemTest (fmap fst testData) do
                  for_ testData $ \(user, (FakeLastPrekey lpk)) -> do
                    let uid = user.id
                        luid = toLocalUnsafe domain uid
                        new = newClient PermanentClientType lpk
                    addClient luid Nothing new
                  let qUserClients = QualifiedUserClients $ Map.fromList [(domain, Map.fromList (fmap toUserClients testData))]
                  claimMultiPrekeyBundlesV3 (ProtectedUser protectee) qUserClients
           in expectRight testResult.result $ \m ->
                let qClientMap = m.getQualifiedUserClientPrekeyMap.qualifiedUserClientMap
                    userMap = fromMaybe mempty $ Map.lookup domain qClientMap
                 in Map.size qClientMap === 1 .&&. Map.size userMap === length testData

  prop "claim multi prekey bundles" $ \protectee testData ->
    (unique testData)
      ==> let domain = testDomain
              testResult =
                runClientSubsystemTest (fmap fst testData) do
                  for_ testData $ \(user, (FakeLastPrekey lpk)) -> do
                    let uid = user.id
                        luid = toLocalUnsafe domain uid
                        new = newClient PermanentClientType lpk
                    addClient luid Nothing new
                  let qUserClients = QualifiedUserClients $ Map.fromList [(domain, Map.fromList (fmap toUserClients testData))]
                  claimMultiPrekeyBundles (ProtectedUser protectee) qUserClients
           in expectRight testResult.result $ \m ->
                let qClientMap = m.qualifiedUserClientPrekeys.qualifiedUserClientMap
                    userMap = fromMaybe mempty $ Map.lookup domain qClientMap
                 in Map.size qClientMap === 1 .&&. Map.size userMap === length testData

  prop "claim local multi prekey bundles" $ \protectee testData ->
    (unique testData)
      ==> let domain = testDomain
              testResult =
                runClientSubsystemTest (fmap fst testData) do
                  for_ testData $ \(user, (FakeLastPrekey lpk)) -> do
                    let uid = user.id
                        luid = toLocalUnsafe domain uid
                        new = newClient PermanentClientType lpk
                    addClient luid Nothing new
                  let userClients = UserClients $ Map.fromList (fmap toUserClients testData)
                  claimLocalMultiPrekeyBundles (ProtectedUser protectee) userClients
           in expectRight testResult.result $ \m ->
                let clientMap = m.getUserClientPrekeyMap.userClientMap
                 in Map.size clientMap === length testData
  where
    toUserClients (user, FakeLastPrekey lpk) = (user.id, Set.fromList [clientIdFromPrekey (unpackLastPrekey lpk)])

    unique testData =
      length testData == length (Set.fromList (fmap ((.id) . fst) testData))
        && length testData == length (Set.fromList ((fmap snd) testData))

mlsKeyRotationSpec :: Spec
mlsKeyRotationSpec = describe "MLS key rotation" do
  it "replaces the key and applies the rest of the update" do
    sig <- proofSignature oldSecret x509Key
    result <- runRotation registered (rotationUpdate (Map.singleton Ed25519 x509Key) (proof x509KeyPackage sig))
    result.response `shouldBe` Right ()
    result.client.clientMLSPublicKeys `shouldBe` Map.singleton Ed25519 x509Key
    result.client.clientLabel `shouldBe` Just "rotated"
    result.prekeys `shouldContain` [PrekeyId 1]
    result.deletedKeyPackages `shouldBe` [(rotatedUser, rotatedClient, MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519, x509Key)]

  it "completes a retried rotation which was already applied" do
    -- the signature cannot be checked anymore, as the old key is gone
    sig <- proofSignature otherSecret x509Key
    let initial = Map.singleton Ed25519 x509Key
    result <- runRotation initial (rotationUpdate initial (proof x509KeyPackage sig))
    result.response `shouldBe` Right ()
    result.client.clientMLSPublicKeys `shouldBe` initial
    result.client.clientLabel `shouldBe` Just "rotated"
    result.prekeys `shouldContain` [PrekeyId 1]
    result.deletedKeyPackages `shouldBe` [(rotatedUser, rotatedClient, MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519, x509Key)]

  it "refuses a changed key for another scheme with a retried rotation" do
    sig <- proofSignature otherSecret x509Key
    let initial = Map.fromList [(Ed25519, x509Key), (Ecdsa_secp256r1_sha256, "p256 key")]
        keys = Map.fromList [(Ed25519, x509Key), (Ecdsa_secp256r1_sha256, "other p256 key")]
    result <- runRotation initial (rotationUpdate keys (proof x509KeyPackage sig))
    result.response `shouldBe` Left (show (ClientDataError MLSPublicKeyDuplicate))
    assertUnchanged initial result

  it "refuses a retried rotation with an invalid key package" do
    sig <- proofSignature oldSecret basicKey
    let initial = Map.singleton Ed25519 basicKey
    result <- runRotation initial (rotationUpdate initial (proof basicKeyPackage sig))
    result.response `shouldBe` Left (show (ClientDataError MLSKeyRotationInvalid))
    assertUnchanged initial result

  it "accepts again a key which is already registered" do
    let initial = Map.insert Ecdsa_secp256r1_sha256 "p256 key" registered
    result <- runRotation initial (rotationUpdate (Map.singleton Ecdsa_secp256r1_sha256 "p256 key") mempty)
    result.response `shouldBe` Right ()
    result.client.clientMLSPublicKeys `shouldBe` initial
    result.client.clientLabel `shouldBe` Just "rotated"

  it "replaces the key and adds a key for another scheme" do
    sig <- proofSignature oldSecret x509Key
    let keys = Map.fromList [(Ed25519, x509Key), (Ecdsa_secp256r1_sha256, "p256 key")]
    result <- runRotation registered (rotationUpdate keys (proof x509KeyPackage sig))
    result.response `shouldBe` Right ()
    result.client.clientMLSPublicKeys `shouldBe` keys

  describe "refuses a rotation, leaving the client unchanged" do
    let refused initial update = do
          result <- runRotation initial update
          result.response `shouldBe` Left (show (ClientDataError MLSKeyRotationInvalid))
          assertUnchanged initial result
          result.deletedKeyPackages `shouldBe` []

    it "without the new key in mls_public_keys" do
      sig <- proofSignature oldSecret x509Key
      refused registered (rotationUpdate mempty (proof x509KeyPackage sig))
    it "when the key package has another key" do
      sig <- proofSignature oldSecret otherClientKey
      refused registered (rotationUpdate (Map.singleton Ed25519 otherClientKey) (proof x509KeyPackage sig))
    it "when the key package is for another scheme" do
      -- the same key is registered for both schemes, so that only the scheme
      -- of the key package is wrong
      sig <- proofSignature oldSecret x509Key
      let initial = Map.insert Ecdsa_secp256r1_sha256 (publicKey oldSecret) registered
          update = rotationUpdate (Map.singleton Ecdsa_secp256r1_sha256 x509Key) mempty
      refused initial update {updateClientMLSKeyRotations = Map.singleton Ecdsa_secp256r1_sha256 (MLSKeyRotation (keyPackage x509KeyPackage) sig)}
    it "when no key is registered" do
      sig <- proofSignature oldSecret x509Key
      refused mempty (rotationUpdate (Map.singleton Ed25519 x509Key) (proof x509KeyPackage sig))
    it "when the signature is not by the registered key" do
      sig <- proofSignature otherSecret x509Key
      refused registered (rotationUpdate (Map.singleton Ed25519 x509Key) (proof x509KeyPackage sig))
    it "for a basic credential" do
      sig <- proofSignature oldSecret basicKey
      refused registered (rotationUpdate (Map.singleton Ed25519 basicKey) (proof basicKeyPackage sig))
    it "for a key package of another client" do
      sig <- proofSignature oldSecret otherClientKey
      refused registered (rotationUpdate (Map.singleton Ed25519 otherClientKey) (proof otherClientKeyPackage sig))

  it "applies nothing when another key of the update is a duplicate" do
    sig <- proofSignature oldSecret x509Key
    let initial = Map.insert Ecdsa_secp256r1_sha256 "p256 key" registered
        keys = Map.fromList [(Ed25519, x509Key), (Ecdsa_secp256r1_sha256, "other p256 key")]
    result <- runRotation initial (rotationUpdate keys (proof x509KeyPackage sig))
    result.response `shouldBe` Left (show (ClientDataError MLSPublicKeyDuplicate))
    assertUnchanged initial result

  it "applies nothing when the registered key changed concurrently" do
    -- the proof is checked against a stale key, which is no longer registered
    let stale = publicKey otherSecret
        staleStore :: InterpreterFor ClientStore ClientStoreDeps
        staleStore = interpret \case
          LookupMLSPublicKey {} -> pure (Just (LBS.fromStrict stale))
          e -> handleClientStore e
    sig <- proofSignatureFromKey otherSecret stale x509Key
    result <- runRotationWith staleStore registered (rotationUpdate (Map.singleton Ed25519 x509Key) (proof x509KeyPackage sig))
    result.response `shouldBe` Left (show (ClientDataError MLSKeyRotationConflict))
    assertUnchanged registered result
  it "applies nothing when an added key was registered concurrently" do
    -- the key added for P256 is not seen by the duplicate check, but is
    -- registered when the keys are set
    let initial = Map.insert Ecdsa_secp256r1_sha256 "p256 key" registered
        hiddenStore :: InterpreterFor ClientStore ClientStoreDeps
        hiddenStore = interpret \case
          LookupMLSPublicKey _ _ Ecdsa_secp256r1_sha256 -> pure Nothing
          e -> handleClientStore e
        keys = Map.fromList [(Ed25519, x509Key), (Ecdsa_secp256r1_sha256, "other p256 key")]
    sig <- proofSignature oldSecret x509Key
    result <- runRotationWith hiddenStore initial (rotationUpdate keys (proof x509KeyPackage sig))
    result.response `shouldBe` Left (show (ClientDataError MLSKeyRotationConflict))
    assertUnchanged initial result
    result.deletedKeyPackages `shouldBe` []

  describe "gives the reason of a refusal" do
    let check keys registered' rotation = checkMLSKeyRotationProof identity keys Ed25519 registered' rotation
        oldKey = publicKey oldSecret
    it "missing key" do
      sig <- proofSignature oldSecret x509Key
      check mempty (Just oldKey) (MLSKeyRotation (keyPackage x509KeyPackage) sig) `shouldBe` Left KeyRotationMissingKey
    it "key mismatch" do
      sig <- proofSignature oldSecret otherClientKey
      check (Map.singleton Ed25519 otherClientKey) (Just oldKey) (MLSKeyRotation (keyPackage x509KeyPackage) sig)
        `shouldBe` Left KeyRotationKeyMismatch
    it "scheme mismatch" do
      sig <- proofSignature oldSecret x509Key
      checkMLSKeyRotationProof identity (Map.singleton Ecdsa_secp256r1_sha256 x509Key) Ecdsa_secp256r1_sha256 (Just oldKey) (MLSKeyRotation (keyPackage x509KeyPackage) sig)
        `shouldBe` Left KeyRotationSchemeMismatch
    it "no registered key" do
      sig <- proofSignature oldSecret x509Key
      check (Map.singleton Ed25519 x509Key) Nothing (MLSKeyRotation (keyPackage x509KeyPackage) sig)
        `shouldBe` Left KeyRotationNoRegisteredKey
    it "invalid signature" do
      sig <- proofSignature otherSecret x509Key
      check (Map.singleton Ed25519 x509Key) (Just oldKey) (MLSKeyRotation (keyPackage x509KeyPackage) sig)
        `shouldBe` Left (KeyRotationInvalid KeyRotationInvalidSignature)
    it "basic credential" do
      sig <- proofSignature oldSecret basicKey
      check (Map.singleton Ed25519 basicKey) (Just oldKey) (MLSKeyRotation (keyPackage basicKeyPackage) sig)
        `shouldBe` Left (KeyRotationInvalid KeyRotationNotX509)
    it "key package of another client" do
      sig <- proofSignature oldSecret otherClientKey
      check (Map.singleton Ed25519 otherClientKey) (Just oldKey) (MLSKeyRotation (keyPackage otherClientKeyPackage) sig)
        `shouldBe` Left (KeyRotationInvalid (KeyRotationInvalidKeyPackage IdentityMismatch))
    it "valid proof" do
      sig <- proofSignature oldSecret x509Key
      check (Map.singleton Ed25519 x509Key) (Just oldKey) (MLSKeyRotation (keyPackage x509KeyPackage) sig)
        `shouldBe` Right (RotateKey oldKey x509Key)
    it "already rotated" do
      sig <- proofSignature otherSecret x509Key
      check (Map.singleton Ed25519 x509Key) (Just x509Key) (MLSKeyRotation (keyPackage x509KeyPackage) sig)
        `shouldBe` Right (KeyAlreadyRotated x509Key)

  describe "tells whether a key package is signed with a key" do
    it "signed with it" $ signedWith x509Key (KeyPackageData x509KeyPackage) `shouldBe` True
    it "signed with another key" $ signedWith x509Key (KeyPackageData basicKeyPackage) `shouldBe` False
    it "invalid" $ signedWith x509Key (KeyPackageData "not a key package") `shouldBe` False

  describe "tells whether a key change with an unknown outcome was applied" do
    let rotation = MLSPublicKeyChange {scheme = Ed25519, expected = Just "old", new = "new"}
        addition = MLSPublicKeyChange {scheme = Ecdsa_secp256r1_sha256, expected = Nothing, new = "added"}
    it "applied" $ (changeApplied rotation (Just "new"), changeApplied addition (Just "added")) `shouldBe` (True, True)
    it "not applied" $ (changeApplied rotation (Just "old"), changeApplied addition Nothing) `shouldBe` (False, False)
    it "changed by someone else" $ changeApplied rotation (Just "other") `shouldBe` False
  where
    rotatedClient = clientIdFromPrekey (unpackLastPrekey rotatedClientLastPrekey)
    identity = mkClientIdentity (Qualified rotatedUser testDomain) rotatedClient
    oldSecret = secret 1
    otherSecret = secret 2
    registered = Map.singleton Ed25519 (publicKey oldSecret)

    secret :: Word8 -> Ed25519.SecretKey
    secret = throwCryptoError . Ed25519.secretKey . BS.replicate 32
    publicKey :: Ed25519.SecretKey -> ByteString
    publicKey = convert . Ed25519.toPublic

    -- signature with the given key over the rotation from the registered key
    proofSignature sk = proofSignatureFromKey sk (publicKey oldSecret)
    proofSignatureFromKey sk old new =
      signWithLabel @'Ed25519
        keyRotationLabel
        (sk, Ed25519.toPublic sk)
        (mkRawMLS MLSKeyRotationTBS {clientIdentity = identity, oldKey = old, newKey = new})

    keyPackage = fromRight (error "invalid key package fixture") . decodeMLS'
    proof kp sig = Map.singleton Ed25519 MLSKeyRotation {keyPackage = keyPackage kp, signature = sig}

    rotationUpdate keys rotations =
      defUpdateClient
        { updateClientMLSPublicKeys = keys,
          updateClientMLSKeyRotations = rotations,
          updateClientLabel = Just "rotated",
          updateClientPrekeys = take 1 somePrekeys
        }

    runRotation = runRotationWith runInMemoryClientStoreInterpreterWithState
    runRotationWith :: InterpreterFor ClientStore ClientStoreDeps -> MLSPublicKeys -> UpdateClient -> IO RotationResult
    runRotationWith store initial update = do
      user <- QC.generate arbitrary
      let new = (newClient PermanentClientType rotatedClientLastPrekey) {newClientMLSPublicKeys = initial}
          testResult =
            runClientSubsystemTestWith store [user {id = rotatedUser}] do
              void $ addClient (toLocalUnsafe testDomain rotatedUser) Nothing new
              response <- try (updateClient rotatedUser rotatedClient update)
              client <- lookupLocalClient rotatedUser rotatedClient
              prekeys <- lookupPrekeyIds rotatedUser rotatedClient
              pure RotationResult {response = first show response, client = fromMaybe (error "client not found") client, prekeys, deletedKeyPackages = []}
      result <- either (fail . show) pure testResult.result
      pure result {deletedKeyPackages = testResult.keyPackageDeletions}

    assertUnchanged initial result = do
      result.client.clientMLSPublicKeys `shouldBe` initial
      result.client.clientLabel `shouldBe` Nothing
      result.prekeys `shouldNotContain` [PrekeyId 1]

data RotationResult = RotationResult
  { -- | the error is shown, as 'ClientError' has no 'Eq' instance
    response :: Either String (),
    client :: Client,
    prekeys :: [PrekeyId],
    deletedKeyPackages :: [(UserId, ClientId, CipherSuiteTag, ByteString)]
  }

newtype FakeUpdateClient = FakeUpdateClient {unFakeUpdateClient :: UpdateClient}
  deriving (Show, Eq, Generic)

instance Arbitrary FakeUpdateClient where
  arbitrary = do
    update <- arbitrary
    (FakeLastPrekey lpk) <- arbitrary
    keys <- QC.sublistOf somePrekeys
    pure $
      FakeUpdateClient $
        update
          { updateClientLastKey = lpk <$ update.updateClientLastKey,
            updateClientPrekeys = keys
          }
