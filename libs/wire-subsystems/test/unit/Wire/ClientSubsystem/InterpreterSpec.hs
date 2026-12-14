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

import Control.Error (hush)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.Aeson qualified as A
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.Default
import Data.Id
import Data.Json.Util (toUTCTimeMillis)
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime, nominalDay)
import Data.UUID qualified as UUID
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.State
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Logger.Message (Msg)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck qualified as QC
import Test.QuickCheck.Property
import UnliftIO.Temporary (withSystemTempDirectory)
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error (FederationError)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential (ClientIdentity (..))
import Wire.API.MLS.KeyPackage (KeyPackageData (..), KeyPackageRef, kpRef)
import Wire.API.MLS.KeyRotation
import Wire.API.MLS.Serialisation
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
import Wire.DeleteQueue
import Wire.DeleteQueue.InMemory
import Wire.EmailSubsystem
import Wire.Events
import Wire.FederationAPIAccess
import Wire.FederationAPIAccess.Interpreter
import Wire.GalleyAPIAccess hiding (newClient)
import Wire.InternalEvent
import Wire.MlsKeyPackageStore (MlsKeyPackageStore, claimKeyPackage, deleteAllKeyPackages, deleteKeyPackages, insertKeyPackages, lookupKeyPackagesBulk)
import Wire.MlsKeyPackageSubsystem (MlsKeyPackageSubsystem (..), insertMlsKeyPackages)
import Wire.MlsKeyPackageSubsystem.Interpreter (deleteMlsKeyPackagesNotSignedBy)
import Wire.MlsKeyRotationSubsystem
import Wire.MockInterpreters
import Wire.MockInterpreters.MlsKeyPackageStore
import Wire.NotificationSubsystem
import Wire.Sem.Concurrency
import Wire.Sem.Concurrency.Sequential
import Wire.Sem.Logger
import Wire.Sem.Now (Now)
import Wire.Sem.Random (Random)
import Wire.StoredUser
import Wire.Util

data ClientSubsystemTestResult a = ClientSubsystemTestResult
  { authState :: MockAuthenticationState,
    result :: Either ClientError a,
    deletions :: [InternalNotification],
    events :: [MiniEvent],
    pushes :: [Push],
    keyPackages :: KeyPackageStoreState
  }

type ClientSubsystemTestEffects =
  [ MlsKeyRotationSubsystem,
    Random,
    ClientStore,
    State ClientStoreState,
    MlsKeyPackageSubsystem,
    MlsKeyPackageStore,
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
    State KeyPackageStoreState,
    State MockAuthenticationState
  ]

runClientSubsystemTest ::
  forall a.
  [StoredUser] ->
  Sem (ClientSubsystem ': ClientSubsystemTestEffects) a ->
  ClientSubsystemTestResult a
runClientSubsystemTest = runClientSubsystemTestWith defaultTime mempty

-- | Run with the given current time and stored key packages.
runClientSubsystemTestWith ::
  forall a.
  UTCTime ->
  KeyPackageStoreState ->
  [StoredUser] ->
  Sem (ClientSubsystem ': ClientSubsystemTestEffects) a ->
  ClientSubsystemTestResult a
runClientSubsystemTestWith now initialKeyPackages users action =
  let interpreted :: Sem ClientSubsystemTestEffects a
      interpreted =
        runClientSubsystem
          mockAuthenticationSubsystemInterpreter
          (runInMemoryUserSubsytemInterpreter users mempty)
          action
      (authState, (keyPackages, (deletions, (events, (pushes, result))))) =
        run
          . runState emptyMockAuthenticationState
          . runState initialKeyPackages
          . runState @[InternalNotification] []
          . runState @[MiniEvent] []
          . runState @[Push] []
          . runError
          . runError
          . sequentiallyPerformConcurrency
          . noopLogger
          . noFederationAPIAccess @_ @FederatorClient
          . runInputConst (toLocalUnsafe testDomain ())
          . runInputConst (ClientSubsystemConfig 7 False Nothing True)
          . inMemoryDeleteQueueInterpreter
          . noopEmailSubsystemInterpreter
          . miniEventInterpreter
          . miniGalleyAPIAccess mempty def
          . inMemoryNotificationSubsystemInterpreter
          . interpretNowConst now
          . inMemoryMlsKeyPackageStoreInterpreter
          . clientMlsKeyPackageSubsystem
          . evalState emptyClientStoreState
          . runInMemoryClientStoreInterpreterWithState
          . runRandomPure
          . interpretMlsKeyRotationSubsystem
          $ interpreted
   in ClientSubsystemTestResult {authState, result = fromRight (error "unexpected federation error") result, deletions, events, pushes, keyPackages}

-- | The key package operations used by the client subsystem.
clientMlsKeyPackageSubsystem :: (Member MlsKeyPackageStore r) => InterpreterFor MlsKeyPackageSubsystem r
clientMlsKeyPackageSubsystem = interpret \case
  InsertMlsKeyPackages uid cid packages -> insertKeyPackages Nothing uid cid packages
  DeleteMlsKeyPackagesNotSignedBy uid cid scheme key -> deleteMlsKeyPackagesNotSignedBy uid cid scheme key
  _ -> error "Unimplemented MlsKeyPackageSubsystem operation in mock"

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
  keyRotationSpec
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

--------------------------------------------------------------------------------
-- MLS key rotation

keyRotationSpec :: Spec
keyRotationSpec = describe "MLS key rotation" do
  it "gives a recreated client a fresh package scope when its last prekey is reused" do
    fixture <- mkRotationFixture
    let ref = rotationKeyPackageRef fixture
        testResult = runWithRotationClient fixture \uid cid -> do
          updateClient uid cid (rotationUpdate fixture)
          previous <- lookupMLSKeySnapshot uid cid
          delete uid cid
          deleted <- lookupMLSKeySnapshot uid cid
          let registration =
                (newClient PermanentClientType fixture.lastKey)
                  { newClientMLSPublicKeys = Map.singleton Ed25519 fixture.newKey
                  }
          recreated <- addClient (toLocalUnsafe testDomain uid) Nothing registration
          current <- lookupMLSKeySnapshot uid recreated.clientId
          packages <- lookupKeyPackagesBulk [(current.revision, uid, recreated.clientId, rotationSuite)]
          previousPackages <- lookupKeyPackagesBulk [(previous.revision, uid, cid, rotationSuite)]
          pure (cid == recreated.clientId, previous.revision, deleted.keys, current.revision, packages, map fst (concat (Map.elems previousPackages)))
    testResult.result `shouldSatisfy` \case
      Right (True, Just previous, deletedKeys, Just current, packages, oldRefs) ->
        Map.null deletedKeys && previous /= current && Map.null packages && oldRefs == [ref]
      _ -> False

  it "keeps staged packages only when publication succeeds" do
    fixture <- mkRotationFixture
    let ref = rotationKeyPackageRef fixture
        seed = KeyPackageData fixture.rotation.keyPackage.raw
        packages = [(ref, rotationSuite, seed)]
        oldKey = ed25519PublicKey fixture.oldKey
        testResult = runWithRotationClient fixture \uid cid -> do
          published <- publishMLSKeyRotation uid cid Nothing (Map.singleton Ed25519 (oldKey, fixture.newKey)) packages
          stalePublication <- publishMLSKeyRotation uid cid Nothing (Map.singleton Ed25519 (fixture.newKey, "another-key")) packages
          pure (published, stalePublication)
    case testResult.result of
      Right (Just revision, Nothing) ->
        Map.filterWithKey (\(scope, _, _, _) _ -> isJust scope) testResult.keyPackages
          `shouldBe` Map.singleton (Just revision, fixture.user.id, fixture.clientId, rotationSuite) [(ref, seed)]
      _ -> expectationFailure "Expected one successful publication and one stale publication"

  it "removes packages from all cipher suites of the previous revision after publication" do
    fixture <- mkRotationFixture
    let ref = rotationKeyPackageRef fixture
        seed = KeyPackageData fixture.rotation.keyPackage.raw
        testResult = runWithRotationClient fixture \uid cid -> do
          previous <- seedPreviousRevision fixture uid cid
          published <-
            publishMLSKeyRotation
              uid
              cid
              (Just previous)
              (Map.singleton Ed25519 (fixture.newKey, ed25519PublicKey fixture.oldKey))
              [(ref, rotationSuite, seed)]
          current <- lookupMLSKeySnapshot uid cid
          pure (published, current)
    case testResult.result of
      Right (Just revision, current) -> do
        current.revision `shouldBe` Just revision
        Map.filterWithKey (\(scope, _, _, _) _ -> isJust scope) testResult.keyPackages
          `shouldBe` Map.singleton (Just revision, fixture.user.id, fixture.clientId, rotationSuite) [(ref, seed)]
      result -> expectationFailure ("Expected a successful rotation, got " <> show result)

  it "keeps packages in the current revision when publication is rejected" do
    fixture <- mkRotationFixture
    let ref = rotationKeyPackageRef fixture
        seed = KeyPackageData fixture.rotation.keyPackage.raw
        testResult = runWithRotationClient fixture \uid cid -> do
          previous <- seedPreviousRevision fixture uid cid
          published <-
            publishMLSKeyRotation
              uid
              cid
              (Just previous)
              (Map.singleton Ed25519 ("incorrect-key", ed25519PublicKey fixture.oldKey))
              [(ref, rotationSuite, seed)]
          current <- lookupMLSKeySnapshot uid cid
          pure (previous, published, current)
    case testResult.result of
      Right (previous, Nothing, current) -> do
        current.revision `shouldBe` Just previous
        Map.filterWithKey (\(scope, _, _, _) _ -> isJust scope) testResult.keyPackages
          `shouldBe` Map.fromList
            [ ((Just previous, fixture.user.id, fixture.clientId, suite), [(kpRef suite seed, seed)])
            | suite <- [rotationSuite, cleanupOtherSuite]
            ]
      result -> expectationFailure ("Expected publication to be rejected, got " <> show result)

  it "publishes all key changes together only for the expected revision and keys" do
    fixture <- mkRotationFixture
    let revision = Id (UUID.fromWords 0 0 0 10)
        nextRevision = Id (UUID.fromWords 0 0 0 11)
        oldKey = ed25519PublicKey fixture.oldKey
        changes = Map.fromList [(Ed25519, (oldKey, fixture.newKey)), (Ecdsa_secp256r1_sha256, ("old", "new"))]
        testResult = runWithRotationClient fixture \uid cid -> do
          void $ addMLSPublicKeys uid cid [(Ecdsa_secp256r1_sha256, "old")]
          rejectedKey <- publishMLSKeyRevision uid cid Nothing revision (Map.adjust (const ("wrong", "new")) Ecdsa_secp256r1_sha256 changes)
          unchanged <- lookupMLSKeySnapshot uid cid
          published <- publishMLSKeyRevision uid cid Nothing revision changes
          rejectedRevision <- publishMLSKeyRevision uid cid Nothing nextRevision (Map.map (\(_, new) -> (new, "later")) changes)
          current <- lookupMLSKeySnapshot uid cid
          pure (rejectedKey, unchanged, published, rejectedRevision, current)
    testResult.result
      `shouldSatisfy` \case
        Right (False, unchanged, True, False, current) ->
          unchanged == MLSKeySnapshot Nothing (Map.map fst changes)
            && current == MLSKeySnapshot (Just revision) (Map.map snd changes)
        _ -> False

  it "isolates lookups, claims and cleanup between package revisions" do
    fixture <- mkRotationFixture
    let ref = keyPackageRef fixture.staleKeyPackage
        candidate = (ref, fixture.staleKeyPackage)
        testResult = runWithRotationClient fixture \uid cid -> do
          let current = Just (Id (UUID.fromWords 0 0 0 1))
          insertKeyPackages current uid cid [(ref, rotationSuite, fixture.staleKeyPackage)]
          claimed <- claimKeyPackage Nothing uid cid rotationSuite [candidate]
          deleteAllKeyPackages Nothing uid cid [rotationSuite]
          remaining <- lookupKeyPackagesBulk [(Nothing, uid, cid, rotationSuite), (current, uid, cid, rotationSuite)]
          pure (claimed, Map.lookup (current, uid, cid, rotationSuite) remaining, Map.size remaining)
    testResult.result `shouldSatisfy` \case
      Right (Just claimed, Just remaining, 1) -> claimed == candidate && remaining == [candidate]
      _ -> False

  it "advances the client revision only when a registered signature key changes" do
    fixture <- mkRotationFixture
    let testResult = runWithRotationClient fixture \uid cid -> do
          initial <- lookupMLSKeySnapshot uid cid
          updateClient uid cid (rotationUpdate fixture)
          rotated <- lookupMLSKeySnapshot uid cid
          staleReplacement <- replaceMLSPublicKey uid cid Ed25519 (ed25519PublicKey fixture.oldKey) fixture.newKey
          updateClient uid cid (rotationUpdate fixture)
          afterRetry <- lookupMLSKeySnapshot uid cid
          pure (initial, rotated, staleReplacement, afterRetry)
    case testResult.result of
      Right (initial, rotated, staleReplacement, afterRetry) -> do
        initial.revision `shouldBe` Nothing
        rotated.revision `shouldSatisfy` isJust
        rotated.keys `shouldBe` Map.singleton Ed25519 fixture.newKey
        staleReplacement `shouldBe` Left (Just fixture.newKey)
        afterRetry `shouldBe` rotated
      Left failure -> expectationFailure (show failure)

  it "replaces the key and makes only the seed package available in the new revision" do
    fixture <- mkRotationFixture
    let testResult = runWithRotationClient fixture \uid cid -> do
          updateClient uid cid (rotationUpdate fixture)
          lookupLocalClient uid cid
    shouldBeRotated fixture testResult

  it "invalidates packages from other cipher suites for the same client" do
    fixture <- mkRotationFixture
    let otherSuite = MLS_128_DHKEMP256_AES128GCM_SHA256_P256
        otherRef = kpRef otherSuite fixture.staleKeyPackage
        testResult = runWithRotationClient fixture \uid cid -> do
          insertMlsKeyPackages uid cid [(otherRef, otherSuite, fixture.staleKeyPackage)]
          updateClient uid cid (rotationUpdate fixture)
          snapshot <- lookupMLSKeySnapshot uid cid
          current <- lookupKeyPackagesBulk [(snapshot.revision, uid, cid, otherSuite)]
          pure (snapshot.revision, current)
    case testResult.result of
      Right (Just _, current) -> current `shouldBe` mempty
      _ -> expectationFailure "Expected rotation to publish a revision"

  it "accepts a retry" do
    fixture <- mkRotationFixture
    let testResult = runWithRotationClient fixture \uid cid -> do
          updateClient uid cid (rotationUpdate fixture)
          updateClient uid cid (rotationUpdate fixture)
          lookupLocalClient uid cid
    shouldBeRotated fixture testResult

  it "does not store the key package again on a retry" do
    fixture <- mkRotationFixture
    let testResult = runWithRotationClient fixture \uid cid -> do
          updateClient uid cid (rotationUpdate fixture)
          -- the key package of the rotation is claimed
          snapshot <- lookupMLSKeySnapshot uid cid
          deleteKeyPackages snapshot.revision uid cid rotationSuite [rotationKeyPackageRef fixture]
          updateClient uid cid (rotationUpdate fixture)
          lookupKeyPackagesBulk [(snapshot.revision, uid, cid, rotationSuite)]
    testResult.result `shouldSatisfy` either (const False) Map.null

  it "rejects a signature which is not made with the registered key, without updating the client" do
    fixture <- mkRotationFixture
    otherKey <- generateEd25519
    signature <- signWithLabel @'Ed25519 keyRotationSignatureLabel otherKey fixture.rotation.keyPackage
    let update =
          (rotationUpdate fixture)
            { updateClientMLSKeyRotations = Map.singleton Ed25519 fixture.rotation {signature},
              updateClientLabel = Just "new label"
            }
        testResult = runWithRotationClient fixture \uid cid -> do
          r <- try (updateClient uid cid update)
          (r,) <$> lookupLocalClient uid cid
    case testResult.result of
      Right (Left (ClientDataError (MLSKeyRotationError _)), client) -> do
        (.clientMLSPublicKeys) <$> client `shouldBe` Just (Map.singleton Ed25519 (ed25519PublicKey fixture.oldKey))
        (client >>= (.clientLabel)) `shouldBe` Nothing
        storedKeyPackageRefs fixture testResult `shouldBe` Set.fromList (map keyPackageRef [fixture.newKeyPackage, fixture.staleKeyPackage])
      other -> expectationFailure ("expected a key rotation error, got " <> show other)

  it "rejects a key package which is not valid yet" do
    fixture <- mkRotationFixture
    let testResult = runWithRotationClient fixture {now = defaultTime} \uid cid ->
          updateClient uid cid (rotationUpdate fixture)
    testResult.result `shouldSatisfy` isKeyRotationError

  it "rejects an expired key package" do
    fixture <- mkRotationFixture
    let testResult = runWithRotationClient fixture {now = addUTCTime (10 * 365 * nominalDay) fixture.now} \uid cid ->
          updateClient uid cid (rotationUpdate fixture)
    testResult.result `shouldSatisfy` isKeyRotationError

  it "rejects a rotation without the new key in mls_public_keys" do
    fixture <- mkRotationFixture
    let update = (rotationUpdate fixture) {updateClientMLSPublicKeys = mempty}
        testResult = runWithRotationClient fixture \uid cid -> updateClient uid cid update
    testResult.result `shouldSatisfy` isKeyRotationError

  it "rejects a rotation for a client without a registered key" do
    fixture <- mkRotationFixture
    let testResult = runClientSubsystemTestWith fixture.now mempty [fixture.user] do
          let luid = toLocalUnsafe testDomain fixture.user.id
          client <- addClient luid Nothing (newClient PermanentClientType fixture.lastKey)
          updateClient fixture.user.id client.clientId (rotationUpdate fixture)
    testResult.result `shouldSatisfy` isKeyRotationError

  it "accepts an already registered key, and rejects another one without a rotation" do
    fixture <- mkRotationFixture
    let registered = defUpdateClient {updateClientMLSPublicKeys = Map.singleton Ed25519 (ed25519PublicKey fixture.oldKey)}
        other = defUpdateClient {updateClientMLSPublicKeys = Map.singleton Ed25519 fixture.newKey}
        testResult = runWithRotationClient fixture \uid cid -> do
          updateClient uid cid registered
          try (updateClient uid cid other)
    case testResult.result of
      Right (Left (ClientDataError MLSPublicKeyDuplicate)) -> pure ()
      result -> expectationFailure ("expected a duplicate key error, got " <> show result)
  where
    isKeyRotationError :: Either ClientError a -> Bool
    isKeyRotationError = \case
      Left (ClientDataError (MLSKeyRotationError _)) -> True
      _ -> False

-- | Seed an active revision with rows in two suites to exercise storage cleanup.
seedPreviousRevision ::
  (Members '[ClientStore, MlsKeyPackageStore] r) =>
  RotationFixture ->
  UserId ->
  ClientId ->
  Sem r MLSKeyRevision
seedPreviousRevision fixture uid cid = do
  let revision = Id (UUID.fromWords 0 0 0 10)
      seed = KeyPackageData fixture.rotation.keyPackage.raw
  published <- publishMLSKeyRevision uid cid Nothing revision (Map.singleton Ed25519 (ed25519PublicKey fixture.oldKey, fixture.newKey))
  unless published $ error "Could not seed the previous MLS key revision"
  insertKeyPackages (Just revision) uid cid [(kpRef suite seed, suite, seed) | suite <- [rotationSuite, cleanupOtherSuite]]
  pure revision

cleanupOtherSuite :: CipherSuiteTag
cleanupOtherSuite = MLS_128_DHKEMP256_AES128GCM_SHA256_P256

-- | The client is registered with the new key. Only the seed is in the
-- published revision, even if a legacy row has the same signing key.
shouldBeRotated :: RotationFixture -> ClientSubsystemTestResult (Maybe Client) -> Expectation
shouldBeRotated fixture testResult = do
  (.clientMLSPublicKeys) <$> (join . hush) testResult.result `shouldBe` Just (Map.singleton Ed25519 fixture.newKey)
  let published = Map.filterWithKey (\(revision, _, _, _) _ -> isJust revision) testResult.keyPackages
  map (map fst) (Map.elems published) `shouldBe` [[rotationKeyPackageRef fixture]]

data RotationFixture = RotationFixture
  { user :: StoredUser,
    lastKey :: LastPrekey,
    clientId :: ClientId,
    -- | the registered key
    oldKey :: KeyPair 'Ed25519,
    newKey :: ByteString,
    rotation :: MLSKeyRotation,
    -- | another key package signed with the new key
    newKeyPackage :: KeyPackageData,
    -- | a key package signed with neither key
    staleKeyPackage :: KeyPackageData,
    now :: UTCTime
  }

rotationSuite :: CipherSuiteTag
rotationSuite = MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519

mkRotationFixture :: IO RotationFixture
mkRotationFixture = do
  user <- QC.generate arbitrary
  FakeLastPrekey lastKey <- QC.generate arbitrary
  let clientId = clientIdFromPrekey (unpackLastPrekey lastKey)
      identity = ClientIdentity testDomain user.id clientId
      qcid = B8.unpack (encodeMLS' identity)
  withSystemTempDirectory "mls" \tmp -> do
    let mlsCli store args = mlsTestCli (["--store", tmp </> store] <> args)
    void $ mlsCli "new" ["init", "-t", "x509", qcid]
    rotationKeyPackage <- mlsCli "new" ["key-package", "create"]
    newKeyPackage <- KeyPackageData <$> mlsCli "new" ["key-package", "create"]
    newKey <- mlsCli "new" ["public-key"]
    void $ mlsCli "stale" ["init", "-t", "x509", qcid]
    staleKeyPackage <- KeyPackageData <$> mlsCli "stale" ["key-package", "create"]
    keyPackage <- either (fail . T.unpack) pure (decodeMLS' rotationKeyPackage)
    oldKey <- generateEd25519
    signature <- signWithLabel @'Ed25519 keyRotationSignatureLabel oldKey keyPackage
    now <- getCurrentTime
    pure
      RotationFixture
        { user,
          lastKey,
          clientId,
          oldKey,
          newKey,
          rotation = MLSKeyRotation {keyPackage, signature},
          newKeyPackage,
          staleKeyPackage,
          now
        }

mlsTestCli :: [String] -> IO ByteString
mlsTestCli args =
  withCreateProcess (proc "mls-test-cli" args) {std_out = CreatePipe} \_ mout _ ph -> do
    out <- maybe (pure mempty) BS.hGetContents mout
    waitForProcess ph >>= \case
      ExitSuccess -> pure out
      failure -> fail ("mls-test-cli " <> unwords args <> " failed: " <> show failure)

generateEd25519 :: IO (KeyPair 'Ed25519)
generateEd25519 = do
  sk <- Ed25519.generateSecretKey
  pure (sk, Ed25519.toPublic sk)

ed25519PublicKey :: KeyPair 'Ed25519 -> ByteString
ed25519PublicKey = BA.convert . snd

keyPackageRef :: KeyPackageData -> KeyPackageRef
keyPackageRef = kpRef rotationSuite

rotationKeyPackageRef :: RotationFixture -> KeyPackageRef
rotationKeyPackageRef fixture = keyPackageRef (KeyPackageData fixture.rotation.keyPackage.raw)

rotationUpdate :: RotationFixture -> UpdateClient
rotationUpdate fixture =
  defUpdateClient
    { updateClientMLSPublicKeys = Map.singleton Ed25519 fixture.newKey,
      updateClientMLSKeyRotations = Map.singleton Ed25519 fixture.rotation
    }

-- | Run an action for a client registered with the old key, and having a key
-- package signed with the new key and one signed with another key.
runWithRotationClient ::
  RotationFixture ->
  (UserId -> ClientId -> Sem (ClientSubsystem ': ClientSubsystemTestEffects) a) ->
  ClientSubsystemTestResult a
runWithRotationClient fixture action =
  runClientSubsystemTestWith fixture.now initialKeyPackages [fixture.user] do
    let luid = toLocalUnsafe testDomain fixture.user.id
        new =
          (newClient PermanentClientType fixture.lastKey)
            { newClientMLSPublicKeys = Map.singleton Ed25519 (ed25519PublicKey fixture.oldKey)
            }
    client <- addClient luid Nothing new
    action fixture.user.id client.clientId
  where
    initialKeyPackages =
      Map.singleton
        (Nothing, fixture.user.id, fixture.clientId, rotationSuite)
        [(keyPackageRef kp, kp) | kp <- [fixture.newKeyPackage, fixture.staleKeyPackage]]

storedKeyPackageRefs :: RotationFixture -> ClientSubsystemTestResult a -> Set KeyPackageRef
storedKeyPackageRefs fixture testResult =
  Set.fromList . map fst $
    Map.findWithDefault [] (Nothing, fixture.user.id, fixture.clientId, rotationSuite) testResult.keyPackages
