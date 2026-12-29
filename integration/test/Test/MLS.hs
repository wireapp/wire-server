{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-ambiguous-fields #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Test.MLS where

import API.Brig (claimKeyPackages, countKeyPackages, deleteClient, deleteKeyPackages, replaceKeyPackages, uploadKeyPackages)
import API.Common
import API.Galley
import qualified API.GalleyInternal as I
import Data.Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as B8
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Read as T
import MLS.Util
import Notifications
import SetupHelpers
import Test.FeatureFlags.Util
import Test.Version
import Testlib.Prelude
import Testlib.VersionedFed

testSendMessageNoReturnToSender :: (HasCallStack) => App ()
testSendMessageNoReturnToSender = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, alice2, bob1, bob2] <- traverse (createMLSClient def) [alice, alice, bob, bob]
  traverse_ (uploadNewKeyPackage def) [alice2, bob1, bob2]
  convId <- createNewGroup def alice1
  void $ createAddCommit alice1 convId [alice, bob] >>= sendAndConsumeCommitBundle

  -- alice1 sends a message to the conversation, all clients but alice1 receive
  -- the message
  withWebSockets [alice1, alice2, bob1, bob2] $ \(wsSender : wss) -> do
    mp <- createApplicationMessage convId alice1 "hello, bob"
    response <- postMLSMessage mp.sender mp.message >>= getJSON 201
    for_ wss $ \ws -> do
      n <- awaitMatch (\n -> nPayload n %. "type" `isEqual` "conversation.mls-message-add") ws
      nPayload n %. "data" `shouldMatch` T.decodeUtf8 (Base64.encode mp.message)
      -- The sender and recipients must store the same message timestamp for
      -- reply quote verification to succeed.
      nPayload n %. "time" `shouldMatch` (response %. "time")
    expectFailure (const $ pure ())
      $ awaitMatch
        ( \n ->
            liftM2
              (&&)
              (nPayload n %. "type" `isEqual` "conversation.mls-message-add")
              (nPayload n %. "data" `isEqual` T.decodeUtf8 (Base64.encode mp.message))
        )
        wsSender

testSendMessageToRemoteConversationTimestamp :: (HasCallStack) => App ()
testSendMessageToRemoteConversationTimestamp = do
  senderDomain <- make OwnDomain
  ownerDomain <- make OtherDomain
  sendMessageToRemoteConversation True senderDomain ownerDomain

testSendMessageFederationV3ToCurrent :: (HasCallStack) => FedDomain 3 -> App ()
testSendMessageFederationV3ToCurrent legacyDomain = do
  currentDomain <- make OwnDomain
  legacy <- make legacyDomain
  -- The released V3 sender must accept the current owner's legacy response.
  sendMessageToRemoteConversation False legacy currentDomain

testSendMessageFederationCurrentToV3 :: (HasCallStack) => FedDomain 3 -> App ()
testSendMessageFederationCurrentToV3 legacyDomain = do
  currentDomain <- make OwnDomain
  legacy <- make legacyDomain
  -- V3 has no authoritative response timestamp; verify delivery through the
  -- legacy client route without asserting response/event timestamp equality.
  sendMessageToRemoteConversation False currentDomain legacy

sendMessageToRemoteConversation :: (HasCallStack) => Bool -> Value -> Value -> App ()
sendMessageToRemoteConversation checkTimestamp senderDomain ownerDomain = do
  [alice, bob] <- createAndConnectUsers [senderDomain, ownerDomain]
  [alice1, alice2, bob1] <- traverse (createMLSClient def) [alice, alice, bob]
  traverse_ (uploadNewKeyPackage def) [alice1, alice2]
  -- Bob hosts the conversation; Alice sends through her own backend, which
  -- forwards the message to Bob's backend over federation.
  convId <- createNewGroup def bob1
  void $ createAddCommit bob1 convId [alice] >>= sendAndConsumeCommitBundle

  withWebSockets [alice2, bob1] $ \wss -> do
    mp <- createApplicationMessage convId alice1 "hello, bob"
    response <- postMLSMessage mp.sender mp.message >>= getJSON 201
    [senderTime, ownerTime] <- for wss $ \ws -> do
      n <- awaitMatch (\n -> nPayload n %. "type" `isEqual` "conversation.mls-message-add") ws
      nPayload n %. "data" `shouldMatch` T.decodeUtf8 (Base64.encode mp.message)
      -- Check both a recipient on the owning backend and Alice's other client,
      -- which receives the event through federation.
      eventTime <- nPayload n %. "time"
      when checkTimestamp $ eventTime `shouldMatch` (response %. "time")
      pure eventTime
    senderTime `shouldMatch` ownerTime

testPastStaleApplicationMessage :: (HasCallStack) => Domain -> App ()
testPastStaleApplicationMessage otherDomain = do
  [alice, bob, charlie, dave, eve] <-
    createAndConnectUsers [OwnDomain, otherDomain, OwnDomain, OwnDomain, OwnDomain]
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  traverse_ (uploadNewKeyPackage def) [bob1, charlie1]
  convId <- createNewGroup def alice1

  -- alice adds bob first
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  -- bob prepares some application messages
  [msg1, msg2] <- replicateM 2 $ createApplicationMessage convId bob1 "hi alice"

  -- alice adds charlie and dave with different commits
  void $ createAddCommit alice1 convId [charlie] >>= sendAndConsumeCommitBundle
  void $ createAddCommit alice1 convId [dave] >>= sendAndConsumeCommitBundle

  -- bob's application messages still go through
  void $ postMLSMessage bob1 msg1.message >>= getJSON 201

  -- alice adds eve
  void $ createAddCommit alice1 convId [eve] >>= sendAndConsumeCommitBundle

  -- bob's application messages are now rejected
  void $ postMLSMessage bob1 msg2.message >>= getJSON 409

testEpochZeroApplicationMessage :: (HasCallStack) => App ()
testEpochZeroApplicationMessage = do
  [alice] <- createAndConnectUsers [make OwnDomain]
  alice1 <- createMLSClient def alice
  conv <- createNewGroup def alice1
  void $ createAddCommit alice1 conv [] >>= sendAndConsumeCommitBundle
  mlsConv <- getMLSConv conv

  -- send message, make sure that's succeeding
  msg <- createApplicationMessage mlsConv.convId alice1 "group is initialised"
  postMLSMessage alice1 msg.message >>= assertStatus 201

  -- reset conversation, so it exists on server and client with epoch 0
  convId' <- objConvId =<< resetMLSConversation alice1 conv

  -- send message, make sure that's failing
  msg' <- createApplicationMessage convId' alice1 "group not initialised"
  postMLSMessage alice1 msg'.message >>= flip withResponse \resp -> do
    j <- getJSON 400 resp
    j %. "label" `shouldMatch` "mls-protocol-error"
    j %. "message" `shouldMatch` "Application messages at epoch 0 are not supported"

testFutureStaleApplicationMessage :: (HasCallStack) => App ()
testFutureStaleApplicationMessage = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  traverse_ (uploadNewKeyPackage def) [bob1, charlie1]
  convId <- createNewGroup def alice1

  -- alice adds bob
  void . sendAndConsumeCommitBundle =<< createAddCommit alice1 convId [bob]

  -- alice adds charlie and consumes the commit without sending it
  void $ createAddCommit alice1 convId [charlie]
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            ( \conv ->
                conv
                  { epoch = conv.epoch + 1,
                    members = Set.insert charlie1 conv.members,
                    memberUsers = Set.insert charlie1.qualifiedUserId conv.memberUsers,
                    newMembers = mempty
                  }
            )
            convId
            mls.convs
      }

  -- alice's application message is rejected
  void
    . getJSON 409
    =<< postMLSMessage alice1
    . (.message)
    =<< createApplicationMessage convId alice1 "hi bob"

testMixedProtocolUpgrade :: (HasCallStack) => Domain -> App ()
testMixedProtocolUpgrade secondDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  [bob, charlie] <- replicateM 2 (randomUser secondDomain def)
  connectUsers [alice, bob, charlie]

  convId <-
    postConversation
      alice
      defProteus
        { qualifiedUsers = [bob, charlie],
          team = Just tid,
          receiptMode = Just 7
        }
      >>= getJSON 201
      >>= objConvId

  bindResponse (putConversationProtocol bob convId "mls") $ \resp -> do
    resp.status `shouldMatchInt` 403

  withWebSockets [alice, charlie] $ \websockets -> do
    bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "qualified_conversation" `shouldMatch` (convIdToQidObject convId)
      resp.json %. "data.protocol" `shouldMatch` "mixed"

    for_ websockets $ \ws -> do
      n <- awaitMatch (\value -> nPayload value %. "type" `isEqual` "conversation.protocol-update") ws
      nPayload n %. "data.protocol" `shouldMatch` "mixed"

  bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "protocol" `shouldMatch` "mixed"
    resp.json %. "epoch" `shouldMatchInt` 0
    resp.json %. "receipt_mode" `shouldMatchInt` 7

  bindResponse (putConversationProtocol alice convId "mixed") $ \resp -> do
    resp.status `shouldMatchInt` 204

  bindResponse (putConversationProtocol bob convId "proteus") $ \resp -> do
    resp.status `shouldMatchInt` 403

  bindResponse (putConversationProtocol bob convId "invalid") $ \resp -> do
    resp.status `shouldMatchInt` 400

testMixedProtocolLegacyTeamOne2One :: (HasCallStack) => App ()
testMixedProtocolLegacyTeamOne2One = do
  (alice, tid, [bob]) <- createTeam OwnDomain 2
  for_ [[], [bob]] $ \others -> do
    conv <-
      postConversation alice defProteus {qualifiedUsers = others, team = Just tid}
        >>= getJSON 201
    conv %. "type" `shouldMatchInt` 0
    convId <- objConvId conv

    putConversationProtocol alice convId "mixed"
      >>= assertLabel 403 "invalid-protocol-transition"

    unchanged <- getConversation alice (convIdToQidObject convId) >>= getJSON 200
    unchanged %. "protocol" `shouldMatch` "proteus"
    assertFieldMissing unchanged "group_id"

    -- A named group with the same members is not a legacy team 1:1.
    namedConvId <-
      postConversation alice defProteus {qualifiedUsers = others, team = Just tid, name = Just "Group"}
        >>= getJSON 201
        >>= objConvId
    putConversationProtocol alice namedConvId "mixed" >>= assertStatus 200

testMixedProtocolNonTeam :: (HasCallStack) => Domain -> App ()
testMixedProtocolNonTeam secondDomain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, secondDomain]
  convId <-
    postConversation alice defProteus {qualifiedUsers = [bob]}
      >>= getJSON 201
      >>= objConvId

  bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
    resp.status `shouldMatchInt` 403

testMixedProtocolAddUsers :: (HasCallStack) => Domain -> Ciphersuite -> App ()
testMixedProtocolAddUsers secondDomain suite = do
  (alice, tid, _) <- createTeam OwnDomain 1
  [bob, charlie] <- replicateM 2 (randomUser secondDomain def)
  connectUsers [alice, bob, charlie]

  convId <- do
    convId <-
      postConversation alice defProteus {qualifiedUsers = [bob], team = Just tid}
        >>= getJSON 201
        >>= objConvId

    bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
      resp.status `shouldMatchInt` 200

    bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "epoch" `shouldMatchInt` 0
      objConvId resp.json

  [alice1, bob1] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob]
  createGroup suite alice1 convId

  void $ uploadNewKeyPackage suite bob1

  withWebSocket bob $ \ws -> do
    mp <- createAddCommit alice1 convId [bob]
    welcome <- assertJust "should have welcome" mp.welcome
    void $ sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed mp
    n <- awaitMatch (\n -> nPayload n %. "type" `isEqual` "conversation.mls-welcome") ws
    nPayload n %. "data" `shouldMatch` T.decodeUtf8 (Base64.encode welcome)

  bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "epoch" `shouldMatchInt` 1
    (suiteCode, _) <- assertOne $ T.hexadecimal (T.pack suite.code)
    resp.json %. "cipher_suite" `shouldMatchInt` suiteCode

testMixedProtocolUserLeaves :: (HasCallStack) => Domain -> App ()
testMixedProtocolUserLeaves secondDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  bob <- randomUser secondDomain def
  connectUsers [alice, bob]

  convId <- do
    convId <-
      postConversation alice defProteus {qualifiedUsers = [bob], team = Just tid}
        >>= getJSON 201
        >>= objConvId

    bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
      resp.status `shouldMatchInt` 200

    bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
      resp.status `shouldMatchInt` 200
      objConvId resp.json

  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  createGroup def alice1 convId
  void $ uploadNewKeyPackage def bob1

  mp <- createAddCommit alice1 convId [bob]
  void $ sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed mp

  withWebSocket alice $ \ws -> do
    bindResponse (removeConversationMember bob (convIdToQidObject convId)) $ \resp ->
      resp.status `shouldMatchInt` 200

    n <- awaitMatch (\n -> nPayload n %. "type" `isEqual` "conversation.mls-message-add") ws

    conv <- getMLSConv convId
    msg <- asByteString (nPayload n %. "data") >>= showMessage conv.ciphersuite alice1
    let leafIndexBob = 1
    msg %. "message.content.body.Proposal.Remove.removed" `shouldMatchInt` leafIndexBob
    msg %. "message.content.sender.External" `shouldMatchInt` 0

testMixedProtocolAddPartialClients :: (HasCallStack) => Domain -> App ()
testMixedProtocolAddPartialClients secondDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  bob <- randomUser secondDomain def
  connectUsers [alice, bob]

  convId <- do
    convId <-
      postConversation alice defProteus {qualifiedUsers = [bob], team = Just tid}
        >>= getJSON 201
        >>= objConvId

    bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
      resp.status `shouldMatchInt` 200

    bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
      resp.status `shouldMatchInt` 200
      objConvId resp.json

  [alice1, bob1, bob2] <- traverse (createMLSClient def) [alice, bob, bob]
  createGroup def alice1 convId

  traverse_ (uploadNewKeyPackage def) [bob1, bob1, bob2, bob2]

  -- create add commit for only one of bob's two clients
  do
    bundle <- claimKeyPackages def alice1 bob >>= getJSON 200
    kps <- unbundleKeyPackages bundle
    kp1 <- assertOne (filter ((== bob1) . fst) kps)
    mp <- createAddCommitWithKeyPackages alice1 convId [kp1] Nothing
    void $ sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed mp

  -- this tests that bob's backend has a mapping of group id to the remote conv
  -- this test is only interesting when bob is on OtherDomain
  do
    bundle <- claimKeyPackages def bob1 bob >>= getJSON 200
    kps <- unbundleKeyPackages bundle
    kp2 <- assertOne (filter ((== bob2) . fst) kps)
    mp <- createAddCommitWithKeyPackages bob1 convId [kp2] Nothing
    void $ postMLSCommitBundle mp.sender (mkBundle mp) >>= getJSON 201

testMixedProtocolRemovePartialClients :: (HasCallStack) => Domain -> App ()
testMixedProtocolRemovePartialClients secondDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  bob <- randomUser secondDomain def
  connectUsers [alice, bob]

  convId <- do
    convId <-
      postConversation alice defProteus {qualifiedUsers = [bob], team = Just tid}
        >>= getJSON 201
        >>= objConvId

    bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
      resp.status `shouldMatchInt` 200

    bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
      resp.status `shouldMatchInt` 200
      objConvId resp.json

  [alice1, bob1, bob2] <- traverse (createMLSClient def) [alice, bob, bob]
  createGroup def alice1 convId
  traverse_ (uploadNewKeyPackage def) [bob1, bob2]
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed
  mp <- createRemoveCommit alice1 convId [bob1]

  void $ postMLSCommitBundle mp.sender (mkBundle mp) >>= getJSON 201

testMixedProtocolAppMessagesAreDenied :: (HasCallStack) => Domain -> App ()
testMixedProtocolAppMessagesAreDenied secondDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  bob <- randomUser secondDomain def
  connectUsers [alice, bob]

  convId <- do
    convId <-
      postConversation alice defProteus {qualifiedUsers = [bob], team = Just tid}
        >>= getJSON 201
        >>= objConvId

    bindResponse (putConversationProtocol bob convId "mixed") $ \resp -> do
      resp.status `shouldMatchInt` 200

    bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
      resp.status `shouldMatchInt` 200
      objConvId resp.json

  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]

  createGroup def alice1 convId
  void $ uploadNewKeyPackage def bob1

  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed

  mp <- createApplicationMessage convId bob1 "hello, world"
  bindResponse (postMLSMessage mp.sender mp.message) $ \resp -> do
    resp.status `shouldMatchInt` 422
    resp.json %. "label" `shouldMatch` "mls-unsupported-message"

testMLSProtocolUpgrade :: (HasCallStack) => Domain -> App ()
testMLSProtocolUpgrade secondDomain = do
  (alice, bob, convId) <- simpleMixedConversationSetup secondDomain
  updateReceiptMode alice convId (9 :: Int) >>= assertSuccess
  charlie <- randomUser OwnDomain def

  -- alice creates MLS group and bob joins
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  createGroup def alice1 convId
  void $ createPendingProposalCommit convId alice1 >>= sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed
  void $ createExternalCommit convId bob1 Nothing >>= sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed

  void $ withWebSocket bob $ \ws -> do
    -- charlie is added to the group
    void $ uploadNewKeyPackage def charlie1
    void $ createAddCommit alice1 convId [charlie] >>= sendAndConsumeCommitBundleWithProtocol MLSProtocolMixed
    awaitMatch isNewMLSMessageNotif ws

  supportMLS alice
  bindResponse (putConversationProtocol bob convId "mls") $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-migration-criteria-not-satisfied"
  bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "protocol" `shouldMatch` "mixed"
    resp.json %. "receipt_mode" `shouldMatchInt` 9

  supportMLS bob

  withWebSockets [alice1, bob1] $ \wss -> do
    bindResponse (putConversationProtocol bob convId "mls") $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "data.protocol" `shouldMatch` "mls"
    for_ wss $ \ws -> do
      n <- awaitMatch isNewMLSMessageNotif ws
      msg <- asByteString (nPayload n %. "data") >>= showMessage def alice1
      let leafIndexCharlie = 2
      msg %. "message.content.body.Proposal.Remove.removed" `shouldMatchInt` leafIndexCharlie
      msg %. "message.content.sender.External" `shouldMatchInt` 0

  bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "protocol" `shouldMatch` "mls"
    resp.json %. "receipt_mode" `shouldMatchInt` 9

testAddUserSimple :: (HasCallStack) => Ciphersuite -> CredentialType -> App ()
testAddUserSimple suite ctype = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]

  bob1 <- createMLSClient def {ciphersuites = [suite], credType = ctype} bob
  void $ uploadNewKeyPackage suite bob1
  [alice1, bob2] <- traverse (createMLSClient def {ciphersuites = [suite], credType = ctype}) [alice, bob]

  void $ uploadNewKeyPackage suite bob2
  qcnv <- withWebSocket alice $ \ws -> do
    qcnv <- createNewGroup suite alice1
    -- check that the conversation inside the ConvCreated event contains
    -- epoch and ciphersuite, regardless of the API version
    n <- awaitMatch isConvCreateNotif ws
    n %. "payload.0.data.epoch" `shouldMatchInt` 0
    n %. "payload.0.data.cipher_suite" `shouldMatchInt` 1
    pure qcnv

  resp <- createAddCommit alice1 qcnv [bob] >>= sendAndConsumeCommitBundle
  events <- resp %. "events" & asList
  do
    event <- assertOne events
    shouldMatch (event %. "qualified_conversation.id") qcnv.id_
    shouldMatch (event %. "qualified_conversation.domain") qcnv.domain
    shouldMatch (event %. "type") "conversation.member-join"
    shouldMatch (event %. "from") (objId alice)
    members <- event %. "data" %. "users" & asList
    memberQids <- for members $ \mem -> mem %. "qualified_id"
    bobQid <- bob %. "qualified_id"
    shouldMatch memberQids [bobQid]

  -- check that bob can now see the conversation
  convs <- getAllConvs bob
  convIds <- traverse objConvId convs
  void
    $ assertBool
      "Users added to an MLS group should find it when listing conversations"
      (qcnv `elem` convIds)

-- | Create an MLS conversation, add a member and exchange application messages
-- in both directions, for every supported ciphersuite (post-quantum included).
testCreateAndUseMLSConversation :: (HasCallStack) => AnyCiphersuite -> App ()
testCreateAndUseMLSConversation (AnyCiphersuite suite) = do
  (suiteCode, _) <- assertOne $ T.hexadecimal (T.pack suite.code)
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob]
  void $ uploadNewKeyPackage suite bob1

  convId <- withWebSocket alice $ \ws -> do
    convId <- createNewGroup suite alice1
    n <- awaitMatch isConvCreateNotif ws
    n %. "payload.0.data.epoch" `shouldMatchInt` 0
    pure convId

  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  -- Exchange application messages in both directions and verify delivery to
  -- the respective recipient client, including metadata, payload and
  -- timestamp, and that the recipient can decrypt the message.
  withWebSockets [alice1, bob1] $ \[wsAlice, wsBob] -> do
    let sendAndReceive :: (HasCallStack) => ClientIdentity -> ClientIdentity -> WebSocket -> String -> App ()
        sendAndReceive sender receiver receiverWs body = do
          mp <- createApplicationMessage convId sender body
          resp <- postMLSMessage mp.sender mp.message >>= getJSON 201
          n <- awaitMatch isNewMLSMessageNotif receiverWs
          event <- nPayload n
          event %. "qualified_conversation" `shouldMatch` convIdToQidObject convId
          event %. "from" `shouldMatch` mp.sender.user
          event %. "data" `shouldMatch` T.decodeUtf8 (Base64.encode mp.message)
          -- The sender and recipient must store the same message timestamp
          -- for reply quote verification to succeed.
          event %. "time" `shouldMatch` (resp %. "time")
          void $ mlsCliConsume convId suite receiver mp.message
    sendAndReceive alice1 bob1 wsBob "hello from alice"
    sendAndReceive bob1 alice1 wsAlice "hello from bob"

  for_ [alice, bob] $ \user ->
    bindResponse (getConversation user (convIdToQidObject convId)) $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "protocol" `shouldMatch` "mls"
      resp.json %. "epoch" `shouldMatchInt` 1
      resp.json %. "cipher_suite" `shouldMatchInt` suiteCode

-- | Clients can only use the post-quantum suites from API version 20. Before
-- that, they are rejected as unknown.
testPQCiphersuitesNeedV20 :: (HasCallStack) => App ()
testPQCiphersuitesNeedV20 = do
  let suite = Ciphersuite "0x0010"
      assertUnknownSuite :: (HasCallStack) => Response -> App ()
      assertUnknownSuite resp = do
        resp.status `shouldMatchInt` 400
        resp.json %. "label" `shouldMatch` "mls-protocol-error"
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob]
  (kp, kpRef) <- generateKeyPackage bob1 suite

  withAPIVersion 19 $ do
    bindResponse (uploadKeyPackages bob1 [kp]) assertUnknownSuite
    bindResponse (countKeyPackages suite bob1) assertUnknownSuite
    bindResponse (claimKeyPackages suite alice1 bob) assertUnknownSuite
    -- An empty list fails body validation before the suite check.
    bindResponse (deleteKeyPackages suite bob1 [kpRef]) assertUnknownSuite

  bindResponse (uploadKeyPackages bob1 [kp]) $ \resp ->
    resp.status `shouldMatchInt` 201

  -- A rejected replace must not delete the existing key packages.
  (kp2, _) <- generateKeyPackage bob1 suite
  withAPIVersion 19
    $ bindResponse (replaceKeyPackages bob1 [suite] [kp2]) assertUnknownSuite
  bindResponse (countKeyPackages suite bob1) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "count" `shouldMatchInt` 1

  convId <- createNewGroup suite alice1
  commit <- createPendingProposalCommit convId alice1
  withAPIVersion 19
    $ bindResponse (postMLSCommitBundle commit.sender (mkBundle commit)) assertUnknownSuite
  void $ sendAndConsumeCommitBundle commit

-- | The private-use codepoints that unreleased builds used for the
-- post-quantum suites are read as the matching draft-07 suites.
testLegacyPQCiphersuiteConfig :: (HasCallStack) => App ()
testLegacyPQCiphersuiteConfig = do
  (owner, tid, _) <- createTeam OwnDomain 1
  let config =
        object
          [ "status" .= "enabled",
            "config"
              .= object
                [ "protocolToggleUsers" .= ([] :: [String]),
                  "defaultProtocol" .= "mls",
                  "supportedProtocols" .= ["proteus", "mls"],
                  "allowedCipherSuites" .= ([2, 0xF001, 0xF00B] :: [Int]),
                  "defaultCipherSuite" .= (0xF001 :: Int)
                ]
          ]
  setTeamFeatureConfig owner tid "mls" config >>= assertSuccess
  bindResponse (getTeamFeature owner tid "mls") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "config.allowedCipherSuites" `shouldMatch` ([2, 0x0010, 0x0022] :: [Int])
    resp.json %. "config.defaultCipherSuite" `shouldMatchInt` 0x0010

testRemoteAddUser :: (HasCallStack) => App ()
testRemoteAddUser = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OtherDomain, OwnDomain]
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  traverse_ (uploadNewKeyPackage def) [bob1, charlie1]
  conv <- createNewGroup def alice1
  void $ createAddCommit alice1 conv [bob] >>= sendAndConsumeCommitBundle
  bindResponse (updateConversationMember alice1 (convIdToQidObject conv) bob "wire_admin") $ \resp ->
    resp.status `shouldMatchInt` 200

  mp <- createAddCommit bob1 conv [charlie]
  -- Support for remote admins is not implemeted yet, but this shows that add
  -- proposal is being applied action
  bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 422
    resp.json %. "label" `shouldMatch` "federation-not-implemented"

testClientRemovedBeforeMLSProposal :: (HasCallStack) => App ()
testClientRemovedBeforeMLSProposal = do
  alice <- randomUser OwnDomain def
  [alice1, alice2] <- traverse (createMLSClient def) [alice, alice]
  void $ uploadNewKeyPackage def alice2
  conv <- createNewGroup def alice1
  void $ createAddCommit alice1 conv [alice] >>= sendAndConsumeCommitBundle

  withWebSocket alice2 $ \ws -> do
    void $ deleteClient alice1 alice2.client >>= getBody 200
    let relevant n = isUserClientRemoveNotif n ||~ isNewMLSMessageNotif n
    [removed, proposal] <- awaitNMatches 2 relevant ws
    nPayload removed %. "type" `shouldMatch` "user.client-remove"
    nPayload removed %. "client.id" `shouldMatch` alice2.client
    nPayload proposal %. "type" `shouldMatch` "conversation.mls-message-add"
    nPayload proposal %. "qualified_conversation" `shouldMatch` convIdToQidObject conv

testRemoteRemoveClient :: (HasCallStack) => Ciphersuite -> App ()
testRemoteRemoveClient suite = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OtherDomain]
  [alice1, bob1] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob]
  void $ uploadNewKeyPackage suite bob1
  conv <- createNewGroup suite alice1
  void $ createAddCommit alice1 conv [bob] >>= sendAndConsumeCommitBundle

  withWebSocket alice $ \wsAlice -> do
    void $ deleteClient bob bob1.client >>= getBody 200
    let predicate n = nPayload n %. "type" `isEqual` "conversation.mls-message-add"
    n <- awaitMatch predicate wsAlice
    shouldMatch (nPayload n %. "qualified_conversation") (convIdToQidObject conv)
    shouldMatch (nPayload n %. "from") (objId bob)

    mlsMsg <- asByteString (nPayload n %. "data")

    -- Checks that the remove proposal is consumable by alice
    void $ mlsCliConsume conv suite alice1 mlsMsg
    -- This doesn't work because `sendAndConsumeCommitBundle` doesn't like
    -- remove proposals from the backend. We should fix that in future.
    -- void $ createPendingProposalCommit alice1 >>= sendAndConsumeCommitBundle

    parsedMsg <- showMessage suite alice1 mlsMsg
    let leafIndexBob = 1
    parsedMsg %. "message.content.body.Proposal.Remove.removed" `shouldMatchInt` leafIndexBob
    parsedMsg %. "message.content.sender.External" `shouldMatchInt` 0

testRemoteRemoveCreatorClient :: (HasCallStack) => Ciphersuite -> App ()
testRemoteRemoveCreatorClient suite = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OtherDomain]
  [alice1, bob1] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob]
  void $ uploadNewKeyPackage suite bob1
  conv <- createNewGroup suite alice1
  void $ createAddCommit alice1 conv [bob] >>= sendAndConsumeCommitBundle

  withWebSocket bob $ \wsBob -> do
    void $ deleteClient alice alice1.client >>= getBody 200
    let predicate n = nPayload n %. "type" `isEqual` "conversation.mls-message-add"
    n <- awaitMatch predicate wsBob
    shouldMatch (nPayload n %. "qualified_conversation") (convIdToQidObject conv)
    shouldMatch (nPayload n %. "from") (objId alice)

    mlsMsg <- asByteString (nPayload n %. "data")

    -- Checks that the remove proposal is consumable by alice
    void $ mlsCliConsume conv suite alice1 mlsMsg
    -- This doesn't work because `sendAndConsumeCommitBundle` doesn't like
    -- remove proposals from the backend. We should fix that in future.
    -- void $ createPendingProposalCommit alice1 >>= sendAndConsumeCommitBundle

    parsedMsg <- showMessage suite alice1 mlsMsg
    let leafIndexAlice = 0
    parsedMsg %. "message.content.body.Proposal.Remove.removed" `shouldMatchInt` leafIndexAlice
    parsedMsg %. "message.content.sender.External" `shouldMatchInt` 0

testCreateSubConv :: (HasCallStack) => Ciphersuite -> App ()
testCreateSubConv suite = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  aliceClients@(alice1 : _) <- replicateM 5 $ createMLSClient def {ciphersuites = [suite]} alice
  replicateM_ 3 $ traverse_ (uploadNewKeyPackage suite) aliceClients
  [bob1, bob2] <- replicateM 2 $ createMLSClient def {ciphersuites = [suite]} bob
  replicateM_ 3 $ traverse_ (uploadNewKeyPackage suite) [bob1, bob2]
  convId <- createNewGroup suite alice1
  void $ createAddCommit alice1 convId [alice, bob] >>= sendAndConsumeCommitBundle
  createSubConv suite convId alice1 "conference"

testCreateSubConvProteus :: App ()
testCreateSubConvProteus = do
  alice <- randomUser OwnDomain def
  conv <- bindResponse (postConversation alice defProteus) $ \resp -> do
    resp.status `shouldMatchInt` 201
    objConvId resp.json
  bindResponse (getSubConversation alice conv "conference") $ \resp ->
    resp.status `shouldMatchInt` 404

testSelfConversation :: Version5 -> App ()
testSelfConversation v = withVersion5 v $ do
  alice <- randomUser OwnDomain def
  creator : others <- traverse (createMLSClient def) (replicate 3 alice)
  traverse_ (uploadNewKeyPackage def) others
  (_, conv) <- createSelfGroup def creator
  convId <- objConvId conv
  conv %. "epoch" `shouldMatchInt` 0
  case v of
    Version5 -> conv %. "cipher_suite" `shouldMatchInt` 1
    NoVersion5 -> assertFieldMissing conv "cipher_suite"

  void $ createAddCommit creator convId [alice] >>= sendAndConsumeCommitBundle

  newClient <- createMLSClient def alice
  void $ uploadNewKeyPackage def newClient
  void $ createExternalCommit convId newClient Nothing >>= sendAndConsumeCommitBundle

-- | FUTUREWORK: Don't allow partial adds, not even in the first commit
testFirstCommitAllowsPartialAdds :: (HasCallStack) => App ()
testFirstCommitAllowsPartialAdds = do
  alice <- randomUser OwnDomain def

  [alice1, alice2, alice3] <- traverse (createMLSClient def) [alice, alice, alice]
  traverse_ (uploadNewKeyPackage def) [alice1, alice2, alice2, alice3, alice3]

  convId <- createNewGroup def alice1

  bundle <- claimKeyPackages def alice1 alice >>= getJSON 200
  kps <- unbundleKeyPackages bundle

  -- first commit only adds kp for alice2 (not alice2 and alice3)
  mp <- createAddCommitWithKeyPackages alice1 convId (filter ((== alice2) . fst) kps) Nothing
  bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "mls-client-mismatch"

-- @SF.Separation @TSFI.RESTfulAPI @S2
--
-- This test verifies that the server rejects a commit containing add proposals
-- that only add a proper subset of the set of clients of a user.
testAddUserPartial :: (HasCallStack) => App ()
testAddUserPartial = do
  [alice, bob, charlie] <- createAndConnectUsers (replicate 3 OwnDomain)

  -- Bob has 3 clients, Charlie has 2
  alice1 <- createMLSClient def alice
  bobClients@[_bob1, _bob2, bob3] <- replicateM 3 (createMLSClient def bob)
  charlieClients <- replicateM 2 (createMLSClient def charlie)

  -- Only the first 2 clients of Bob's have uploaded key packages
  traverse_ (uploadNewKeyPackage def) (take 2 bobClients <> charlieClients)

  -- alice adds bob's first 2 clients
  convId <- createNewGroup def alice1

  -- alice sends a commit now, and should get a conflict error
  kps <- fmap concat . for [bob, charlie] $ \user -> do
    bundle <- claimKeyPackages def alice1 user >>= getJSON 200
    unbundleKeyPackages bundle
  mp <- createAddCommitWithKeyPackages alice1 convId kps Nothing

  -- before alice can commit, bob3 uploads a key package
  void $ uploadNewKeyPackage def bob3

  err <- postMLSCommitBundle mp.sender (mkBundle mp) >>= getJSON 409
  err %. "label" `shouldMatch` "mls-client-mismatch"

-- @END

testRejectUnregisteredClientOfExistingUser :: (HasCallStack) => Domain -> App ()
testRejectUnregisteredClientOfExistingUser bobDomain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, bobDomain]
  alice1 <- createMLSClient def alice
  bob1 <- createMLSClient def bob
  void $ uploadNewKeyPackage def bob1

  -- First add Bob as a member with a registered client.
  convId <- createNewGroup def alice1
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  -- This client claims Bob's identity but has never been registered in Brig.
  ghostBob <- createFakeMLSClient bob
  (ghostKeyPackage, _) <- generateKeyPackage ghostBob def
  commit <- createAddCommitWithKeyPackages alice1 convId [(ghostBob, ghostKeyPackage)] Nothing

  postMLSCommitBundle commit.sender (mkBundle commit) `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "mls-client-mismatch"

testRejectUnregisteredClientOfNewUser :: (HasCallStack) => Domain -> App ()
testRejectUnregisteredClientOfNewUser bobDomain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, bobDomain]
  alice1 <- createMLSClient def alice
  convId <- createNewGroup def alice1

  -- This client claims Bob's identity but has never been registered in Brig.
  ghostBob <- createFakeMLSClient bob
  (ghostKeyPackage, _) <- generateKeyPackage ghostBob def
  commit <- createAddCommitWithKeyPackages alice1 convId [(ghostBob, ghostKeyPackage)] Nothing

  postMLSCommitBundle commit.sender (mkBundle commit) `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "mls-client-mismatch"

testAddClientSignatureKeyValidationExistingUser :: (HasCallStack) => Domain -> App ()
testAddClientSignatureKeyValidationExistingUser bobDomain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, bobDomain]
  aliceMLSC <- createMLSClient def alice
  bobMLSC <- createMLSClient def bob
  void $ uploadNewKeyPackage def bobMLSC
  bobWireC <- createWireClient bob def

  convId <- createNewGroup def aliceMLSC
  void $ createAddCommit aliceMLSC convId [bob] >>= sendAndConsumeCommitBundle

  (bobWireKP, _) <- generateKeyPackage bobWireC def
  commit <- createAddCommitWithKeyPackages aliceMLSC convId [(bobWireC, bobWireKP)] Nothing

  postMLSCommitBundle commit.sender (mkBundle commit) `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "mls-identity-mismatch"

testAddClientSignatureKeyValidationNewUser :: (HasCallStack) => Domain -> App ()
testAddClientSignatureKeyValidationNewUser bobDomain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, bobDomain]
  aliceMLSC <- createMLSClient def alice
  bobWireC <- createWireClient bob def
  convId <- createNewGroup def aliceMLSC

  (bobWireKP, _) <- generateKeyPackage bobWireC def
  commit <- createAddCommitWithKeyPackages aliceMLSC convId [(bobWireC, bobWireKP)] Nothing

  postMLSCommitBundle commit.sender (mkBundle commit) `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "mls-identity-mismatch"

testAddClientSignatureKeyValidationMixed :: (HasCallStack) => Domain -> App ()
testAddClientSignatureKeyValidationMixed bobDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  bob <- randomUser bobDomain def
  connectUsers [alice, bob]
  mixedConvId <- createMixedConversation alice tid bob

  aliceMLSC <- createMLSClient def alice
  bobWireC <- createWireClient bob def
  createGroup def aliceMLSC mixedConvId

  (bobWireKP, _) <- generateKeyPackage bobWireC def
  commit <- createAddCommitWithKeyPackages aliceMLSC mixedConvId [(bobWireC, bobWireKP)] Nothing

  postMLSCommitBundle commit.sender (mkBundle commit) `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "mls-identity-mismatch"

testRejectUnregisteredClientMixed :: (HasCallStack) => Domain -> App ()
testRejectUnregisteredClientMixed bobDomain = do
  (alice, tid, _) <- createTeam OwnDomain 1
  bob <- randomUser bobDomain def
  connectUsers [alice, bob]
  mixedConvId <- createMixedConversation alice tid bob

  aliceMLSC <- createMLSClient def alice
  createGroup def aliceMLSC mixedConvId

  -- This client claims Bob's identity but has never been registered in Brig.
  ghostBob <- createFakeMLSClient bob
  (ghostKeyPackage, _) <- generateKeyPackage ghostBob def
  commit <- createAddCommitWithKeyPackages aliceMLSC mixedConvId [(ghostBob, ghostKeyPackage)] Nothing

  postMLSCommitBundle commit.sender (mkBundle commit) `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "mls-client-mismatch"

testExternalAddProposal :: (HasCallStack) => Domain -> App ()
testExternalAddProposal bobDomain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, bobDomain]
  [aliceMLSC, bobMLSC] <- traverse (createMLSClient def) [alice, bob]
  void $ uploadNewKeyPackage def bobMLSC
  convId <- createNewGroup def aliceMLSC
  void $ createAddCommit aliceMLSC convId [bob] >>= sendAndConsumeCommitBundle

  bobJoiningMLSC <- createMLSClient def bob
  void $ createExternalAddProposal convId bobJoiningMLSC >>= sendAndConsumeMessage
  void $ createPendingProposalCommit convId aliceMLSC >>= sendAndConsumeCommitBundle

-- | An external proposal that cannot be committed must not block the group.
testExternalAddProposalUncommittable :: (HasCallStack) => Domain -> App ()
testExternalAddProposalUncommittable bobDomain = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, bobDomain, OwnDomain]
  [aliceMLSC, bobMLSC, charlieMLSC] <- traverse (createMLSClient def) [alice, bob, charlie]
  traverse_ (uploadNewKeyPackage def) [bobMLSC, charlieMLSC]
  convId <- createNewGroup def aliceMLSC
  void $ createAddCommit aliceMLSC convId [bob] >>= sendAndConsumeCommitBundle

  -- a client without a registered signature key
  bobWireC <- createWireClient bob def
  proposalWithoutKey <- createExternalAddProposal convId bobWireC
  bindResponse (postMLSMessage bobWireC proposalWithoutKey.message) $ \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "mls-identity-mismatch"

  -- a client that is already in the group
  duplicateProposal <- createExternalAddProposal convId bobMLSC
  bindResponse (postMLSMessage bobMLSC duplicateProposal.message) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"

  -- internal commits still go through
  void $ createAddCommit aliceMLSC convId [charlie] >>= sendAndConsumeCommitBundle

-- | Create a Proteus team conversation with the given member and switch it to the
-- mixed protocol. The conversation is fetched again after the switch, because
-- only then does its ID include the MLS group ID, which 'createGroup' needs.
createMixedConversation ::
  (HasCallStack, MakesValue owner) =>
  owner ->
  String ->
  Value ->
  App ConvId
createMixedConversation owner tid otherUser = do
  proteusConvId <-
    postConversation owner defProteus {qualifiedUsers = [otherUser], team = Just tid}
      >>= getJSON 201
      >>= objConvId
  putConversationProtocol owner proteusConvId "mixed" >>= assertStatus 200
  getConversation owner (convIdToQidObject proteusConvId) >>= getJSON 200 >>= objConvId

-- | Create an MLS client whose identity claims to belong to the given user,
-- but which is not registered in Brig.
createFakeMLSClient :: (MakesValue u, HasCallStack) => u -> App ClientIdentity
createFakeMLSClient u = do
  (domain, user) <- objQid u
  client <- randomClientId
  pure ClientIdentity {domain, user, client}

-- | admin removes user from a conversation but doesn't list all clients
testRemoveClientsIncomplete :: (HasCallStack) => App ()
testRemoveClientsIncomplete = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]

  [alice1, bob1, bob2] <- traverse (createMLSClient def) [alice, bob, bob]
  traverse_ (uploadNewKeyPackage def) [bob1, bob2]
  convId <- createNewGroup def alice1
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
  mp <- createRemoveCommit alice1 convId [bob1]

  err <- postMLSCommitBundle mp.sender (mkBundle mp) >>= getJSON 409
  err %. "label" `shouldMatch` "mls-client-mismatch"

testAdminRemovesUserFromConv :: (HasCallStack) => Ciphersuite -> App ()
testAdminRemovesUserFromConv suite = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1, bob2] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob, bob]

  void $ createWireClient bob def
  traverse_ (uploadNewKeyPackage suite) [bob1, bob2]
  convId <- createNewGroup suite alice1
  let Just gid = convId.groupId
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
  events <- createRemoveCommit alice1 convId [bob1, bob2] >>= sendAndConsumeCommitBundle

  do
    event <- assertOne =<< asList (events %. "events")
    event %. "qualified_conversation" `shouldMatch` convIdToQidObject convId
    event %. "type" `shouldMatch` "conversation.member-leave"
    event %. "from" `shouldMatch` objId alice
    members <- event %. "data" %. "qualified_user_ids" & asList
    bobQid <- bob %. "qualified_id"
    shouldMatch members [bobQid]

  do
    convs <- getAllConvs bob
    convIds <- traverse objConvId convs
    clients <- bindResponse (getGroupClients alice gid) $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "client_ids" & asList
    void $ assertOne clients
    assertBool
      "bob is not longer part of conversation after the commit"
      (convId `notElem` convIds)

testLocalWelcome :: (HasCallStack) => App ()
testLocalWelcome = do
  users@[alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]

  [alice1, bob1] <- traverse (createMLSClient def) users

  void $ uploadNewKeyPackage def bob1

  convId <- createNewGroup def alice1

  commit <- createAddCommit alice1 convId [bob]
  Just welcome <- pure commit.welcome

  es <- withWebSocket bob1 $ \wsBob -> do
    es <- sendAndConsumeCommitBundle commit
    let isWelcome n = nPayload n %. "type" `isEqual` "conversation.mls-welcome"

    n <- awaitMatch isWelcome wsBob

    shouldMatch (nPayload n %. "qualified_conversation") (convIdToQidObject convId)
    shouldMatch (nPayload n %. "from") (objId alice)
    shouldMatch (nPayload n %. "data") (B8.unpack (Base64.encode welcome))
    pure es

  event <- assertOne =<< asList (es %. "events")
  event %. "type" `shouldMatch` "conversation.member-join"
  event %. "qualified_conversation" `shouldMatch` convIdToQidObject convId
  addedUser <- (event %. "data.users") >>= asList >>= assertOne
  objQid addedUser `shouldMatch` objQid bob

testStaleCommit :: (HasCallStack) => App ()
testStaleCommit = do
  (alice : users) <- createAndConnectUsers (replicate 5 OwnDomain)
  let (users1, users2) = splitAt 2 users

  (alice1 : clients) <- traverse (createMLSClient def) (alice : users)
  traverse_ (uploadNewKeyPackage def) clients
  convId <- createNewGroup def alice1

  gsBackup <- getClientGroupState alice1

  -- add the first batch of users to the conversation
  void $ createAddCommit alice1 convId users1 >>= sendAndConsumeCommitBundle

  -- now roll back alice1 and try to add the second batch of users
  setClientGroupState alice1 gsBackup

  mp <- createAddCommit alice1 convId users2
  bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 409
    resp.json %. "label" `shouldMatch` "mls-stale-message"

testBareProposalRejected :: (HasCallStack) => App ()
testBareProposalRejected = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  convId <- createNewGroup def alice1
  void $ uploadNewKeyPackage def bob1
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  void $ uploadNewKeyPackage def bob1
  [proposal] <- createAddProposals convId alice1 [bob]
  postMLSMessage alice1 proposal.message >>= flip withResponse \resp -> do
    resp.status `shouldMatchInt` 422
    resp.json %. "label" `shouldMatch` "mls-unsupported-message"

testShadowConversation :: (HasCallStack) => App ()
testShadowConversation = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  traverse_ (uploadNewKeyPackage def) [alice1, bob1, charlie1]
  convId <- createNewGroup def alice1

  void $ createAddCommit alice1 convId [bob, charlie] >>= sendAndConsumeCommitBundle

  shadowConv <- postConversation charlie1 (defProteus {parent = Just convId.id_}) >>= getJSON 201
  shadowConvId <- objConvId shadowConv

  fetchedConversation <- getConversationInternal charlie1 shadowConvId >>= getJSON 200
  fetchedMembers <- fetchedConversation %. "members"
  let extractId x = x %. "qualified_id"
  fetchedOtherMembers <- fetchedMembers %. "others" & asList
  fetchedOtherMemberIds <- traverse extractId fetchedOtherMembers
  expectedMemberIds <- traverse extractId [alice, bob, charlie]
  sort (nub fetchedOtherMemberIds) `shouldMatch` sort expectedMemberIds

  extractedCharlieMembership <-
    flip filterM fetchedOtherMembers $ \membership -> do
      membershipId <- membership %. "qualified_id"
      charlieId <- charlie %. "qualified_id"
      pure $ membershipId == charlieId
  charlieMembership <- assertOne extractedCharlieMembership
  charlieMembership %. "conversation_role" `shouldMatch` "wire_admin"

testShadowConversationDenied :: (HasCallStack) => App ()
testShadowConversationDenied = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  traverse_ (uploadNewKeyPackage def) [alice1, bob1]
  convId <- createNewGroup def alice1

  bindResponse (postConversation bob1 (defMLS {parent = Just convId.id_})) $ \resp -> do
    resp.status `shouldMatchInt` 403

-- @SF.Separation @TSFI.RESTfulAPI @S2
--
-- This test verifies that rejected bare proposals do not create pending
-- backend proposals, and that the corresponding membership change succeeds
-- when submitted as a commit.
testCommitNotReferencingAllProposals :: (HasCallStack) => App ()
testCommitNotReferencingAllProposals = do
  [alice, bob] <- createAndConnectUsers (replicate 2 OwnDomain)
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  convId <- createNewGroup def alice1
  void $ uploadNewKeyPackage def bob1
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  groupStateBeforeRemoval <- getClientGroupState alice1
  let isRemoveProposal e = do
        isNewMLSMessageNotif e &&~ do
          msgData <- e %. "payload.0.data" & asByteString
          msg <- showMessage def alice1 msgData
          fieldEquals msg "message.content.body.Proposal.Remove.removed" (1 :: Int)

  withWebSocket alice1 $ \ws -> do
    deleteUser bob
    void $ consumeMessageWithPredicate isRemoveProposal convId def alice1 Nothing ws

  groupStateWithRemovalProposal <- getClientGroupState alice1
  bobUser <- asString $ bob %. "id"
  -- Keep the integration-test conversation model in sync with the backend
  -- deletion. The backend has removed Bob from the Wire conversation and
  -- created a backend remove proposal, but the harness's 'mls.convs' map is
  -- not updated when Alice consumes that proposal. The client MLS group state
  -- still contains Bob's leaf until the commit is applied, so this update is
  -- separate from the 'setClientGroupState' calls below.
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            ( \conv ->
                conv
                  { members = Set.filter (\m -> m.user /= bobUser) conv.members,
                    memberUsers = Set.filter (/= bob1.qualifiedUserId) conv.memberUsers
                  }
            )
            convId
            mls.convs
      }

  -- Restore the state before the backend proposal was consumed and submit a
  -- commit that does not reference it.
  setClientGroupState alice1 groupStateBeforeRemoval
  alice2 <- createMLSClient def alice
  void $ uploadNewKeyPackage def alice2
  commitWithoutRemoval <- createAddCommit alice1 convId [alice]
  bindResponse (postMLSCommitBundle alice1 (mkBundle commitWithoutRemoval)) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-commit-missing-references"
  -- 'createAddCommit' updates the harness optimistically with a pending
  -- welcome recipient, even though the backend rejects this commit because it
  -- omits the pending remove proposal. Clear that bookkeeping before consuming
  -- the valid removal commit; otherwise the harness would wait for a welcome
  -- for a client that was never added.
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust (\conv -> conv {newMembers = mempty}) convId mls.convs
      }

  -- Restore the state containing the backend proposal and submit the commit
  -- generated from it.
  setClientGroupState alice1 groupStateWithRemovalProposal
  void $ createPendingProposalCommit convId alice1 >>= sendAndConsumeCommitBundle

-- @END

testUnsupportedCiphersuite :: (HasCallStack) => App ()
testUnsupportedCiphersuite = do
  let suite = (Ciphersuite "0x0003")
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [suite]} alice
  convId <- createNewGroup suite alice1

  mp <- createPendingProposalCommit convId alice1

  bindResponse (postMLSCommitBundle alice1 (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"

testBackendRemoveProposal :: (HasCallStack) => AnyCiphersuite -> Domain -> App ()
testBackendRemoveProposal (AnyCiphersuite suite) domain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, domain]
  (alice1 : bobClients) <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob, bob]
  traverse_ (uploadNewKeyPackage suite) bobClients
  convId <- createNewGroup suite alice1

  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  let isRemoveProposalFor :: Int -> Value -> App Bool
      isRemoveProposalFor index e =
        isNewMLSMessageNotif e &&~ do
          msgData <- e %. "payload.0.data" & asByteString
          msg <- showMessage suite alice1 msgData
          fieldEquals msg "message.content.body.Proposal.Remove.removed" index

  withWebSocket alice1 \ws -> do
    deleteUser bob
    for_ (zip [1 ..] bobClients) \(index, _) -> do
      void $ consumeMessageWithPredicate (isRemoveProposalFor index) convId suite alice1 Nothing ws

  bobUser <- asString $ bob %. "id"
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            ( \conv ->
                conv
                  { members = Set.filter (\m -> m.user /= bobUser) conv.members,
                    memberUsers = Set.filter (\quid -> quid /= (head bobClients).qualifiedUserId) conv.memberUsers
                  }
            )
            convId
            mls.convs
      }

  -- alice commits the external proposals
  r <- createPendingProposalCommit convId alice1 >>= sendAndConsumeCommitBundle
  shouldBeEmpty $ r %. "events"

-- | Regression coverage for the conversation-enumeration order in
-- 'Galley.API.Internal.rmUser'. On user deletion, @leaveTeams@ runs before
-- @goConvPages@ and strips the deleted user from every team conversation via
-- 'deleteUserFromTeamConversations'. Before this fix, that path had no MLS step. Both that removal
-- and the subsequent conversation enumeration go through the
-- @conversation_member@ table, so by the time @leaveLocalConversations@ would
-- call @removeUser@, team conversations are no longer listed.
--
-- The non-team conversation is a control: it proves the deletion ran and that
-- the backend signed a remove proposal in this run, which isolates the
-- team-conversation path as the only difference between the two.
testBackendRemoveProposalTeamConv :: (HasCallStack) => App ()
testBackendRemoveProposalTeamConv = do
  (alice, tid, [bob]) <- createTeam OwnDomain 2
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  replicateM_ 2 $ uploadNewKeyPackage def bob1

  -- For testing the "remove from conv because team member has been terminated" path.
  teamConvId <- createNewGroupWith def alice1 defMLS {team = Just tid}
  void $ createAddCommit alice1 teamConvId [bob] >>= sendAndConsumeCommitBundle

  -- For testing the "remove from conv because personal user chose to leave it" path.
  personalConvId <- createNewGroup def alice1
  void $ createAddCommit alice1 personalConvId [bob] >>= sendAndConsumeCommitBundle

  let leafIndexBob = 1 :: Int
      isBackendRemoveProposalIn :: ConvId -> Value -> App Bool
      isBackendRemoveProposalIn convId n =
        isNewMLSMessageNotif n
          &&~ isNotifConvId convId n
          &&~ do
            msg <- n %. "payload.0.data" & asByteString >>= showMessage def alice1
            fieldEquals msg "message.content.body.Proposal.Remove.removed" leafIndexBob
              &&~ fieldEquals msg "message.content.sender.External" (0 :: Int)

  withWebSocket alice1 $ \ws -> do
    deleteUser bob
    -- team
    void
      $ consumeMessageWithPredicate
        (isBackendRemoveProposalIn teamConvId)
        teamConvId
        def
        alice1
        Nothing
        ws
    -- personal user
    void
      $ consumeMessageWithPredicate
        (isBackendRemoveProposalIn personalConvId)
        personalConvId
        def
        alice1
        Nothing
        ws

  bobUser <- asString $ bob %. "id"
  for_ [personalConvId, teamConvId] $ \convId -> do
    modifyMLSState $ \mls ->
      mls
        { convs =
            Map.adjust
              ( \conv ->
                  conv
                    { members = Set.filter (\m -> m.user /= bobUser) conv.members,
                      memberUsers = Set.filter (/= bob1.qualifiedUserId) conv.memberUsers
                    }
              )
              convId
              mls.convs
        }
    r <- createPendingProposalCommit convId alice1 >>= sendAndConsumeCommitBundle
    shouldBeEmpty $ r %. "events"

testExternalCommitDuplicateClient :: (HasCallStack) => App ()
testExternalCommitDuplicateClient = do
  alice <- randomUser OwnDomain def
  [creator, other] <- traverse (createMLSClient def) (replicate 2 alice)
  (_, conv) <- createSelfGroup def creator
  convId <- objConvId conv
  void $ createAddCommit creator convId [alice] >>= sendAndConsumeCommitBundle

  replicateM_ 2 $ uploadNewKeyPackage def other
  void $ createExternalCommit convId other Nothing >>= sendAndConsumeCommitBundle

  -- reset client state
  setClientGroupState other def

  -- rejoin with the same client without removing the existing leaf node
  mp <- createExternalCommit convId other Nothing
  bindResponse (postMLSCommitBundle other (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"

testExternalCommitSameClient :: (HasCallStack) => App ()
testExternalCommitSameClient = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  traverse_ (uploadNewKeyPackage def) [bob1]
  convId <- createNewGroup def alice1
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  -- The CLI automatically includes a Remove of alice1's old leaf (index 0)
  -- when it finds the same credential in GroupInfo. No separate removal is
  -- needed: that would test joining after removal rather than an atomic re-join.
  mp <- createExternalCommit convId alice1 Nothing
  parsed <- showMessage def alice1 mp.message
  proposals <- parsed %. "message.content.body.Commit.proposals" & asList
  removes <- filterM (\p -> isJust <$> lookupField (p %. "Proposal") "Remove") proposals
  removal <- assertOne removes
  removal %. "Proposal.Remove.removed" `shouldMatchInt` 0
  void $ sendAndConsumeCommitBundle mp

  -- WPB-29648: the member row must have survived the re-join, exactly once,
  -- with the rejoiner's current leaf index.
  gs <- getClientGroupState alice1
  groupData <- assertJust "no MLS group state for alice1" (Map.lookup convId gs.groups)
  members <- readGroupState groupData
  idx <-
    assertJust "rejoined client missing from group state"
      $ listToMaybe [idx | (RegularClient c, idx) <- members, c == alice1]
  rows <- I.getMLSMemberClients alice convId >>= getJSON 200 >>= (%. "member_clients") >>= asList
  idxs <- for rows $ \r -> do
    ci <- r %. "client"
    uid <- ci %. "user_id" & asString
    client <- ci %. "client_id" & asString
    idx' <- r %. "leaf_index" & asIntegral @Word32
    pure (uid, client, idx')
  [idx' | (u, c, idx') <- idxs, u == alice1.user, c == alice1.client] `shouldMatch` [idx]

testInternalCommitDuplicateClient :: (HasCallStack) => App ()
testInternalCommitDuplicateClient = do
  alice <- randomUser OwnDomain def
  [alice1, alice2] <- traverse (createMLSClient def) (replicate 2 alice)
  convId <- createNewGroup def alice1
  void $ createAddCommit alice1 convId [alice] >>= sendAndConsumeCommitBundle
  replicateM_ 2 $ uploadNewKeyPackage def alice2
  void $ createAddCommit alice1 convId [alice] >>= sendAndConsumeCommitBundle

  -- wipe key store
  setClientGroupState alice2 def
  (kp, _) <- generateKeyPackage alice2 def

  -- We cannot upload the new key package at this point, because the
  -- signature key won't match. However, alice1 can still use it to craft an
  -- add proposal.
  mp <- createAddCommitWithKeyPackages alice1 convId [(alice2, kp)] Nothing
  bindResponse (postMLSCommitBundle alice1 (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"

testExternalCommitWrongSignatureKey :: (HasCallStack) => App ()
testExternalCommitWrongSignatureKey = do
  alice <- randomUser OwnDomain def
  [creator, other] <- traverse (createMLSClient def) (replicate 2 alice)
  (_, conv) <- createSelfGroup def creator
  convId <- objConvId conv
  void $ createAddCommit creator convId [alice] >>= sendAndConsumeCommitBundle

  void $ uploadNewKeyPackage def other

  -- reset client state
  setClientGroupState other def

  -- rejoin with another client and a mismatched signature key
  mp <- createExternalCommit convId other Nothing
  bindResponse (postMLSCommitBundle other (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "mls-identity-mismatch"

testInternalCommitWrongSignatureKey :: (HasCallStack) => App ()
testInternalCommitWrongSignatureKey = do
  alice <- randomUser OwnDomain def
  [alice1, alice2] <- traverse (createMLSClient def) (replicate 2 alice)
  convId <- createNewGroup def alice1
  void $ createAddCommit alice1 convId [alice] >>= sendAndConsumeCommitBundle

  -- wipe key store and make a new key package
  setClientGroupState alice2 def
  (kp, _) <- generateKeyPackage alice2 def

  mp <- createAddCommitWithKeyPackages alice1 convId [(alice2, kp)] Nothing
  bindResponse (postMLSCommitBundle alice1 (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "mls-identity-mismatch"

testRemoteAddLegacy :: (HasCallStack) => AnyFedDomain -> App ()
testRemoteAddLegacy domain = do
  when (unFedDomain domain > 0) $ do
    let suite = Ciphersuite "0x0001"
    alice <- randomUser OwnDomain def
    bob <- randomUser domain def
    connectTwoUsers alice bob

    [alice1, bob1] <- traverse (createMLSClient def {ciphersuites = [suite]}) [alice, bob]
    void $ uploadNewKeyPackage suite bob1
    convId <- createNewGroup suite alice1
    void $ createAddCommit alice1 convId [alice, bob] >>= sendAndConsumeCommitBundle

testInvalidLeafNodeSignature :: (HasCallStack) => App ()
testInvalidLeafNodeSignature = do
  alice <- randomUser OwnDomain def
  [creator, other] <- traverse (createMLSClient def) (replicate 2 alice)
  (_, conv) <- createSelfGroup def creator
  convId <- objConvId conv
  void $ createAddCommit creator convId [alice] >>= sendAndConsumeCommitBundle

  void $ uploadNewKeyPackage def other

  mp <- createExternalCommit convId other Nothing
  bindResponse (postMLSCommitBundle other (mkBundle mp {message = makeSignatureCorrupt mp.message})) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-invalid-leaf-node-signature"
  where
    -- This is a hack to make the signature invalid.
    -- It works as long as the format of the MLS message does not change
    -- in any way that changes the offset of the signature.
    -- If this test ever starts flaking, we should consider
    -- factoring the MLS code out of wire-api into a separate shared package
    -- and use it in this test to invalidate the signature.
    makeSignatureCorrupt :: ByteString -> ByteString
    makeSignatureCorrupt bs = case B.splitAt 0xb0 bs of
      (left, right) -> case B.uncons right of
        Just (h, t) -> left <> B.singleton (h `xor` 0x01) <> t
        Nothing -> bs

testGroupInfoMismatch :: (HasCallStack) => App ()
testGroupInfoMismatch = do
  mls <-
    defAllFeatures
      %. "mls.config"
      >>= setField "groupInfoDiagnostics" True
  withModifiedBackend
    ( def
        { galleyCfg =
            setField "settings.checkGroupInfo" True
              >=> setField
                "settings.featureFlags.mls.defaults"
                ( object
                    [ "status" .= "enabled",
                      "lockStatus" .= "unlocked",
                      "config" .= mls
                    ]
                )
        }
    )
    $ \domain -> do
      (alice, tid, [bob, charlie]) <- createTeam domain 3
      [alice1, bob1, bob2, charlie1] <- traverse (createMLSClient def) [alice, bob, bob, charlie]
      traverse_ (uploadNewKeyPackage def) [bob1, charlie1]

      conv <- postConversation alice1 defMLS {team = Just tid} >>= getJSON 201
      convId <- objConvId conv
      createGroup def alice1 convId

      mp1 <- createAddCommit alice1 convId [bob]
      void $ sendAndConsumeCommitBundle mp1

      -- attempt a commit with an old group info
      mp2 <- createAddCommit alice1 convId [charlie]
      bindResponse (postMLSCommitBundle mp2.sender (mkBundle mp2 {groupInfo = mp1.groupInfo}))
        $ \resp -> do
          resp.status `shouldMatchInt` 400
          resp.json %. "conv_id" `shouldMatch` (convId %. "id")
          resp.json %. "group_id" `shouldMatch` (convId %. "group_id")
          resp.json %. "domain" `shouldMatch` domain
          clients <- resp.json %. "clients" & asList
          length clients `shouldMatchInt` 3
          resp.json %. "commit" `shouldMatchBase64` mp2.message
          resp.json %. "group_info" `shouldMatchBase64` (fromJust mp1.groupInfo)
          resp.json %. "code" `shouldMatchInt` 400
          resp.json %. "label" `shouldMatch` "inconsistent-group-state"
          resp.json %. "message" `shouldMatch` "Submitted group info is inconsistent with the backend group state"

      -- check that epoch is still 1
      bindResponse (getConversation alice convId) $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "epoch" `shouldMatchInt` 1

      -- attempt an external commit with an old group info
      void $ uploadNewKeyPackage def bob2
      mp3 <- createExternalCommit convId bob2 Nothing
      let bundle = mkBundle mp3 {groupInfo = mp1.groupInfo}
      bindResponse (postMLSCommitBundle bob2 bundle)
        $ \resp -> do
          resp.status `shouldMatchInt` 400
          resp.json %. "conv_id" `shouldMatch` (convId %. "id")
          resp.json %. "group_id" `shouldMatch` (convId %. "group_id")
          resp.json %. "domain" `shouldMatch` domain
          clients <- resp.json %. "clients" & asList
          length clients `shouldMatchInt` 3
          resp.json %. "commit" `shouldMatchBase64` mp3.message
          resp.json %. "group_info" `shouldMatchBase64` (fromJust mp1.groupInfo)
          resp.json %. "code" `shouldMatchInt` 400
          resp.json %. "label" `shouldMatch` "inconsistent-group-state"
          resp.json %. "message" `shouldMatch` "Submitted group info is inconsistent with the backend group state"

      -- check that epoch is still 1
      bindResponse (getConversation alice convId) $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "epoch" `shouldMatchInt` 1

testGroupInfoCheckDisabled :: (HasCallStack) => App ()
testGroupInfoCheckDisabled = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  traverse_ (uploadNewKeyPackage def) [bob1, charlie1]
  conv <- createNewGroup def alice1

  mp1 <- createAddCommit alice1 conv [bob]
  void $ sendAndConsumeCommitBundle mp1

  -- attempt a commit with an old group info
  mp2 <- createAddCommit alice1 conv [charlie]
  bindResponse (postMLSCommitBundle mp2.sender (mkBundle mp2 {groupInfo = mp1.groupInfo}))
    $ \resp -> do
      resp.status `shouldMatchInt` 201

testGroupInfoAlreadyBroken :: (HasCallStack) => App ()
testGroupInfoAlreadyBroken = do
  withModifiedBackend
    ( def
        { galleyCfg =
            setField "settings.checkGroupInfo" True
        }
    )
    $ \domain -> do
      (alice, tid, [bob, charlie, dee]) <- createTeam domain 4
      [alice1, bob1, charlie1, dee1] <- traverse (createMLSClient def) [alice, bob, charlie, dee]
      traverse_ (uploadNewKeyPackage def) [bob1, charlie1, dee1]

      conv <- postConversation alice1 defMLS {team = Just tid} >>= getJSON 201
      convId <- objConvId conv
      createGroup def alice1 convId

      -- add bob normally
      mp1 <- createAddCommit alice1 convId [bob]
      void $ sendAndConsumeCommitBundle mp1

      -- make a commit with an old group info
      mp2 <- createAddCommit alice1 convId [charlie]
      void $ sendAndConsumeCommitBundle mp2 {groupInfo = mp1.groupInfo}

      -- enable feature
      do
        I.setTeamFeatureLockStatus alice tid "mls" "unlocked"
        mls <-
          defAllFeatures
            %. "mls.config"
            >>= setField "groupInfoDiagnostics" True
        let feat = object ["status" .= "enabled", "config" .= mls]
        void $ setTeamFeatureConfig alice tid "mls" feat >>= getJSON 200

      -- make another commit with an old group info
      -- the group was already broken previously, so this should be accepted
      mp3 <- createAddCommit alice1 convId [dee]
      void $ sendAndConsumeCommitBundle mp3 {groupInfo = mp1.groupInfo}

testAddUsersDirectlyShouldFail :: (HasCallStack) => App ()
testAddUsersDirectlyShouldFail = do
  [alice, bob] <- replicateM 2 $ randomUser OwnDomain def
  conv <- postConversation alice defMLS >>= getJSON 201
  addMembers alice conv def {users = [bob]} `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "invalid-op"

testGroupIdParseError :: (HasCallStack) => App ()
testGroupIdParseError = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  void $ uploadNewKeyPackage def bob1
  conv <- postConversation alice1 defMLS >>= getJSON 201
  convId0 <- objConvId conv

  -- break group ID
  let convId = convId0 {groupId = fmap (\gid -> "k" <> tail gid) convId0.groupId} :: ConvId

  createGroup def alice1 convId

  mp <- createAddCommit alice1 convId [alice, bob]
  bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"
    msg <- resp.json %. "message" & asString
    assertBool "unexpected error message" $ "Could not parse group ID:" `isPrefixOf` msg

testFederatedRemove :: (HasCallStack) => App ()
testFederatedRemove = do
  [alice, amy, bob] <- createAndConnectUsers [OwnDomain, OwnDomain, OtherDomain]
  [alice1, amy1, bob1] <- traverse (createMLSClient def) [alice, amy, bob]
  traverse_ (uploadNewKeyPackage def) [amy1, bob1]
  convId <- createNewGroup def alice1

  void $ createAddCommit alice1 convId [amy, bob] >>= sendAndConsumeCommitBundle
  void $ createRemoveCommit alice1 convId [amy1, bob1] >>= sendAndConsumeCommitBundle
