-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2023 Wire Swiss GmbH <opensource@wire.com>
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

module Test.MLS.Unreachable where

import API.Brig (claimKeyPackages)
import API.Galley
import Control.Monad.Codensity
import Control.Monad.Reader
import MLS.Util
import Notifications
import SetupHelpers
import Test.MLS (createFakeMLSClient)
import Testlib.Prelude
import Testlib.ResourcePool

testAddUsersSomeReachable :: (HasCallStack) => App ()
testAddUsersSomeReachable = do
  (addCommit, d) <- startDynamicBackends [mempty] $ \[thirdDomain] -> do
    ownDomain <- make OwnDomain & asString
    otherDomain <- make OtherDomain & asString
    [alice, bob, charlie] <- createAndConnectUsers [ownDomain, otherDomain, thirdDomain]

    [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
    traverse_ (uploadNewKeyPackage def) [bob1, charlie1]
    convId <- createNewGroup def alice1
    void $ withWebSocket bob $ \ws -> do
      void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
      awaitMatch isMemberJoinNotif ws
    mp <- createAddCommit alice1 convId [charlie]
    pure (mp, thirdDomain)

  -- try adding Charlie now that his backend is unreachable
  bindResponse (postMLSCommitBundle addCommit.sender (mkBundle addCommit)) $ \resp -> do
    resp.status `shouldMatchInt` 533
    (resp.json %. "unreachable_backends" & asList) `shouldMatch` [d]

testAddRemoteClientWithUnreachableBackend :: (HasCallStack) => App ()
testAddRemoteClientWithUnreachableBackend = do
  (commitAll, commitRemoteAndLocal, commitLocalOnly, remoteDomain) <- startDynamicBackends [mempty] $ \[thirdDomain] -> do
    ownDomain <- make OwnDomain & asString
    [alice, bob, charlie] <- createAndConnectUsers [ownDomain, thirdDomain, ownDomain]

    [aliceClient, bobMemberClient, bobNewClient, charlieClient] <-
      traverse (createMLSClient def) [alice, bob, bob, charlie]
    traverse_ (uploadNewKeyPackage def) [bobMemberClient, charlieClient]
    convId <- createNewGroup def aliceClient
    void $ createAddCommit aliceClient convId [bob] >>= sendAndConsumeCommitBundle

    -- Obtain key packages while all backends are still reachable.
    void $ uploadNewKeyPackage def bobNewClient
    bobBundle <- claimKeyPackages def aliceClient bob >>= getJSON 200
    [(_, bobNewKeyPackage)] <- filter ((== bobNewClient) . fst) <$> unbundleKeyPackages bobBundle
    charlieBundle <- claimKeyPackages def aliceClient charlie >>= getJSON 200
    [(_, charlieKeyPackage)] <- filter ((== charlieClient) . fst) <$> unbundleKeyPackages charlieBundle
    ghostBob <- createFakeMLSClient bob
    (ghostKeyPackage, _) <- generateKeyPackage ghostBob def

    -- Each attempted commit advances the local MLS state, so restore it before
    -- constructing the next request that is expected to be rejected.
    groupStateBeforeAdds <- getClientGroupState aliceClient
    commitWithGhost <-
      createAddCommitWithKeyPackages aliceClient convId [(bobNewClient, bobNewKeyPackage), (ghostBob, ghostKeyPackage), (charlieClient, charlieKeyPackage)]
    setClientGroupState aliceClient groupStateBeforeAdds
    commitWithoutGhost <-
      createAddCommitWithKeyPackages aliceClient convId [(bobNewClient, bobNewKeyPackage), (charlieClient, charlieKeyPackage)]
    setClientGroupState aliceClient groupStateBeforeAdds

    commitLocal <- createAddCommitWithKeyPackages aliceClient convId [(charlieClient, charlieKeyPackage)]
    pure (commitWithGhost, commitWithoutGhost, commitLocal, thirdDomain)

  -- Adding a remote client and a local client fails when the remote backend is unreachable.
  bindResponse (postMLSCommitBundle commitAll.sender (mkBundle commitAll)) $ \resp -> do
    resp.status `shouldMatchInt` 533
    resp.json %. "unreachable_backends" `shouldMatchSet` [remoteDomain]

  -- Removing the fabricated client does not help: the remote client still cannot be checked.
  bindResponse (postMLSCommitBundle commitRemoteAndLocal.sender (mkBundle commitRemoteAndLocal)) $ \resp -> do
    resp.status `shouldMatchInt` 533
    resp.json %. "unreachable_backends" `shouldMatchSet` [remoteDomain]

  -- A request containing only a local client does not depend on the unreachable backend.
  postMLSCommitBundle commitLocalOnly.sender (mkBundle commitLocalOnly) >>= assertStatus 201

-- | There is analogous counterpart for Proteus in the 'Test.Conversation' module.
testAddUserWithUnreachableRemoteUsers :: (HasCallStack) => App ()
testAddUserWithUnreachableRemoteUsers = do
  resourcePool <- asks resourcePool
  runCodensity (acquireResources 1 resourcePool) $ \[cDom] -> do
    (alice1, bob, brad, chris, convId) <- runCodensity (startDynamicBackend cDom mempty) $ \_ -> do
      [own, other] <- forM [OwnDomain, OtherDomain] $ asString . make
      [alice, bob, brad, charlie, chris] <-
        createAndConnectUsers [own, other, other, cDom.berDomain, cDom.berDomain]
      [alice1, charlie1, chris1] <-
        traverse (createMLSClient def) [alice, charlie, chris]
      traverse_ (uploadNewKeyPackage def) [charlie1, chris1]
      convId <- createNewGroup def alice1
      void $ withWebSocket charlie $ \ws -> do
        void $ createAddCommit alice1 convId [charlie] >>= sendAndConsumeCommitBundle
        awaitMatch isMemberJoinNotif ws
      pure (alice1, bob, brad, chris, convId)

    [bob1, brad1] <- traverse (createMLSClient def) [bob, brad]
    traverse_ (uploadNewKeyPackage def) [bob1, brad1]

    do
      mp <- createAddCommit alice1 convId [bob]
      bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
        resp.status `shouldMatchInt` 533
        resp.json %. "unreachable_backends" `shouldMatchSet` [cDom.berDomain]

      runCodensity (startDynamicBackend cDom mempty) $ \_ ->
        void $ postMLSCommitBundle mp.sender (mkBundle mp) >>= getBody 201

    do
      mp <- createAddCommit alice1 convId [brad]
      void $ postMLSCommitBundle mp.sender (mkBundle mp) >>= getBody 201

    do
      mp <- runCodensity (startDynamicBackend cDom mempty) $ \_ ->
        createAddCommit alice1 convId [chris]
      bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
        resp.status `shouldMatchInt` 533
        resp.json %. "unreachable_backends" `shouldMatchSet` [cDom.berDomain]

testAddUnreachableUserFromFederatingBackend :: (HasCallStack) => App ()
testAddUnreachableUserFromFederatingBackend = do
  resourcePool <- asks resourcePool
  runCodensity (acquireResources 1 resourcePool) $ \[cDom] -> do
    mp <- runCodensity (startDynamicBackend cDom mempty) $ \_ -> do
      ownDomain <- make OwnDomain & asString
      otherDomain <- make OtherDomain & asString
      [alice, bob, charlie, chad] <-
        createAndConnectUsers [ownDomain, otherDomain, cDom.berDomain, cDom.berDomain]

      [alice1, bob1, charlie1, chad1] <- traverse (createMLSClient def) [alice, bob, charlie, chad]
      traverse_ (uploadNewKeyPackage def) [bob1, charlie1, chad1]
      convId <- createNewGroup def alice1
      withWebSockets [bob, charlie] $ \wss -> do
        void $ createAddCommit alice1 convId [bob, charlie] >>= sendAndConsumeCommitBundle
        forM_ wss $ awaitMatch isMemberJoinNotif
      createAddCommit alice1 convId [chad]

    bindResponse (postMLSCommitBundle mp.sender (mkBundle mp)) $ \resp -> do
      resp.status `shouldMatchInt` 533
      resp.json %. "unreachable_backends" `shouldMatchSet` [cDom.berDomain]

-- | In a mixed-protocol conversation, adding a client of a user whose backend
-- cannot be reached is rejected, as in MLS conversations.
testMixedProtocolAddClientUnreachableBackend :: (HasCallStack) => App ()
testMixedProtocolAddClientUnreachableBackend = do
  (commit, remoteDomain) <- startDynamicBackends [mempty] $ \[thirdDomain] -> do
    (alice, tid, _) <- createTeam OwnDomain 1
    charlie <- randomUser thirdDomain def
    connectUsers [alice, charlie]

    convId <- do
      convId <-
        postConversation alice defProteus {qualifiedUsers = [charlie], team = Just tid}
          >>= getJSON 201
          >>= objConvId

      bindResponse (putConversationProtocol alice convId "mixed") $ \resp -> do
        resp.status `shouldMatchInt` 200

      bindResponse (getConversation alice (convIdToQidObject convId)) $ \resp -> do
        resp.status `shouldMatchInt` 200
        objConvId resp.json

    [alice1, charlie1] <- traverse (createMLSClient def) [alice, charlie]
    createGroup def alice1 convId
    void $ uploadNewKeyPackage def charlie1

    -- Claim the key package while the remote backend is still reachable.
    commit <- createAddCommit alice1 convId [charlie]
    pure (commit, thirdDomain)

  bindResponse (postMLSCommitBundle commit.sender (mkBundle commit)) $ \resp -> do
    resp.status `shouldMatchInt` 533
    resp.json %. "unreachable_backends" `shouldMatchSet` [remoteDomain]
