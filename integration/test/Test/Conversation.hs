{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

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

module Test.Conversation where

import API.Brig
import API.BrigCommon (AddClient (clabel))
import qualified API.BrigInternal as BrigI
import API.Galley
import API.GalleyInternal hiding (getConversation)
import qualified API.GalleyInternal as I
import Control.Applicative
import Control.Concurrent (threadDelay)
import Control.Lens ((.~), (^?!))
import Control.Monad.Codensity
import Control.Monad.Reader
import qualified Data.Aeson as Aeson
import qualified Data.ProtoLens as Proto
import Data.ProtoLens.Labels ()
import qualified Data.Text as T
import GHC.Stack
import MLS.Util
import Notifications
import Numeric.Lens (hex)
import qualified Proto.Otr as Proto
import qualified Proto.Otr_Fields as Proto
import SetupHelpers hiding (deleteUser)
import Test.MLS.History (channelsConfig)
import Testlib.One2One (generateRemoteAndConvIdWithDomain)
import qualified Testlib.PG as PG
import Testlib.Prelude
import Testlib.ResourcePool
import Testlib.VersionedFed

testProteusBulkClientLookupOnPostgres :: (HasCallStack) => App ()
testProteusBulkClientLookupOnPostgres = withModifiedBackend postgresClientIndexOverrides $ \domain -> do
  (alice, teamId, [bob, carol, userWithoutClients]) <- createTeam domain 4
  aliceClient <- addClient alice def >>= getJSON 201 >>= objId
  bobClient <- addClient bob def >>= getJSON 201 >>= objId
  carolClient <- addClient carol def >>= getJSON 201 >>= objId
  bobId <- objId bob
  carolId <- objId carol
  conv <-
    postConversation alice defProteus {team = Just teamId, qualifiedUsers = [bob, carol, userWithoutClients]}
      >>= getJSON 201

  let message =
        Proto.defMessage @Proto.QualifiedNewOtrMessage
          & #sender . Proto.client .~ (aliceClient ^?! hex)
          & #reportAll .~ Proto.defMessage
  -- With no ciphertexts, Galley reports every recipient client it found.
  status <- postProteusMessage alice conv message >>= getJSON 412
  status
    %. "missing"
    `shouldMatch` Aeson.object
      [fromString domain .= Aeson.object [fromString bobId .= [bobClient], fromString carolId .= [carolClient]]]

testPostgresClientIndexSurvivesBrigDeletion :: (HasCallStack) => App ()
testPostgresClientIndexSurvivesBrigDeletion =
  startDynamicBackendsReturnResources [postgresClientIndexOverrides] $ \[backend] -> do
    user <- randomUser backend.berDomain def
    clientId <- addClient user def {clabel = "pending Galley removal"} >>= getJSON 201 >>= objId
    let assertIndex expected = do
          clients <- I.getIndexedClients user >>= getJSON 200
          clients `shouldMatch` (expected :: [String])
    assertIndex [clientId]

    -- Simulate Brig having deleted the client before Galley consumes the event.
    PG.execSql backend (T.pack "DELETE FROM clients WHERE label = 'pending Galley removal'")
    bindResponse (getClient user clientId) $ \response -> response.status `shouldMatchInt` 404
    assertIndex [clientId]

    replicateM_ 2 $ do
      I.removeIndexedClient user clientId >>= assertSuccess
      assertIndex []

postgresClientIndexOverrides :: ServiceOverrides
postgresClientIndexOverrides =
  def
    { brigCfg = postgresClients,
      galleyCfg = postgresClients >=> setField "settings.intraListing" False,
      backgroundWorkerCfg = postgresClients
    }
  where
    postgresClients = setField "postgresMigration.clients" ("postgresql" :: String)

-- FUTUREWORK: what about federation?
testConversationWithAppOwnTeamConvTypeProteus :: (HasCallStack) => App ()
testConversationWithAppOwnTeamConvTypeProteus = do
  (owner, tid, [mem1, mem2]) <- createTeam OwnDomain 3

  let newApp :: NewApp
      newApp =
        def
          { name = "chappie",
            description = "some description of this app",
            category = "ai"
          }
  app <- bindResponse (createApp owner tid newApp) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "user"

  conv <- postConversation mem1 defProteus >>= getJSON 201
  addMembers mem1 conv (def {users = [mem2]}) >>= assertSuccess
  -- apps don't support proteus, but the error only occurs during MLS
  -- handshake by the client.  (the backend could also check protocols
  -- here, but that would require additional database access, so we've
  -- avoided it thus far.)
  -- see also: https://wearezeta.atlassian.net/browse/WPB-18413
  addMembers mem1 conv (def {users = [app]}) >>= assertSuccess

-- FUTUREWORK: what about federation?
testConversationWithAppOwnTeamConvTypeOne2One :: (HasCallStack) => App ()
testConversationWithAppOwnTeamConvTypeOne2One = do
  (owner, tid, [mem1, mem2]) <- createTeam OwnDomain 3

  let newApp :: NewApp
      newApp =
        def
          { name = "chappie",
            description = "some description of this app",
            category = "ai"
          }
  app <- bindResponse (createApp owner tid newApp) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "user"

  [mem1c, mem2c, appc] <- traverse (createMLSClient def) [mem1, mem2, app]
  traverse_ (uploadNewKeyPackage def) [mem1c, mem2c, mem2c, appc]

  let runCheck :: (HasCallStack) => Value -> ClientIdentity -> Value -> App ()
      runCheck from fromc to = do
        conv <- getMLSOne2OneConversation from to >>= getJSON 200
        convId <- objConvId $ conv %. "conversation"

        createGroup def fromc convId -- set up state / context and store in `App`
        -- this alternative to createGroup also works, not sure why: resetOne2OneGroup def fromc conv
        msg1 <-
          -- fetch key packages for all clients of users `from`, `to`
          -- create add commit for `from` (implicit)
          -- create add commit for `to` (explicit)
          createAddCommit fromc convId [to]
        events1 <- sendAndConsumeCommitBundle msg1
        do
          (events1 %. "events.0.conversation" & asString)
            `shouldMatch` (convId %. "id" & asString)

          (events1 %. "events.0.data.add_type" & asString)
            `shouldMatch` "internal_add"

          (events1 %. "events.0.data.user_ids" & asList)
            `shouldMatchSet` sequence [from %. "id", to %. "id"]

        msg2 <- createApplicationMessage convId fromc "everybody welcome new guy!"
        events2 <- sendAndConsumeMessage msg2
        events2 %. "events" `shouldMatchSet` ([] :: [Value])

  -- regular to regular
  runCheck mem1 mem1c mem2

  -- regular to app
  runCheck mem1 mem1c app

  -- app to regular
  runCheck app appc mem2

-- prior art: `testMigrationToPostgresMLS`
-- FUTUREWORK: what about federation?
testConversationWithAppOwnTeamConvTypeTeam :: (HasCallStack) => App ()
testConversationWithAppOwnTeamConvTypeTeam = do
  (owner, tid, [mem1, mem2]) <- createTeam OwnDomain 3

  let newApp :: NewApp
      newApp =
        def
          { name = "chappie",
            description = "some description of this app",
            category = "ai"
          }
  app <- bindResponse (createApp owner tid newApp) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "user"

  [mem1c, mem2c, appc] <- traverse (createMLSClient def) [mem1, mem2, app]
  traverse_ (uploadNewKeyPackage def) [mem1c, mem1c, mem2c, mem2c, appc, appc]

  let runCheck :: (HasCallStack) => ClientIdentity -> Value -> App ()
      runCheck fromc to = do
        convId <- createNewGroupWith def fromc defMLS {team = Just tid}
        toId <- to %. "qualified_id"

        events1 <-
          createAddCommit fromc convId [toId]
            >>= sendAndConsumeCommitBundle
        (events1 %. "events.0.conversation" & asString)
          `shouldMatch` (convId %. "id" & asString)
        (events1 %. "events.0.data.add_type" & asString)
          `shouldMatch` "internal_add"
        (events1 %. "events.0.data.user_ids" & asList)
          `shouldMatchSet` sequence [to %. "id"]

        events2 <-
          createApplicationMessage convId fromc "everybody welcome new guy!"
            >>= sendAndConsumeMessage
        events2 %. "events" `shouldMatchSet` ([] :: [Value])

  -- regular to regular
  runCheck mem1c mem2

  -- app to regular
  runCheck appc mem2

  -- regular to app
  runCheck mem1c app

-- FUTUREWORK: what about federation?
testConversationWithAppOwnTeamConvTypeChannel :: (HasCallStack) => App ()
testConversationWithAppOwnTeamConvTypeChannel = do
  -- prior art: `testSetHistory`
  (owner, tid, [mem1, mem2]) <- createTeam OwnDomain 3

  I.setTeamFeatureLockStatus owner tid "channels" "unlocked"
  API.GalleyInternal.setTeamFeatureConfig owner tid "channels" channelsConfig >>= assertSuccess

  let newApp :: NewApp
      newApp =
        def
          { name = "chappie",
            description = "some description of this app",
            category = "ai"
          }
  app <- bindResponse (createApp owner tid newApp) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "user"

  [mem1c, mem2c, appc] <- traverse (createMLSClient def) [mem1, mem2, app]

  traverse_ (uploadNewKeyPackage def) [mem1c, mem1c, mem2c, mem2c, appc, appc]

  let runCheck :: (HasCallStack) => ClientIdentity -> Value -> App ()
      runCheck fromc to = do
        convId <- createNewGroupWith def fromc defMLS {team = Just tid, groupConvType = Just "channel"}
        events1 <-
          createAddCommit fromc convId [to]
            >>= sendAndConsumeCommitBundle
        (events1 %. "events.0.conversation" & asString)
          `shouldMatch` (convId %. "id" & asString)
        (events1 %. "events.0.data.add_type" & asString)
          `shouldMatch` "internal_add"
        (events1 %. "events.0.data.user_ids" & asList)
          `shouldMatchSet` sequence [to %. "id"]

        events2 <- createApplicationMessage convId fromc "everybody welcome new guy!" >>= sendAndConsumeMessage
        events2 %. "events" `shouldMatchSet` ([] :: [Value])

  -- regular to regular
  runCheck mem1c mem2

  -- app to regular
  runCheck appc mem2

  -- regular to app
  runCheck mem1c app

testFederatedConversation :: (HasCallStack) => App ()
testFederatedConversation = do
  -- This test was created to verify that the false positive log message:
  -- "Attempt to send notification about conversation update to users not in the conversation"
  -- does not happen when a user is added to a conversation that is federated.
  -- Unfortunately, that can only be manually verified by looking at the logs.
  [alice, bob] <- createAndConnectUsers [OwnDomain, OtherDomain]
  conv <- postConversation alice defProteus >>= getJSON 201

  withWebSocket bob $ \bobWs -> do
    addMembers alice conv def {users = [bob]} >>= assertSuccess
    void $ awaitMatch isMemberJoinNotif bobWs

  checkConvMembers conv alice [bob]
  retryT $ checkConvMembers conv bob [alice]
  where
    checkConvMembers :: (HasCallStack, MakesValue user) => Value -> user -> [Value] -> App ()
    checkConvMembers conv self others =
      bindResponse (getConversation self conv) $ \resp -> do
        resp.status `shouldMatchInt` 200
        mems <- resp.json %. "members.others" & asList
        for mems (%. "qualified_id") `shouldMatchSet` (for others (%. "qualified_id"))

testDynamicBackendsFullyConnectedWhenAllowAll :: (HasCallStack) => App ()
testDynamicBackendsFullyConnectedWhenAllowAll = do
  -- The default setting is 'allowAll'
  startDynamicBackends [def, def, def] $ \dynDomains -> do
    [domainA, domainB, domainC] <- pure dynDomains
    uidA <- randomUser domainA def {BrigI.team = True}
    uidB <- randomUser domainA def {BrigI.team = True}
    uidC <- randomUser domainA def {BrigI.team = True}
    assertConnected uidA domainB domainC
    assertConnected uidB domainA domainC
    assertConnected uidC domainA domainB
  where
    assertConnected :: (HasCallStack, MakesValue user) => user -> String -> String -> App ()
    assertConnected u d d' =
      bindResponse
        (getFederationStatus u [d, d'])
        $ \resp -> do
          resp.status `shouldMatchInt` 200
          resp.json %. "status" `shouldMatch` "fully-connected"

testDynamicBackendsNotFederating :: (HasCallStack) => App ()
testDynamicBackendsNotFederating = do
  let overrides =
        def
          { brigCfg =
              setField "optSettings.setFederationStrategy" "allowNone"
          }
  startDynamicBackends [overrides, overrides, overrides] $ \[domainA, domainB, domainC] -> do
    uidA <- randomUser domainA def {BrigI.team = True}
    retryT
      $ bindResponse
        (getFederationStatus uidA [domainB, domainC])
      $ \resp -> do
        resp.status `shouldMatchInt` 533
        resp.json %. "unreachable_backends" `shouldMatchSet` [domainB, domainC]

testDynamicBackendsFullyConnectedWhenAllowDynamic :: (HasCallStack) => App ()
testDynamicBackendsFullyConnectedWhenAllowDynamic = do
  withFederatingBackendsAllowDynamic $ \(domainA, domainB, domainC) -> do
    -- Allowing 'full_search' or any type of search is how we enable federation
    -- between backends when the federation strategy is 'allowDynamic'.
    sequence_
      [ BrigI.createFedConn x (BrigI.FedConn y "full_search" Nothing)
      | x <- [domainA, domainB, domainC],
        y <- [domainA, domainB, domainC],
        x /= y
      ]
    uidA <- randomUser domainA def {BrigI.team = True}
    uidB <- randomUser domainB def {BrigI.team = True}
    uidC <- randomUser domainC def {BrigI.team = True}
    let assertConnected u d d' =
          bindResponse
            (getFederationStatus u [d, d'])
            $ \resp -> do
              resp.status `shouldMatchInt` 200
              resp.json %. "status" `shouldMatch` "fully-connected"
    retryT $ assertConnected uidA domainB domainC
    retryT $ assertConnected uidB domainA domainC
    retryT $ assertConnected uidC domainA domainB

testDynamicBackendsNotFullyConnected :: (HasCallStack) => App ()
testDynamicBackendsNotFullyConnected = do
  withFederatingBackendsAllowDynamic $ \(domainA, domainB, domainC) -> do
    -- A is connected to B and C, but B and C are not connected to each other
    void $ BrigI.createFedConn domainA $ BrigI.FedConn domainB "full_search" Nothing
    void $ BrigI.createFedConn domainB $ BrigI.FedConn domainA "full_search" Nothing
    void $ BrigI.createFedConn domainA $ BrigI.FedConn domainC "full_search" Nothing
    void $ BrigI.createFedConn domainC $ BrigI.FedConn domainA "full_search" Nothing
    uidA <- randomUser domainA def {BrigI.team = True}
    retryT
      $ bindResponse
        (getFederationStatus uidA [domainB, domainC])
      $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "status" `shouldMatch` "non-fully-connected"
        resp.json %. "not_connected" `shouldMatchSet` [domainB, domainC]

testFederationStatus :: (HasCallStack) => StaticDomain -> App ()
testFederationStatus domain = do
  uid <- randomUser OwnDomain def {BrigI.team = True}
  federatingRemoteDomain <- asString domain
  let invalidDomain = "c.example.com" -- Does not have any srv records
  bindResponse
    (getFederationStatus uid [])
    $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "status" `shouldMatch` "fully-connected"

  bindResponse
    (getFederationStatus uid [invalidDomain])
    $ \resp -> do
      resp.status `shouldMatchInt` 533
      resp.json %. "unreachable_backends" `shouldMatchSet` [invalidDomain]

  bindResponse
    (getFederationStatus uid [federatingRemoteDomain])
    $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "status" `shouldMatch` "fully-connected"

testCreateConversationFullyConnected :: (HasCallStack) => App ()
testCreateConversationFullyConnected = do
  startDynamicBackends [def, def, def] $ \[domainA, domainB, domainC] -> do
    [u1, u2, u3] <- createUsers [domainA, domainB, domainC]
    connectTwoUsers u1 u2
    connectTwoUsers u1 u3
    bindResponse (postConversation u1 (defProteus {qualifiedUsers = [u2, u3]})) $ \resp -> do
      resp.status `shouldMatchInt` 201

testCreateConversationNonFullyConnected :: (HasCallStack) => App ()
testCreateConversationNonFullyConnected = do
  withFederatingBackendsAllowDynamic $ \(domainA, domainB, domainC) -> do
    -- A is connected to B and C, but B and C are not connected to each other
    void $ BrigI.createFedConn domainA $ BrigI.FedConn domainB "full_search" Nothing
    void $ BrigI.createFedConn domainB $ BrigI.FedConn domainA "full_search" Nothing
    void $ BrigI.createFedConn domainA $ BrigI.FedConn domainC "full_search" Nothing
    void $ BrigI.createFedConn domainC $ BrigI.FedConn domainA "full_search" Nothing
    liftIO $ threadDelay (2 * 1000 * 1000)

    u1 <- randomUser domainA def
    u2 <- randomUser domainB def
    u3 <- randomUser domainC def
    connectTwoUsers u1 u2
    connectTwoUsers u1 u3

    bindResponse (postConversation u1 (defProteus {qualifiedUsers = [u2, u3]})) $ \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "non_federating_backends" `shouldMatchSet` [domainB, domainC]

testAddMembersFullyConnectedProteus :: (HasCallStack) => App ()
testAddMembersFullyConnectedProteus = do
  startDynamicBackends [def, def, def] $ \[domainA, domainB, domainC] -> do
    [u1, u2, u3] <- createUsers [domainA, domainB, domainC]
    connectTwoUsers u1 u2
    connectTwoUsers u1 u3
    -- create conversation with no users
    cid <- postConversation u1 (defProteus {qualifiedUsers = []}) >>= getJSON 201
    -- add members from remote backends
    members <- for [u2, u3] (%. "qualified_id")
    bindResponse (addMembers u1 cid def {users = members}) $ \resp -> do
      resp.status `shouldMatchInt` 200
      users <- resp.json %. "data.users" >>= asList
      addedUsers <- forM users (%. "qualified_id")
      addedUsers `shouldMatchSet` members

testAddMembersNonFullyConnectedProteus :: (HasCallStack) => App ()
testAddMembersNonFullyConnectedProteus = do
  withFederatingBackendsAllowDynamic $ \(domainA, domainB, domainC) -> do
    void $ BrigI.createFedConn domainA (BrigI.FedConn domainB "full_search" Nothing)
    void $ BrigI.createFedConn domainB (BrigI.FedConn domainA "full_search" Nothing)
    void $ BrigI.createFedConn domainA (BrigI.FedConn domainC "full_search" Nothing)
    void $ BrigI.createFedConn domainC (BrigI.FedConn domainA "full_search" Nothing)
    liftIO $ threadDelay (2 * 1000 * 1000) -- wait for federation status to be updated

    -- add users
    u1 <- randomUser domainA def
    u2 <- randomUser domainB def
    u3 <- randomUser domainC def
    connectTwoUsers u1 u2
    connectTwoUsers u1 u3

    -- create conversation with no users
    cid <- postConversation u1 (defProteus {qualifiedUsers = []}) >>= getJSON 201
    -- add members from remote backends
    members <- for [u2, u3] (%. "qualified_id")
    bindResponse (addMembers u1 cid def {users = members}) $ \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "non_federating_backends" `shouldMatchSet` [domainB, domainC]

testAddMember :: (HasCallStack) => App ()
testAddMember = do
  alice <- randomUser OwnDomain def
  aliceId <- alice %. "qualified_id"
  -- create conversation with no users
  cid <- postConversation alice defProteus >>= getJSON 201
  bob <- randomUser OwnDomain def
  bobId <- bob %. "qualified_id"
  let addMember = addMembers alice cid def {role = Just "wire_member", users = [bobId]}
  bindResponse addMember $ \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "not-connected"
  connectTwoUsers alice bob
  bindResponse addMember $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "type" `shouldMatch` "conversation.member-join"
    resp.json %. "qualified_from" `shouldMatch` objQidObject alice
    resp.json %. "qualified_conversation" `shouldMatch` objQidObject cid
    users <- resp.json %. "data.users" >>= asList
    addedUsers <- forM users (%. "qualified_id")
    addedUsers `shouldMatchSet` [bobId]

  -- check that both users can see the conversation
  bindResponse (getConversation alice cid) $ \resp -> do
    resp.status `shouldMatchInt` 200
    mems <- resp.json %. "members.others" & asList
    mem <- assertOne mems
    mem %. "qualified_id" `shouldMatch` bobId
    mem %. "conversation_role" `shouldMatch` "wire_member"

  bindResponse (getConversation bob cid) $ \resp -> do
    resp.status `shouldMatchInt` 200
    mems <- resp.json %. "members.others" & asList
    mem <- assertOne mems
    mem %. "qualified_id" `shouldMatch` aliceId
    mem %. "conversation_role" `shouldMatch` "wire_admin"

testAddMemberV1 :: (HasCallStack) => Domain -> App ()
testAddMemberV1 domain = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, domain]
  conv <- postConversation alice defProteus >>= getJSON 201
  bobId <- bob %. "qualified_id"
  let opts =
        def
          { version = Just 1,
            role = Just "wire_member",
            users = [bobId]
          }
  bindResponse (addMembers alice conv opts) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "type" `shouldMatch` "conversation.member-join"
    resp.json %. "qualified_from" `shouldMatch` objQidObject alice
    resp.json %. "qualified_conversation" `shouldMatch` objQidObject conv
    users <- resp.json %. "data.users" >>= asList
    traverse (%. "qualified_id") users `shouldMatchSet` [bobId]

testConvWithUnreachableRemoteUsers :: (HasCallStack) => StaticDomain -> App ()
testConvWithUnreachableRemoteUsers domain = do
  ([alice, alex, bob, charlie, dylan], domains) <-
    startDynamicBackends [def, def] $ \domains -> do
      own <- make OwnDomain & asString
      other <- make domain & asString
      users@(alice : others) <- createUsers $ [own, own, other] <> domains
      forM_ others $ connectTwoUsers alice
      pure (users, domains)

  let newConv = defProteus {qualifiedUsers = [alex, bob, charlie, dylan]}
  bindResponse (postConversation alice newConv) $ \resp -> do
    resp.status `shouldMatchInt` 533
    resp.json %. "unreachable_backends" `shouldMatchSet` domains

  convs <- getAllConvs alice >>= asList
  regConvs <- filterM (\c -> (==) <$> (c %. "type" & asInt) <*> pure 0) convs
  regConvs `shouldMatch` ([] :: [Value])

testAddUserWithUnreachableRemoteUsers :: (HasCallStack) => StaticDomain -> App ()
testAddUserWithUnreachableRemoteUsers domain = do
  resourcePool <- asks resourcePool
  own <- make OwnDomain & asString
  other <- make domain & asString
  runCodensity (acquireResources 1 resourcePool) $ \[cDom] -> do
    ([alex, bobId, bradId, chrisId], conv) <- runCodensity (startDynamicBackend cDom mempty) $ \_ -> do
      [alice, alex, bob, brad, charlie, chris] <-
        createAndConnectUsers [own, own, other, other, cDom.berDomain, cDom.berDomain]

      let newConv = defProteus {qualifiedUsers = [alex, charlie]}
      conv <- postConversation alice newConv >>= getJSON 201
      [bobId, bradId, chrisId] <- forM [bob, brad, chris] (%. "qualified_id")
      pure ([alex, bobId, bradId, chrisId], conv)

    bindResponse (addMembers alex conv def {users = [bobId]}) $ \resp -> do
      resp.status `shouldMatchInt` 533
      resp.json %. "unreachable_backends" `shouldMatchSet` [cDom.berDomain]

    runCodensity (startDynamicBackend cDom mempty) $ \_ ->
      void $ addMembers alex conv def {users = [bobId]} >>= getBody 200

    -- even though backend C is unreachable, we know B/domain and C
    -- federate because Bob joined when C was reachable, hence it is OK to add
    -- brad from B to the conversation.
    void $ addMembers alex conv def {users = [bradId]} >>= getBody 200

    -- assert an unreachable user cannot be added
    bindResponse (addMembers alex conv def {users = [chrisId]}) $ \resp -> do
      resp.status `shouldMatchInt` 533
      resp.json %. "unreachable_backends" `shouldMatchSet` [cDom.berDomain]

testAddUnreachableUserFromFederatingBackend :: (HasCallStack) => StaticDomain -> App ()
testAddUnreachableUserFromFederatingBackend domain = do
  resourcePool <- asks resourcePool
  runCodensity (acquireResources 1 resourcePool) $ \[cDom] -> do
    (alice, chadId, conv) <- runCodensity (startDynamicBackend cDom mempty) $ \_ -> do
      ownDomain <- make OwnDomain & asString
      otherDomain <- make domain & asString
      [alice, bob, charlie, chad] <-
        createAndConnectUsers [ownDomain, otherDomain, cDom.berDomain, cDom.berDomain]
      -- Wait for ownDomain <-> {fed2, dynamicC} to be fully connected before
      -- creating the conversation, so a transient fed2 reachability blip under
      -- dynamic-backend churn does not turn the create into a 533 (WPB-3797).
      assertFullyConnected alice [otherDomain, cDom.berDomain]

      conv <- withWebSockets [bob, charlie] $ \wss -> do
        conv <-
          postConversation alice (defProteus {qualifiedUsers = [bob, charlie]})
            >>= getJSON 201
        forM_ wss $ awaitMatch isMemberJoinNotif
        pure conv
      chadId <- chad %. "qualified_id"
      pure (alice, chadId, conv)

    bindResponse (addMembers alice conv def {users = [chadId]}) $ \resp -> do
      resp.status `shouldMatchInt` 533
      resp.json %. "unreachable_backends" `shouldMatchSet` [cDom.berDomain]

testAddUnreachable :: (HasCallStack) => App ()
testAddUnreachable = do
  ([alex, charlie], [charlieDomain, dylanDomain], conv) <-
    startDynamicBackends [def, def] $ \domains -> do
      own <- make OwnDomain & asString
      [alice, alex, charlie, dylan] <- createUsers $ [own, own] <> domains
      forM_ [alex, charlie, dylan] $ connectTwoUsers alice

      let newConv = defProteus {qualifiedUsers = [alex, dylan]}
      conv <- postConversation alice newConv >>= getJSON 201
      connectTwoUsers alex charlie
      pure ([alex, charlie], domains, conv)

  charlieId <- charlie %. "qualified_id"
  bindResponse (addMembers alex conv def {users = [charlieId]}) $ \resp -> do
    resp.status `shouldMatchInt` 533
    -- All of the domains that are in the conversation, or will be in the conversation,
    -- need to be reachable so we can check that the graph for those domains is fully connected.
    resp.json %. "unreachable_backends" `shouldMatchSet` [charlieDomain, dylanDomain]

testGetOneOnOneConvInStatusSentFromRemote :: (HasCallStack) => StaticDomain -> App ()
testGetOneOnOneConvInStatusSentFromRemote domain = do
  d1User <- randomUser OwnDomain def
  let shouldBeLocal = True
  (d2Usr, d2ConvId) <- generateRemoteAndConvIdWithDomain domain (not shouldBeLocal) d1User
  bindResponse (postConnection d1User d2Usr) $ \r -> do
    r.status `shouldMatchInt` 201
    r.json %. "status" `shouldMatch` "sent"
  bindResponse (listConversationIds d1User def) $ \r -> do
    r.status `shouldMatchInt` 200
    convIds <- r.json %. "qualified_conversations" & asList
    filter ((==) d2ConvId) convIds `shouldMatch` [d2ConvId]
  bindResponse (getConnections d1User) $ \r -> do
    qConvIds <- r.json %. "connections" & asList >>= traverse (%. "qualified_conversation")
    filter ((==) d2ConvId) qConvIds `shouldMatch` [d2ConvId]
  resp <- getConversation d1User d2ConvId
  resp.status `shouldMatchInt` 200

testReconcileStaleLocalMembershipsForDeletedRemoteConversation :: (HasCallStack) => App ()
testReconcileStaleLocalMembershipsForDeletedRemoteConversation = do
  owner <- randomUser OwnDomain def
  alice <- randomUser OtherDomain def
  charlie <- randomUser OtherDomain def
  for_ [alice, charlie] $ connectTwoUsers owner

  conv <- registerMissingRemoteConversation owner [alice, charlie]

  eventually $ do
    assertConversationMembership alice conv True
    assertConversationMembership charlie conv True

  let isSystemDeleteFor conversation event =
        fieldEquals event "payload.0.type" "conversation.system.delete"
          &&~ isNotifConv conversation event

  -- A successful response from the owning backend that omits the conversation
  -- proves that Alice's locally stored membership is stale.
  withWebSockets [alice, charlie] $ \[wsAlice, wsCharlie] -> do
    getConversation alice conv >>= assertLabel 404 "no-conversation"
    void $ awaitMatch (isSystemDeleteFor conv) wsAlice
    assertConversationMembership alice conv False
    assertConversationMembership charlie conv True

    -- The bulk endpoint performs the same reconciliation for Charlie.
    bindResponse (listConversations charlie [conv]) $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "found" `shouldMatch` ([] :: [Value])
      resp.json %. "not_found" `shouldMatch` [conv]
      resp.json %. "failed" `shouldMatch` ([] :: [Value])
    void $ awaitMatch (isSystemDeleteFor conv) wsCharlie

  assertConversationMembership alice conv False
  assertConversationMembership charlie conv False

  -- Reconciliation is idempotent once the local membership has been removed.
  getConversation alice conv >>= assertLabel 404 "no-conversation"

-- | Fetching stale remote conversations from two different domains reconciles
-- both independently. A response for one domain must not remove memberships
-- belonging to another domain.
testReconcileStaleMembershipsMultipleDomains :: (HasCallStack) => App ()
testReconcileStaleMembershipsMultipleDomains = do
  resourcePool <- asks resourcePool
  runCodensity (acquireResources 1 resourcePool) $ \[remoteBackend] ->
    runCodensity (startDynamicBackend remoteBackend mempty) $ \_ -> do
      alice <- randomUser OwnDomain def
      ownerStatic <- randomUser OtherDomain def
      ownerDynamic <- randomUser remoteBackend.berDomain def
      connectTwoUsers ownerStatic alice
      connectTwoUsers ownerDynamic alice
      convStatic <- registerMissingRemoteConversation ownerStatic [alice]
      convDynamic <- registerMissingRemoteConversation ownerDynamic [alice]

      eventually $ do
        assertConversationMembership alice convStatic True
        assertConversationMembership alice convDynamic True

      bindResponse (listConversations alice [convStatic, convDynamic]) $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "found" `shouldMatch` ([] :: [Value])
        resp.json %. "failed" `shouldMatch` ([] :: [Value])
        notFound <- resp.json %. "not_found" & asList
        for_ [convStatic, convDynamic] $ \conv ->
          (notFound :: [Value]) `shouldContain` [conv]

      assertConversationMembership alice convStatic False
      assertConversationMembership alice convDynamic False

-- | Conversations the remote still returns are preserved; only omitted ones
-- are reconciled within the same request.
testReconcileOnlyMissingConversations :: (HasCallStack) => App ()
testReconcileOnlyMissingConversations = do
  alice <- randomUser OwnDomain def
  owner <- randomUser OtherDomain def
  connectTwoUsers owner alice

  alive <-
    postConversation owner (defProteus {qualifiedUsers = [alice]})
      >>= getJSON 201
  aliveQid <- objQidObject alive
  stale <- registerMissingRemoteConversation owner [alice]

  eventually $ do
    assertConversationMembership alice aliveQid True
    assertConversationMembership alice stale True

  bindResponse (listConversations alice [aliveQid, stale]) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "failed" `shouldMatch` ([] :: [Value])
    found <- resp.json %. "found" & asList
    length (found :: [Value]) `shouldMatchInt` 1
    notFound <- resp.json %. "not_found" & asList
    (notFound :: [Value]) `shouldContain` [stale]

  assertConversationMembership alice aliveQid True
  assertConversationMembership alice stale False

testPreserveRemoteMembershipOnFederationFailure :: (HasCallStack) => App ()
testPreserveRemoteMembershipOnFederationFailure = do
  resourcePool <- asks resourcePool
  runCodensity (acquireResources 1 resourcePool) $ \[remoteBackend] -> do
    (alice, convQid) <- runCodensity (startDynamicBackend remoteBackend mempty) $ \_ -> do
      owner <- randomUser remoteBackend.berDomain def
      alice <- randomUser OwnDomain def
      connectTwoUsers owner alice
      conv <-
        postConversation owner (defProteus {qualifiedUsers = [alice]})
          >>= getJSON 201
      convQid <- objQidObject conv
      eventually $ assertConversationMembership alice convQid True
      pure (alice, convQid)

    bindResponse (listConversations alice [convQid]) $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "failed" `shouldMatch` [convQid]
    assertConversationMembership alice convQid True

-- | This function only submits the on-conversation-created event
-- to the remote backend without actually having created a local conversation.
registerMissingRemoteConversation :: (HasCallStack) => Value -> [Value] -> App Value
registerMissingRemoteConversation owner members = do
  originDomain <- objDomain owner
  originUserId <- objId owner
  convId <- randomId
  targetDomain <- case members of
    [] -> assertFailure "A remote conversation needs at least one local member"
    firstMember : remainingMembers -> do
      domain <- objDomain firstMember
      for_ remainingMembers $ \remoteMember -> do
        memberDomain <- objDomain remoteMember
        memberDomain `shouldMatch` domain
      pure domain
  memberPayloads <- for members $ \remoteMember -> do
    memberId <- objId remoteMember
    memberQid <- objQidObject remoteMember
    pure
      $ object
        [ "id" .= memberId,
          "qualified_id" .= memberQid,
          "status" .= (0 :: Int),
          "conversation_role" .= ("wire_member" :: String)
        ]
  req <-
    rawBaseRequest
      originDomain
      FederatorInternal
      Unversioned
      (joinHttpPath ["rpc", targetDomain, "galley", "on-conversation-created"])
  bindResponse
    ( submit "POST"
        $ req
        & addHeader "Wire-Origin-Domain" originDomain
        & addJSONObject
          [ "time" .= ("2026-01-01T00:00:00.000Z" :: String),
            "orig_user_id" .= originUserId,
            "cnv_id" .= convId,
            "cnv_type" .= (0 :: Int),
            "cnv_access" .= ["invite" :: String, "code"],
            "cnv_access_roles" .= ["team_member" :: String, "non_team_member"],
            "cnv_name" .= Aeson.Null,
            "non_creator_members" .= memberPayloads,
            "message_timer" .= Aeson.Null,
            "receipt_mode" .= Aeson.Null,
            "protocol" .= object ["protocol" .= ("proteus" :: String)],
            "group_conv_type" .= ("group_conversation" :: String),
            "channel_add_permission" .= Aeson.Null,
            "history" .= Aeson.Null
          ]
    )
    $ \resp -> resp.status `shouldMatchInt` 200
  pure $ object ["domain" .= originDomain, "id" .= convId]

assertConversationMembership :: (HasCallStack) => Value -> Value -> Bool -> App ()
assertConversationMembership user conv expected =
  bindResponse (listConversationIds user def) $ \resp -> do
    resp.status `shouldMatchInt` 200
    conversationIds <- resp.json %. "qualified_conversations" & asList
    if expected
      then conversationIds `shouldContain` [conv]
      else conversationIds `shouldNotContain` [conv]

testAddingUserNonFullyConnectedFederation :: (HasCallStack) => StaticDomain -> App ()
testAddingUserNonFullyConnectedFederation domain = do
  let overrides =
        def
          { brigCfg =
              setField "optSettings.setFederationStrategy" "allowDynamic"
          }
  startDynamicBackends [overrides] $ \[dynBackend] -> do
    own <- asString OwnDomain
    other <- asString domain

    -- Ensure that dynamic backend only federates with own domain, but not other
    -- domain.
    void $ BrigI.createFedConn dynBackend (BrigI.FedConn own "full_search" Nothing)

    alice <- randomUser own def
    bob <- randomUser other def
    charlie <- randomUser dynBackend def
    -- We use retryT here so the dynamic federated connection changes can take
    -- some time to be propagated. Remove after fixing https://wearezeta.atlassian.net/browse/WPB-3797
    mapM_ (retryT . connectTwoUsers alice) [bob, charlie]

    let newConv = defProteus {qualifiedUsers = []}
    conv <- postConversation alice newConv >>= getJSON 201

    bobId <- bob %. "qualified_id"
    charlieId <- charlie %. "qualified_id"
    bindResponse (addMembers alice conv def {users = [bobId, charlieId]}) $ \resp -> do
      resp.status `shouldMatchInt` 409
      resp.json %. "non_federating_backends" `shouldMatchSet` [other, dynBackend]

testMultiIngressGuestLinks :: (HasCallStack) => App ()
testMultiIngressGuestLinks = do
  do
    configuredURI <- readServiceConfig Galley & (%. "settings.conversationCodeURI") & asText

    (user, _, _) <- createTeam OwnDomain 1
    conv <- postConversation user (allowGuests defProteus) >>= getJSON 201

    bindResponse (postConversationCode user conv Nothing Nothing) $ \resp -> do
      res <- getJSON 201 resp
      res %. "type" `shouldMatch` "conversation.code-update"
      guestLink <- res %. "data.uri" & asText
      assertBool "guestlink incorrect" $ configuredURI `T.isPrefixOf` guestLink

    bindResponse (getConversationCode user conv Nothing) $ \resp -> do
      res <- getJSON 200 resp
      guestLink <- res %. "uri" & asText
      assertBool "guestlink incorrect" $ configuredURI `T.isPrefixOf` guestLink

    bindResponse (getConversationCode user conv (Just "red.example.com")) $ \resp -> do
      res <- getJSON 200 resp
      guestLink <- res %. "uri" & asText
      assertBool "guestlink incorrect" $ configuredURI `T.isPrefixOf` guestLink

  withModifiedBackend
    ( def
        { galleyCfg = \conf ->
            conf
              & setField "settings.conversationCodeURI" Null
              & setField
                "settings.multiIngress"
                ( object
                    [ "red.example.com" .= "https://red.example.com",
                      "blue.example.com" .= "https://blue.example.com"
                    ]
                )
        }
    )
    $ \domain -> do
      (user, _, _) <- createTeam domain 1
      conv <- postConversation user (allowGuests defProteus) >>= getJSON 201

      bindResponse (postConversationCode user conv Nothing (Just "red.example.com")) $ \resp -> do
        res <- getJSON 201 resp
        res %. "type" `shouldMatch` "conversation.code-update"
        guestLink <- res %. "data.uri" & asText
        assertBool "guestlink incorrect" $ (fromString "https://red.example.com") `T.isPrefixOf` guestLink

      bindResponse (getConversationCode user conv (Just "red.example.com")) $ \resp -> do
        res <- getJSON 200 resp
        guestLink <- res %. "uri" & asText
        assertBool "guestlink incorrect" $ (fromString "https://red.example.com") `T.isPrefixOf` guestLink

      bindResponse (getConversationCode user conv (Just "blue.example.com")) $ \resp -> do
        res <- getJSON 200 resp
        guestLink <- res %. "uri" & asText
        assertBool "guestlink incorrect" $ (fromString "https://blue.example.com") `T.isPrefixOf` guestLink

      bindResponse (getConversationCode user conv Nothing) $ \resp -> do
        res <- getJSON 403 resp
        res %. "label" `shouldMatch` "access-denied"

      bindResponse (getConversationCode user conv (Just "unknown.example.com")) $ \resp -> do
        res <- getJSON 403 resp
        res %. "label" `shouldMatch` "access-denied"

testAddUserWhenOtherBackendOffline :: (HasCallStack) => App ()
testAddUserWhenOtherBackendOffline = do
  ([alice, alex], conv) <-
    startDynamicBackends [def] $ \domains -> do
      own <- make OwnDomain & asString
      [alice, alex, charlie] <- createUsers $ [own, own] <> domains
      forM_ [alex, charlie] $ connectTwoUsers alice

      let newConv = defProteus {qualifiedUsers = [charlie]}
      conv <- postConversation alice newConv >>= getJSON 201
      pure ([alice, alex], conv)
  bindResponse (addMembers alice conv def {users = [alex]}) $ \resp -> do
    resp.status `shouldMatchInt` 200

testSynchroniseUserRemovalNotification :: (HasCallStack) => StaticDomain -> App ()
testSynchroniseUserRemovalNotification domain = do
  resourcePool <- asks resourcePool
  ownDomain <- make OwnDomain
  otherDomain <- make domain
  [alice, bob] <- createAndConnectUsers [ownDomain, otherDomain]
  runCodensity (acquireResources 1 resourcePool) $ \[dynBackend] -> do
    (conv, charlie) <-
      runCodensity (startDynamicBackend dynBackend mempty) $ \_ -> do
        charlie <- randomUser dynBackend.berDomain def
        mapM_ (connectTwoUsers charlie) [alice, bob]
        conv <-
          postConversation alice (defProteus {qualifiedUsers = [bob, charlie]})
            >>= getJSON 201
        pure (conv, charlie)

    let newConvName = "The new conversation name"
    bindResponse (changeConversationName alice conv newConvName) $ \resp ->
      resp.status `shouldMatchInt` 200
    bindResponse (removeMember alice conv charlie) $ \resp ->
      resp.status `shouldMatchInt` 200
    runCodensity (startDynamicBackend dynBackend mempty) $ \_ -> do
      nameNotif <- awaitNotification charlie noValue isConvNameChangeNotif
      nameNotif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv
      nameNotif %. "payload.0.data.name" `shouldMatch` newConvName
      leaveNotif <- awaitNotification charlie noValue isConvLeaveNotif
      leaveNotif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv

testConvRenaming :: (HasCallStack) => App ()
testConvRenaming = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OtherDomain]
  conv <-
    postConversation alice (defProteus {qualifiedUsers = [bob]})
      >>= getJSON 201
  let newConvName = "The new conversation name"
  withWebSockets [alice, bob] $ \wss -> do
    for_ wss $ \ws -> do
      void $ changeConversationName alice conv newConvName >>= getBody 200
      nameNotif <- awaitMatch isConvNameChangeNotif ws
      nameNotif %. "payload.0.data.name" `shouldMatch` newConvName
      nameNotif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv

testNewConversationReceiptMode :: (HasCallStack) => ConversationProtocol -> App ()
testNewConversationReceiptMode proto = do
  alice <- randomUser OwnDomain def
  conv <- postConversation alice (defConv proto) {receiptMode = Just 11} >>= getJSON 201
  let expectedReceiptMode = case proto of
        ConversationProtocolProteus -> 11
        ConversationProtocolMLS -> 0
  conv %. "receipt_mode" `shouldMatchInt` expectedReceiptMode

testConversationReceiptModeUpdate :: (HasCallStack) => ConversationProtocol -> App ()
testConversationReceiptModeUpdate proto = do
  alice <- randomUser OwnDomain def
  conv <- postConversation alice (defConv proto) {receiptMode = Just 11} >>= getJSON 201
  receiptMode <- bindResponse (updateReceiptMode alice conv (12 :: Int)) $ \resp -> case proto of
    ConversationProtocolProteus -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "data.receipt_mode" `shouldMatchInt` 12
      pure 12
    ConversationProtocolMLS -> do
      resp.status `shouldMatchInt` 403
      resp.json %. "label" `shouldMatch` "mls-receipts-not-allowed"
      pure 0

  bindResponse (getConversation alice conv) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "receipt_mode" `shouldMatchInt` receiptMode

testReceiptModeWithRemotesOk :: (HasCallStack) => App ()
testReceiptModeWithRemotesOk = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OtherDomain]
  conv <-
    postConversation alice (defProteus {qualifiedUsers = [bob]})
      >>= getJSON 201
  withWebSockets [alice, bob] $ \wss -> do
    void $ updateReceiptMode alice conv (43 :: Int) >>= getBody 200
    for_ wss $ \ws -> do
      notif <- awaitMatch isReceiptModeUpdateNotif ws
      notif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv
      notif %. "payload.0.qualified_from" `shouldMatch` objQidObject alice
      notif %. "payload.0.data.receipt_mode" `shouldMatchInt` 43

testReceiptModeWithRemotesUnreachable :: (HasCallStack) => App ()
testReceiptModeWithRemotesUnreachable = do
  ownDomain <- asString OwnDomain
  alice <- randomUser ownDomain def
  conv <- startDynamicBackends [mempty] $ \[dynBackend] -> do
    bob <- randomUser dynBackend def
    connectTwoUsers alice bob
    postConversation alice (defProteus {qualifiedUsers = [bob]})
      >>= getJSON 201
  withWebSocket alice $ \ws -> do
    void $ updateReceiptMode alice conv (43 :: Int) >>= getBody 200
    notif <- awaitMatch isReceiptModeUpdateNotif ws
    notif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv
    notif %. "payload.0.qualified_from" `shouldMatch` objQidObject alice
    notif %. "payload.0.data.receipt_mode" `shouldMatchInt` 43

testDeleteLocalMember :: (HasCallStack) => App ()
testDeleteLocalMember = do
  [alice, alex, bob] <- createUsers [OwnDomain, OwnDomain, OtherDomain]
  connectTwoUsers alice alex
  connectTwoUsers alice bob
  conv <-
    postConversation alice (defProteus {qualifiedUsers = [alex, bob]})
      >>= getJSON 201
  bindResponse (removeMember alice conv alex) $ \resp -> do
    r <- getJSON 200 resp
    r %. "type" `shouldMatch` "conversation.member-leave"
    r %. "qualified_conversation" `shouldMatch` objQidObject conv
    r %. "qualified_from" `shouldMatch` objQidObject alice
    r %. "data.qualified_user_ids.0" `shouldMatch` objQidObject alex
  -- Now that Alex is gone, try removing her once again
  bindResponse (removeMember alice conv alex) $ \r -> do
    r.status `shouldMatchInt` 204
    r.json `shouldMatch` (Nothing @Aeson.Value)

testDeleteRemoteMember :: (HasCallStack) => App ()
testDeleteRemoteMember = do
  [alice, alex, bob] <- createUsers [OwnDomain, OwnDomain, OtherDomain]
  connectTwoUsers alice alex
  connectTwoUsers alice bob
  conv <-
    postConversation alice (defProteus {qualifiedUsers = [alex, bob]})
      >>= getJSON 201
  bindResponse (removeMember alice conv bob) $ \resp -> do
    r <- getJSON 200 resp
    r %. "type" `shouldMatch` "conversation.member-leave"
    r %. "qualified_conversation" `shouldMatch` objQidObject conv
    r %. "qualified_from" `shouldMatch` objQidObject alice
    r %. "data.qualified_user_ids.0" `shouldMatch` objQidObject bob
  -- Now that Bob is gone, try removing him once again
  bindResponse (removeMember alice conv bob) $ \r -> do
    r.status `shouldMatchInt` 204
    r.json `shouldMatch` (Nothing @Aeson.Value)

testDeleteRemoteMemberRemoteUnreachable :: (HasCallStack) => App ()
testDeleteRemoteMemberRemoteUnreachable = do
  [alice, bob, bart] <- createUsers [OwnDomain, OtherDomain, OtherDomain]
  conv <- startDynamicBackends [mempty] $ \[dynBackend] -> do
    charlie <- randomUser dynBackend def
    connectTwoUsers alice bob
    connectTwoUsers alice bart
    connectTwoUsers alice charlie
    postConversation
      alice
      (defProteus {qualifiedUsers = [bob, bart, charlie]})
      >>= getJSON 201
  void $ withWebSockets [alice, bob] $ \wss -> do
    void $ removeMember alice conv bob >>= getBody 200
    for wss $ \ws -> do
      leaveNotif <- awaitMatch isConvLeaveNotif ws
      leaveNotif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv
      leaveNotif %. "payload.0.qualified_from" `shouldMatch` objQidObject alice
      leaveNotif %. "payload.0.data.qualified_user_ids.0" `shouldMatch` objQidObject bob
  -- Now that Bob is gone, try removing him once again
  bindResponse (removeMember alice conv bob) $ \r -> do
    r.status `shouldMatchInt` 204
    r.json `shouldMatch` (Nothing @Aeson.Value)

testDeleteTeamConversationWithRemoteMembers :: (HasCallStack) => App ()
testDeleteTeamConversationWithRemoteMembers = do
  (alice, team, _) <- createTeam OwnDomain 1
  conv <- postConversation alice (defProteus {team = Just team}) >>= getJSON 201
  bob <- randomUser OtherDomain def
  connectTwoUsers alice bob
  mem <- bob %. "qualified_id"
  void $ addMembers alice conv def {users = [mem]} >>= getBody 200

  void $ withWebSockets [alice, bob] $ \wss -> do
    void $ deleteTeamConversation team conv alice >>= getBody 200
    for wss $ \ws -> do
      notif <- awaitMatch isConvDeleteNotif ws
      notif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv
      notif %. "payload.0.qualified_from" `shouldMatch` objQidObject alice

testDeleteTeamConversationWithUnreachableRemoteMembers :: (HasCallStack) => App ()
testDeleteTeamConversationWithUnreachableRemoteMembers = do
  resourcePool <- asks resourcePool
  (alice, team, _) <- createTeam OwnDomain 1
  conv <- postConversation alice (defProteus {team = Just team}) >>= getJSON 201

  let assertNotification :: (HasCallStack, MakesValue n) => n -> App ()
      assertNotification notif = do
        notif %. "payload.0.qualified_conversation" `shouldMatch` objQidObject conv
        notif %. "payload.0.qualified_from" `shouldMatch` objQidObject alice

  runCodensity (acquireResources 1 resourcePool) $ \[dynBackend] -> do
    bob <- runCodensity (startDynamicBackend dynBackend mempty) $ \_ -> do
      bob <- randomUser dynBackend.berDomain def
      connectTwoUsers alice bob
      mem <- bob %. "qualified_id"
      void $ addMembers alice conv def {users = [mem]} >>= getBody 200
      pure bob
    withWebSocket alice $ \ws -> do
      void $ deleteTeamConversation team conv alice >>= getBody 200
      notif <- awaitMatch isConvDeleteNotif ws
      assertNotification notif
    void $ runCodensity (startDynamicBackend dynBackend mempty) $ \_ -> do
      notif <- awaitNotification bob noValue isConvDeleteNotif
      assertNotification notif

testDeleteTeamMemberLimitedEventFanout :: (HasCallStack) => App ()
testDeleteTeamMemberLimitedEventFanout = do
  -- Alex will get removed from the team
  (alice, team, [alex, alison]) <- createTeam OwnDomain 3
  ana <- createTeamMember alice def {role = "admin"}
  [amy, bob] <- for [OwnDomain, OtherDomain] $ flip randomUser def
  forM_ [amy, bob] $ connectTwoUsers alice
  [aliceId, alexId, amyId, alisonId, anaId, bobId] <- do
    forM [alice, alex, amy, alison, ana, bob] (%. "qualified_id")
  let nc =
        ( defProteus
            { qualifiedUsers =
                [alexId, amyId, alisonId, anaId, bobId],
              team = Just team
            }
        )
  conv <- postConversation alice nc >>= getJSON 201
  memsBefore <- getMembers team aliceId

  -- Only the team admins will get the team-level event about Alex being removed
  -- from the team
  assertSuccess =<< setTeamFeatureStatus OwnDomain team "limitedEventFanout" "enabled"

  withWebSockets [alice, amy, bob, alison, ana]
    $ \[wsAlice, wsAmy, wsBob, wsAlison, wsAna] -> do
      void $ deleteTeamMember team alice alex >>= getBody 202

      memsAfter <- getMembers team aliceId
      memsAfter `shouldNotMatch` memsBefore

      assertConvUserDeletedNotif wsAmy alexId
      assertConvUserDeletedNotif wsAlison alexId

      alexUId <- alex %. "id"
      do
        n <- awaitMatch isTeamMemberLeaveNotif wsAlice
        nPayload n %. "data.user" `shouldMatch` alexUId
        assertConvUserDeletedNotif wsAlice alexId
      do
        n <- awaitMatch isTeamMemberLeaveNotif wsAna
        nPayload n %. "data.user" `shouldMatch` alexUId
        assertConvUserDeletedNotif wsAna alexId
      do
        bindResponse (getConversation bob conv) $ \resp -> do
          resp.status `shouldMatchInt` 200
          mems <- resp.json %. "members.others" & asList
          memIds <- forM mems (%. "qualified_id")
          memIds `shouldMatchSet` [aliceId, alisonId, amyId, anaId]
        assertConvUserDeletedNotif wsBob alexId
  where
    getMembers tid usr = bindResponse (getTeamMembers usr tid) $ \resp -> do
      resp.status `shouldMatchInt` 200
      ms <- resp.json %. "members" & asList
      forM ms $ (%. "user")

-- The test relies on the default value for the 'limitedEventFanout' flag, which
-- is disabled by default. The counterpart test
-- 'testDeleteTeamMemberLimitedEventFanout' enables the flag and tests the
-- limited fanout.
testDeleteTeamMemberFullEventFanout :: (HasCallStack) => App ()
testDeleteTeamMemberFullEventFanout = do
  (alice, team, [alex, alison]) <- createTeam OwnDomain 3
  [amy, bob] <- for [OwnDomain, OtherDomain] $ flip randomUser def
  forM_ [amy, bob] $ connectTwoUsers alice
  [aliceId, alexId, alisonId, amyId, bobId] <-
    forM [alice, alex, alison, amy, bob] (%. "qualified_id")
  let nc = (defProteus {qualifiedUsers = [alexId, alisonId, amyId, bobId], team = Just team})
  conv <- postConversation alice nc >>= getJSON 201
  withWebSockets [alice, alison, amy, bob] $ \[wsAlice, wsAlison, wsAmy, wsBob] -> do
    void $ deleteTeamMember team alice alex >>= getBody 202
    alexUId <- alex %. "id"
    do
      n <- awaitMatch isTeamMemberLeaveNotif wsAlice
      nPayload n %. "data.user" `shouldMatch` alexUId
    do
      t <- awaitMatch isTeamMemberLeaveNotif wsAlison
      nPayload t %. "data.user" `shouldMatch` alexUId
      assertConvUserDeletedNotif wsAlison alexId

    assertConvUserDeletedNotif wsAmy alexId

    do
      bindResponse (getConversation bob conv) $ \resp -> do
        resp.status `shouldMatchInt` 200
        mems <- resp.json %. "members.others" & asList
        memIds <- forM mems (%. "qualified_id")
        memIds `shouldMatchSet` [aliceId, alisonId, amyId]
      assertConvUserDeletedNotif wsBob alexId

testLeaveConversationSuccess :: (HasCallStack) => App ()
testLeaveConversationSuccess = do
  [alice, bob, chad, dee] <- createUsers [OwnDomain, OwnDomain, OtherDomain, OtherDomain]
  [aClient, bClient] <- forM [alice, bob] $ \user ->
    objId $ bindResponse (addClient user def) $ getJSON 201
  startDynamicBackends [def] $ \[dynDomain] -> do
    eve <- randomUser dynDomain def
    eClient <- objId $ bindResponse (addClient eve def) $ getJSON 201
    forM_ [bob, chad, dee, eve] $ connectTwoUsers alice
    conv <-
      postConversation
        alice
        ( defProteus
            { qualifiedUsers = [bob, chad, dee, eve]
            }
        )
        >>= getJSON 201
    void $ removeMember chad conv chad >>= getBody 200
    assertLeaveNotification chad conv alice aClient chad
    assertLeaveNotification chad conv bob bClient chad
    assertLeaveNotification chad conv eve eClient chad

testOnUserDeletedConversations :: (HasCallStack) => App ()
testOnUserDeletedConversations = do
  startDynamicBackends [def] $ \[dynDomain] -> do
    [ownDomain, otherDomain] <- forM [OwnDomain, OtherDomain] asString
    [alice, alex, bob, bart, chad] <- createUsers [ownDomain, ownDomain, otherDomain, otherDomain, dynDomain]
    forM_ [alex, bob, bart, chad] $ connectTwoUsers alice
    bobId <- bob %. "qualified_id"
    ooConvId <-
      getOne2OneConversation alice bobId Established >>= (%. "qualified_id")

    mainConvBefore <-
      postConversation alice (defProteus {qualifiedUsers = [alex, bob, bart, chad]})
        >>= getJSON 201

    void $ withWebSocket alex $ \ws -> do
      void $ deleteUser bob >>= getBody 200
      n <- awaitMatch isConvLeaveNotif ws
      n %. "payload.0.qualified_from" `shouldMatch` bobId
      n %. "payload.0.qualified_conversation" `shouldMatch` (mainConvBefore %. "qualified_id")

      do
        -- Bob is not in the one-to-one conversation with Alice any more
        resp <- getConversation alice ooConvId
        case resp.status of
          200 -> do
            conv <- getJSON 200 resp
            shouldBeEmpty $ conv %. "members.others"
          404 -> resp.json %. "label" `shouldMatch` ("no-conversation" :: String)
          status -> assertFailure $ "Unexpected status while fetching one-to-one conversation: " <> show status
      do
        -- Bob is not in the main conversation any more
        mainConvAfter <- getConversation alice (mainConvBefore %. "qualified_id") >>= getJSON 200
        mems <- mainConvAfter %. "members.others" & asList
        memIds <- for mems (%. "qualified_id")
        expectedIds <- for [alex, bart, chad] (%. "qualified_id")
        memIds `shouldMatchSet` expectedIds

testUpdateConversationByRemoteAdmin :: (HasCallStack) => App ()
testUpdateConversationByRemoteAdmin = do
  [alice, bob, charlie] <- createUsers [OwnDomain, OtherDomain, OtherDomain]
  connectTwoUsers alice bob
  connectTwoUsers alice charlie
  conv <-
    postConversation alice (defProteus {qualifiedUsers = [bob, charlie]})
      >>= getJSON 201
  void $ updateRole alice bob "wire_admin" (conv %. "qualified_id") >>= getBody 200
  void $ withWebSockets [alice, bob, charlie] $ \wss -> do
    void $ updateReceiptMode bob conv (41 :: Int) >>= getBody 200
    for_ wss $ \ws -> awaitMatch isReceiptModeUpdateNotif ws

testGuestCreatesConversation :: (HasCallStack) => App ()
testGuestCreatesConversation = do
  alice <- randomUser OwnDomain def {BrigI.activate = False}
  bindResponse (postConversation alice defProteus) $ \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "operation-denied"

testGuestLinksSuccess :: (HasCallStack) => App ()
testGuestLinksSuccess = do
  (user, _, tm : _) <- createTeam OwnDomain 2
  conv <- postConversation user (allowGuests defProteus) >>= getJSON 201
  (k, v) <- bindResponse (postConversationCode user conv Nothing Nothing) $ \resp -> do
    res <- getJSON 201 resp
    k <- res %. "data.key" & asString
    v <- res %. "data.code" & asString
    pure (k, v)
  bindResponse (getJoinCodeConv tm k v) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "id" `shouldMatch` (objQidObject conv & objId)

testGuestLinksExpired :: (HasCallStack) => App ()
testGuestLinksExpired = do
  withModifiedBackend
    def {galleyCfg = setField "settings.guestLinkTTLSeconds" (1 :: Int)}
    $ \domain -> do
      (user, _, tm : _) <- createTeam domain 2
      conv <- postConversation user (allowGuests defProteus) >>= getJSON 201
      (k, v) <- bindResponse (postConversationCode user conv Nothing Nothing) $ \resp -> do
        res <- getJSON 201 resp
        (,) <$> asString (res %. "data.key") <*> asString (res %. "data.code")
      -- let's wait a little longer than 1 second for the guest link to expire
      liftIO $ threadDelay (1_100_000)
      bindResponse (getJoinCodeConv tm k v) $ \resp -> do
        resp.status `shouldMatchInt` 404

testConversationWithLegacyFed :: (HasCallStack) => AnyFedDomain -> App ()
testConversationWithLegacyFed domain = do
  alice <- randomUser OwnDomain def
  bob <- randomUser domain def
  withAPIVersion 4 $ connectTwoUsers alice bob

  conv <-
    postConversation alice (defProteus {qualifiedUsers = [bob]})
      >>= getJSON 201

  withWebSocket bob $ \ws -> do
    void $ changeConversationName alice conv "foobar" >>= getJSON 200
    void $ awaitMatch isConvNameChangeNotif ws

testConversationWithoutFederation :: (HasCallStack) => App ()
testConversationWithoutFederation = withModifiedBackend
  (def {galleyCfg = removeField "federator" >=> removeField "rabbitmq"})
  $ \domain -> do
    [alice, bob] <- createAndConnectUsers [domain, domain]
    void $ postConversation alice (defProteus {qualifiedUsers = [bob]}) >>= getJSON 201

testPostConvWithUnreachableRemoteUsers :: App ()
testPostConvWithUnreachableRemoteUsers = do
  [alice, alex] <- createAndConnectUsers [OwnDomain, OtherDomain]
  resourcePool <- asks resourcePool
  runCodensity (acquireResources 2 resourcePool) $ \[unreachableBackend, reachableBackend] -> do
    runCodensity (startDynamicBackend reachableBackend mempty) $ \_ -> do
      unreachableUsers <- runCodensity (startDynamicBackend unreachableBackend mempty) $ \_ -> do
        let downDomain = unreachableBackend.berDomain
        ownDomain <- asString OwnDomain
        otherDomain <- asString OtherDomain
        void $ BrigI.createFedConn downDomain (BrigI.FedConn ownDomain "full_search" Nothing)
        void $ BrigI.createFedConn downDomain (BrigI.FedConn otherDomain "full_search" Nothing)
        users <- replicateM 3 (randomUser downDomain def)
        for_ users $ \user -> do
          connectUsers [alice, user]
          connectUsers [alex, user]
        -- creating the conv here would work.
        pure users

      reachableUsers <- replicateM 2 (randomUser reachableBackend.berDomain def)
      for_ reachableUsers $ \user -> do
        connectUsers [alice, user]
        connectUsers [alex, user]

      withWebSockets [alice, alex] $ \[wssAlice, wssAlex] -> do
        -- unreachableBackend is still allocated, but the backend is down.  creating the conv here doesn't work.
        let payload = defProteus {name = Just "some chat", qualifiedUsers = [alex] <> reachableUsers <> unreachableUsers}
        postConversation alice payload >>= assertStatus 533

        convs <- getAllConvs alice
        for_ convs $ \conv -> conv %. "type" `shouldNotMatchInt` 0
        assertNoEvent 2 wssAlice
        assertNoEvent 2 wssAlex

testNoFederationWithProteus :: (HasCallStack) => App ()
testNoFederationWithProteus = do
  withModifiedBackend
    ( def
        { galleyCfg = \conf ->
            conf & setField "settings.federationProtocols" ["mls"]
        }
    )
    $ \domain -> do
      charlieDomain <- asString $ make OwnDomain
      [alice, alex, arnold, bob] <- createAndConnectUsers [domain, domain, domain, charlieDomain]

      do
        conv <- postConversation alice defProteus {qualifiedUsers = [alex]} >>= getJSON 201
        bindResponse (addMembers alice conv def {users = [bob]}) $ \resp -> do
          resp.status `shouldMatchInt` 409
          resp.json %. "label" `shouldMatch` "federation-disabled-for-protocol"
        void $ addMembers alice conv def {users = [arnold]} >>= getJSON 200

      bindResponse (postConversation alice defProteus {qualifiedUsers = [bob]}) $ \resp -> do
        resp.status `shouldMatchInt` 409
        resp.json %. "label" `shouldMatch` "federation-disabled-for-protocol"

      void $ postConversation bob defProteus {qualifiedUsers = [alice]} >>= getJSON 201

testGetConversationInternal :: (HasCallStack) => App ()
testGetConversationInternal = do
  (owner, tid, mems) <- createTeam OwnDomain 2
  conv <- postConversation owner (defProteus {team = Just tid, qualifiedUsers = mems}) >>= getJSON 201
  I.getConversation conv `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "qualified_id" `shouldMatch` objQidObject conv
    members <- resp.json %. "members.others" & asList
    memberIds <- for members (%. "qualified_id")
    memberIds `shouldMatchSet` (for (owner : mems) (%. "qualified_id"))
    lookupField resp.json "members.self" `shouldMatch` (Nothing @Value)

testGetSelfMember :: (HasCallStack) => App ()
testGetSelfMember = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OtherDomain]
  conv <-
    postConversation alice (defProteus {qualifiedUsers = [bob], newUsersRole = "wire_member"})
      >>= getJSON 201
  bindResponse (getSelfMember alice conv) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "conversation_role" `shouldMatch` "wire_admin"
    resp.json %. "hidden" `shouldMatch` False
    resp.json %. "hidden_ref" `shouldMatch` Null
    resp.json %. "otr_archived" `shouldMatch` False
    resp.json %. "otr_archived_ref" `shouldMatch` Null
    resp.json %. "otr_muted_ref" `shouldMatch` Null
    resp.json %. "otr_muted_status" `shouldMatch` Null
    resp.json %. "qualified_id" `shouldMatch` (alice %. "qualified_id")
    resp.json %. "service" `shouldMatch` Null
    resp.json %. "status" `shouldMatchInt` 0
    resp.json %. "status_ref" `shouldMatch` "0.0"

  bindResponse (getSelfMember bob conv) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "conversation_role" `shouldMatch` "wire_member"
    resp.json %. "hidden" `shouldMatch` False
    resp.json %. "hidden_ref" `shouldMatch` Null
    resp.json %. "otr_archived" `shouldMatch` False
    resp.json %. "otr_archived_ref" `shouldMatch` Null
    resp.json %. "otr_muted_ref" `shouldMatch` Null
    resp.json %. "otr_muted_status" `shouldMatch` Null
    resp.json %. "qualified_id" `shouldMatch` (bob %. "qualified_id")
    resp.json %. "service" `shouldMatch` Null
    resp.json %. "status" `shouldMatchInt` 0
    resp.json %. "status_ref" `shouldMatch` "0.0"

testReplaceMembers :: (HasCallStack) => App ()
testReplaceMembers = do
  [alice, bob, charlie, dylan] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain, OwnDomain]
  conv <- postConversation alice (defProteus {qualifiedUsers = [bob, charlie]}) >>= getJSON 201

  -- Replace members: remove bob, add dylan, keep charlie
  [charlieId, dylanId] <- for [charlie, dylan] (%. "qualified_id")
  bindResponse (replaceMembers alice conv def {users = [charlieId, dylanId]}) $ \resp -> do
    resp.status `shouldMatchInt` 200

  -- Verify conversation members
  bindResponse (getConversation dylan conv) $ \resp -> do
    resp.status `shouldMatchInt` 200
    mems <- resp.json %. "members.others" & asList
    memIds <- forM mems (%. "qualified_id")
    memIds `shouldMatchSet` [charlieId]

testReplaceMembersUnchanged :: (HasCallStack) => App ()
testReplaceMembersUnchanged = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  conv <- postConversation alice (defProteus {qualifiedUsers = [bob, charlie]}) >>= getJSON 201

  -- Replace members with the same set
  [bobId, charlieId] <- for [bob, charlie] (%. "qualified_id")
  bindResponse (replaceMembers alice conv def {users = [bobId, charlieId]}) $ \resp -> do
    resp.status `shouldMatchInt` 200

testReplaceMembersEmptyConversation :: (HasCallStack) => App ()
testReplaceMembersEmptyConversation = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  conv <- postConversation alice defProteus >>= getJSON 201

  -- Start with empty conversation, add members via replace
  [bobId, charlieId] <- for [bob, charlie] (%. "qualified_id")
  bindResponse (replaceMembers alice conv def {users = [bobId, charlieId]}) $ \resp -> do
    resp.status `shouldMatchInt` 200

  -- Verify conversation members
  bindResponse (getConversation charlie conv) $ \resp -> do
    resp.status `shouldMatchInt` 200
    mems <- resp.json %. "members.others" & asList
    memIds <- forM mems (%. "qualified_id")
    memIds `shouldMatchSet` [bobId]

testReplaceMembersPermissionDenied :: (HasCallStack) => App ()
testReplaceMembersPermissionDenied = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  conv <- postConversation alice (defProteus {qualifiedUsers = [bob, charlie], newUsersRole = "wire_member"}) >>= getJSON 201

  -- Try to replace members as non-admin bob (who has wire_member role)
  charlieId <- charlie %. "qualified_id"
  bindResponse (replaceMembers bob conv def {users = [charlieId]}) $ \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "action-denied"

testReplaceMembersConvNotFound :: (HasCallStack) => App ()
testReplaceMembersConvNotFound = do
  alice <- randomUser OwnDomain def
  bob <- randomUser OwnDomain def
  connectTwoUsers alice bob

  -- Create a fake conversation ID
  domain <- objDomain alice
  let fakeConv = object ["qualified_id" .= object ["id" .= ("00000000-0000-0000-0000-000000000000" :: String), "domain" .= domain]]

  bobId <- bob %. "qualified_id"
  bindResponse (replaceMembers alice fakeConv def {users = [bobId]}) $ \resp -> do
    resp.status `shouldMatchInt` 404
    resp.json %. "label" `shouldMatch` "no-conversation"

testReplaceMembersConvNotFoundOtherDomain :: (HasCallStack) => App ()
testReplaceMembersConvNotFoundOtherDomain = do
  alice <- randomUser OwnDomain def
  bob <- randomUser OwnDomain def
  connectTwoUsers alice bob

  -- Create a fake conversation ID
  let fakeConv = object ["qualified_id" .= object ["id" .= ("00000000-0000-0000-0000-000000000000" :: String), "domain" .= ("other.example.com" :: String)]]

  bobId <- bob %. "qualified_id"
  bindResponse (replaceMembers alice fakeConv def {users = [bobId]}) $ \resp -> do
    resp.status `shouldMatchInt` 422
    resp.json %. "label" `shouldMatch` "federation-not-implemented"

-- | Meeting conversations must not leak their @group_conv_type@ through legacy
-- (< V16) conversation endpoints (WPB-26626).
testMeetingGroupConvTypeHiddenInLegacy :: (HasCallStack) => App ()
testMeetingGroupConvTypeHiddenInLegacy = do
  (owner, tid, _members) <- createTeam OwnDomain 1
  conv <-
    postConversation owner (defProteus {team = Just tid, groupConvType = Just "meeting"})
      >>= getJSON 201
  convQid <- conv %. "qualified_id"
  convIdStr <- convQid %. "id" & asString

  -- getConversation: V15 (legacy) hides meeting conversations entirely (404);
  -- V9 (legacy, OwnConversation-shaped response) hides them too; V16+ exposes them.
  bindResponse (getConversationVersioned (ExplicitVersion 15) owner conv) $ \resp -> do
    resp.status `shouldMatchInt` 404
    resp.json %. "label" `shouldMatch` ("no-conversation" :: String)

  bindResponse (getConversationVersioned (ExplicitVersion 9) owner conv) $ \resp -> do
    resp.status `shouldMatchInt` 404
    resp.json %. "label" `shouldMatch` ("no-conversation" :: String)

  bindResponse (getConversation owner conv) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "group_conv_type" `shouldMatch` ("meeting" :: String)

  -- getConversations (legacy V1/V2 batch GET by ids): meeting conversations are
  -- filtered out of the returned list, consistent with the single-GET hide.
  bindResponse (getConversationsVersioned (ExplicitVersion 2) owner convIdStr) $ \resp -> do
    resp.status `shouldMatchInt` 200
    found <- resp.json %. "conversations" & asList
    shouldBeEmpty found

  -- listConversations: V15 (legacy) excludes meeting conversations from found,
  -- V16+ includes them.
  bindResponse (listConversationsVersioned (ExplicitVersion 15) owner [convQid]) $ \resp -> do
    resp.status `shouldMatchInt` 200
    found <- resp.json %. "found" & asList
    shouldBeEmpty found

  bindResponse (listConversations owner [convQid]) $ \resp -> do
    resp.status `shouldMatchInt` 200
    found <- resp.json %. "found" & asList
    length (found :: [Value]) `shouldMatchInt` 1

-- | Verify that the MLS self-conversation endpoint returns the correct
-- @group_conv_type@ at both V15 (legacy) and V16+ (WPB-26626).
testMLSSelfConversationGroupConvType :: (HasCallStack) => App ()
testMLSSelfConversationGroupConvType = do
  owner <- randomUser OwnDomain def
  client <- createMLSClient def owner
  void $ uploadNewKeyPackage def client

  -- V15 (legacy): group_conv_type should be "group_conversation"
  bindResponse (getSelfConversationVersioned (ExplicitVersion 15) client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "group_conv_type" `shouldMatch` ("group_conversation" :: String)

  -- V16+ (current): same value, full type
  bindResponse (getSelfConversation client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "group_conv_type" `shouldMatch` ("group_conversation" :: String)

-- | Verify that the MLS one-to-one conversation endpoint returns the correct
-- @group_conv_type@ at both V15 (legacy) and V16+ (WPB-26626).
testMLSOne2OneConversationGroupConvType :: (HasCallStack) => App ()
testMLSOne2OneConversationGroupConvType = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]

  -- V15 (legacy): group_conv_type should be "group_conversation"
  bindResponse (getMLSOne2OneConversationVersioned (ExplicitVersion 15) alice bob) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "conversation" %. "group_conv_type" `shouldMatch` ("group_conversation" :: String)

  -- V16+ (current): same value, full type
  bindResponse (getMLSOne2OneConversation alice bob) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "conversation" %. "group_conv_type" `shouldMatch` ("group_conversation" :: String)
