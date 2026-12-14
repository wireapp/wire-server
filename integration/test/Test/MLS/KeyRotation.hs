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

module Test.MLS.KeyRotation where

import API.Brig
import qualified API.BrigCommon as BrigCommon
import API.Galley (postMLSMessage)
import qualified Crypto.PubKey.Ed25519 as Ed25519
import MLS.Util
import Notifications (isNewMLSMessageNotif, isNotifConvId)
import SetupHelpers
import Testlib.Prekeys (getLastPrekey)
import Testlib.Prelude

-- | Key rotation is only supported for Ed25519 by the test helpers.
rotationSuite :: Ciphersuite
rotationSuite = Ciphersuite "0x0001"

rotationUpdate :: MLSKeyRotation -> UpdateClient
rotationUpdate rotation =
  def
    { mlsPublicKeys = Just rotation.publicKeys,
      mlsKeyRotations = Just rotation.rotations
    }

shouldHaveMLSPublicKeys :: (HasCallStack) => ClientIdentity -> Value -> App ()
shouldHaveMLSPublicKeys cid keys =
  bindResponse (getClient cid cid.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" `shouldMatch` keys

shouldFailRotation :: (HasCallStack) => App Response -> App ()
shouldFailRotation req =
  bindResponse req $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"

shouldHaveKeyPackages :: (HasCallStack) => ClientIdentity -> Int -> App ()
shouldHaveKeyPackages cid n =
  bindResponse (countKeyPackages rotationSuite cid) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "count" `shouldMatchInt` n

testRotateMLSKey :: (HasCallStack) => App ()
testRotateMLSKey = do
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} alice
  replicateM_ 3 (uploadNewKeyPackage rotationSuite alice1)
  (oldKeyPackage, _) <- generateKeyPackage alice1 rotationSuite

  rotation <- rotateMLSKey rotationSuite alice1
  updateClient alice1 (rotationUpdate rotation) >>= assertSuccess

  alice1 `shouldHaveMLSPublicKeys` rotation.publicKeys

  -- only the key package of the rotation is left
  alice1 `shouldHaveKeyPackages` 1
  bindResponse (claimKeyPackages rotationSuite alice alice) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "key_packages.0.key_package_ref" `shouldMatch` rotation.keyPackageRef

  shouldFailRotation (uploadKeyPackages alice1 [oldKeyPackage])

  -- key packages signed with the new key can be uploaded
  void $ uploadNewKeyPackage rotationSuite alice1
  alice1 `shouldHaveKeyPackages` 1

-- A client may still have the old credential in several conversations when
-- its key package rotation is accepted. Each conversation must self-update
-- with the signer matching its own leaf node.
testRotationUpdatesMultipleConversations :: (HasCallStack) => App ()
testRotationUpdatesMultipleConversations = do
  [alice, bob, charlie] <- createAndConnectUsers [OwnDomain, OwnDomain, OwnDomain]
  alice1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} alice
  bob1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} bob
  charlie1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} charlie
  void $ uploadNewKeyPackage rotationSuite bob1
  void $ uploadNewKeyPackage rotationSuite charlie1

  firstConv <- createNewGroup rotationSuite alice1
  secondConv <- createNewGroup rotationSuite alice1
  void $ createAddCommit alice1 firstConv [bob] >>= sendAndConsumeCommitBundle
  void $ createAddCommit alice1 secondConv [charlie] >>= sendAndConsumeCommitBundle

  rotation <- rotateMLSKey rotationSuite alice1
  updateClient alice1 (rotationUpdate rotation) >>= assertSuccess

  -- The pinned MLS test client verifies member commits with the update path's
  -- key. Core Crypto signs rotation commits with the sender's previous key.
  -- Check that Galley accepts each commit and delivers the next encrypted
  -- application message to the peer. The peer does not decrypt the message.
  for_ [(firstConv, bob, bob1), (secondConv, charlie, charlie1)] $ \(conv, peerUser, peer) -> do
    void $ createSelfUpdateCommit alice1 conv >>= sendCommitBundle
    withWebSocket peer $ \ws -> do
      msg <- createApplicationMessage conv alice1 "hello after rotation"
      void $ postMLSMessage msg.sender msg.message >>= getJSON 201
      notif <-
        awaitMatch
          ( \n ->
              isNewMLSMessageNotif n
                &&~ isNotifConvId conv n
                &&~ ((== msg.message) <$> (n %. "payload.0.data" >>= asByteString))
          )
          ws
      notif %. "payload.0.from" `shouldMatch` alice1.user

    -- A second device can join using the updated GroupInfo from Galley.
    -- Only Alice consumes the join commit here, since the original peer
    -- still has its group state from before the rotation.
    newPeer <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} peerUser
    joinCommit <- createExternalCommit conv newPeer Nothing
    void $ sendCommitBundle joinCommit
    void $ mlsCliConsume conv rotationSuite alice1 joinCommit.message

    withWebSocket newPeer $ \ws -> do
      msg <- createApplicationMessage conv alice1 "hello to the new device"
      void $ postMLSMessage msg.sender msg.message >>= getJSON 201
      void $ consumeMessageNoExternal rotationSuite newPeer msg ws

testRotationInvalidatesEveryCipherSuite :: (HasCallStack) => App ()
testRotationInvalidatesEveryCipherSuite = rotationInvalidatesEveryCipherSuite "cassandra"

testPostgresRotationInvalidatesEveryCipherSuite :: (HasCallStack) => App ()
testPostgresRotationInvalidatesEveryCipherSuite = rotationInvalidatesEveryCipherSuite "postgresql"

rotationInvalidatesEveryCipherSuite :: (HasCallStack) => String -> App ()
rotationInvalidatesEveryCipherSuite storage =
  withModifiedBackend
    ( def
        { brigCfg = \config ->
            config
              & setField "optSettings.publishMlsKeyRevisions" (Bool True)
              & setField "postgresMigration.clients" storage
              & setField "postgresMigration.mlsKeyPackages" storage
        }
    )
    $ \domain -> do
      let otherSuite = Ciphersuite "0x0002"
      alice <- randomUser domain def
      lastKey <- getLastPrekey
      let registration = def {BrigCommon.lastPrekey = Just lastKey}
      alice1 <- createMLSClient def {ciphersuites = [rotationSuite, otherSuite], credType = X509CredentialType, clientArgs = registration} alice
      void $ uploadNewKeyPackage otherSuite alice1
      (oldKeyPackage, _) <- generateKeyPackage alice1 rotationSuite

      rotation <- rotateMLSKey rotationSuite alice1
      updateClient alice1 (rotationUpdate rotation) >>= assertSuccess

      bindResponse (countKeyPackages otherSuite alice1) $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "count" `shouldMatchInt` 0
      shouldFailRotation (uploadKeyPackages alice1 [oldKeyPackage])
      alice1 `shouldHaveKeyPackages` 1
      bindResponse (claimKeyPackages rotationSuite alice alice) $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "key_packages.0.key_package_ref" `shouldMatch` rotation.keyPackageRef
      updateClient alice1 (rotationUpdate rotation) >>= assertSuccess
      alice1 `shouldHaveKeyPackages` 0
      void $ uploadNewKeyPackage rotationSuite alice1
      alice1 `shouldHaveKeyPackages` 1

      deleteClient alice alice1.client >>= assertSuccess
      recreated <- createWireClient alice registration
      recreated.client `shouldMatch` alice1.client
      recreatedKeys <- initMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} recreated
      recreatedKeys `shouldNotMatch` rotation.publicKeys
      recreated `shouldHaveKeyPackages` 0
      newRef <- uploadNewKeyPackage rotationSuite recreated
      bindResponse (claimKeyPackages rotationSuite alice alice) $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "key_packages.0.key_package_ref" `shouldMatch` newRef
      recreated `shouldHaveKeyPackages` 0

testRotateMLSKeyRetry :: (HasCallStack) => App ()
testRotateMLSKeyRetry = do
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} alice
  replicateM_ 2 (uploadNewKeyPackage rotationSuite alice1)

  rotation <- rotateMLSKey rotationSuite alice1
  replicateM_ 2 $ updateClient alice1 (rotationUpdate rotation) >>= assertSuccess

  alice1 `shouldHaveMLSPublicKeys` rotation.publicKeys
  alice1 `shouldHaveKeyPackages` 1

testRotateMLSKeyInvalidSignature :: (HasCallStack) => App ()
testRotateMLSKeyInvalidSignature = do
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} alice
  replicateM_ 2 (uploadNewKeyPackage rotationSuite alice1)
  registeredKeys <- getClient alice1 alice1.client >>= getJSON 200 >>= (%. "mls_public_keys")

  otherKey <- liftIO Ed25519.generateSecretKey
  rotation <- rotateMLSKeySignedWith rotationSuite alice1 otherKey
  shouldFailRotation (updateClient alice1 (rotationUpdate rotation))

  alice1 `shouldHaveMLSPublicKeys` registeredKeys
  alice1 `shouldHaveKeyPackages` 2

testRotateMLSKeyBasicCredential :: (HasCallStack) => App ()
testRotateMLSKeyBasicCredential = do
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = BasicCredentialType} alice

  rotation <- rotateMLSKey rotationSuite alice1
  shouldFailRotation (updateClient alice1 (rotationUpdate rotation))

testRotateMLSKeyWithoutPublicKey :: (HasCallStack) => App ()
testRotateMLSKeyWithoutPublicKey = do
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [rotationSuite], credType = X509CredentialType} alice

  rotation <- rotateMLSKey rotationSuite alice1
  shouldFailRotation (updateClient alice1 def {mlsKeyRotations = Just rotation.rotations})
