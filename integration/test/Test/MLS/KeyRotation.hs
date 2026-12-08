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
import qualified Crypto.PubKey.Ed25519 as Ed25519
import MLS.Util
import SetupHelpers
import Testlib.Prekeys (getLastPrekey)
import Testlib.Prelude

-- | Key rotation is only supported for Ed25519 by the test helpers.
rotationSuite :: Ciphersuite
rotationSuite = Ciphersuite "0x0001"

createRotationClient :: (HasCallStack) => CredentialType -> Value -> App ClientIdentity
createRotationClient credType = createMLSClient def {ciphersuites = [rotationSuite], credType}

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
  alice1 <- createRotationClient X509CredentialType alice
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
      updateClient recreated def {mlsPublicKeys = Just rotation.publicKeys} >>= assertSuccess
      recreated `shouldHaveKeyPackages` 0
      void $ uploadNewKeyPackage rotationSuite recreated
      recreated `shouldHaveKeyPackages` 1

testRotateMLSKeyRetry :: (HasCallStack) => App ()
testRotateMLSKeyRetry = do
  alice <- randomUser OwnDomain def
  alice1 <- createRotationClient X509CredentialType alice
  replicateM_ 2 (uploadNewKeyPackage rotationSuite alice1)

  rotation <- rotateMLSKey rotationSuite alice1
  replicateM_ 2 $ updateClient alice1 (rotationUpdate rotation) >>= assertSuccess

  alice1 `shouldHaveMLSPublicKeys` rotation.publicKeys
  alice1 `shouldHaveKeyPackages` 1

testRotateMLSKeyInvalidSignature :: (HasCallStack) => App ()
testRotateMLSKeyInvalidSignature = do
  alice <- randomUser OwnDomain def
  alice1 <- createRotationClient X509CredentialType alice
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
  alice1 <- createRotationClient BasicCredentialType alice

  rotation <- rotateMLSKey rotationSuite alice1
  shouldFailRotation (updateClient alice1 (rotationUpdate rotation))

testRotateMLSKeyWithoutPublicKey :: (HasCallStack) => App ()
testRotateMLSKeyWithoutPublicKey = do
  alice <- randomUser OwnDomain def
  alice1 <- createRotationClient X509CredentialType alice

  rotation <- rotateMLSKey rotationSuite alice1
  shouldFailRotation (updateClient alice1 def {mlsKeyRotations = Just rotation.rotations})
