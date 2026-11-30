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

-- | Rotation of x509 credentials.
--
-- An MLS client is identified by its 'ClientIdentity', which for x509
-- credentials is carried in the subject alternative name of the certificate.
-- Over its lifetime a client may hold several certificates, and each new
-- certificate must come with a fresh signature key pair: renewing a
-- certificate while keeping the old key pair does not recover from a key
-- compromise.
--
-- The backend pins the signature key of each client, so replacing it by
-- updating the client requires a proof of possession of both keys (see
-- 'MLS.KeyRotation'). These tests
-- check that a client which rotates its x509 credential this way keeps being
-- treated as the same client, and that the key cannot be replaced without
-- such a proof.
--
-- Basic credentials cannot be rotated: a basic credential has no identity
-- other than its key.
--
-- FUTUREWORK: rotating the credential of a client which is already a member
-- of a group, which mls-test-cli does not support.
module Test.MLS.CredentialRotation where

import API.Brig
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as B8
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import MLS.KeyRotation
import MLS.Util
import SetupHelpers
import Testlib.Prelude

-- | After rotating its x509 credential, a client can register its new
-- signature key with the backend. Key packages signed with the old key are
-- deleted and rejected, and only key packages signed with the new key are
-- accepted.
testRotateX509CredentialKeyPackages :: (HasCallStack) => Ciphersuite -> App ()
testRotateX509CredentialKeyPackages suite = do
  let scheme = csSignatureScheme suite
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient (x509Client suite) alice

  replicateM_ 2 $ uploadNewKeyPackage suite alice1
  -- a key package signed with the old key, which is never uploaded
  (oldKp, _) <- generateKeyPackage alice1 suite

  rotation <- prepareX509Rotation suite alice1
  assertBool "rotation must generate a new signature key" (rotation.newKey /= rotation.oldKey)

  rotate suite alice1 rotation >>= assertSuccess

  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" %. scheme `shouldMatch` b64 rotation.newKey

  -- key packages signed with the old key are no longer available
  bindResponse (countKeyPackages suite alice1) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "count" `shouldMatchInt` 0

  -- key packages signed with the old key are rejected
  bindResponse (uploadKeyPackages alice1 [oldKp]) $ \resp -> do
    resp.status `shouldMatchInt` 400
    resp.json %. "label" `shouldMatch` "mls-protocol-error"

  -- key packages signed with the new key are accepted
  void $ uploadNewKeyPackage suite alice1
  bindResponse (countKeyPackages suite alice1) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "count" `shouldMatchInt` 1

-- | After rotating its x509 credential, a client can be added to a
-- conversation with a key package signed by its new key, and can then commit
-- as the same client.
testRotateX509CredentialJoinConversation :: (HasCallStack) => Ciphersuite -> App ()
testRotateX509CredentialJoinConversation suite = do
  [alice, bob] <- createAndConnectUsers [OwnDomain, OwnDomain]
  [alice1, bob1] <- traverse (createMLSClient (x509Client suite)) [alice, bob]

  -- bob1's original signature key was registered when the client was created
  rotation <- prepareX509Rotation suite bob1
  rotate suite bob1 rotation >>= assertSuccess
  void $ uploadNewKeyPackage suite bob1

  convId <- createNewGroup suite alice1
  resp <- createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
  event <- resp %. "events" & asList >>= assertOne
  event %. "type" `shouldMatch` "conversation.member-join"
  event %. "data.users.0.qualified_id" `shouldMatch` (bob %. "qualified_id")

  -- An empty commit carries an update path whose leaf node is signed with the
  -- new key; galley checks that key against the one registered in brig.
  -- Application messages would not do: their signatures are never checked by
  -- the backend.
  void $ createPendingProposalCommit convId bob1 >>= sendAndConsumeCommitBundle

-- | Without a signature by the registered key, or without any proof, the key
-- cannot be replaced, and nothing else of the update is applied.
testRotateX509CredentialRequiresOldKey :: (HasCallStack) => App ()
testRotateX509CredentialRequiresOldKey = do
  let suite = def
      scheme = csSignatureScheme suite
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient (x509Client def) alice
  label <- getClient alice alice1.client >>= getJSON 200 >>= flip lookupField "label"
  rotation <- prepareX509Rotation suite alice1

  -- signed with the new key instead of the registered one
  newPrivateKey <- signaturePrivateKey suite alice1
  forged <- signKeyRotation suite newPrivateKey alice1 rotation.oldKey rotation.newKey
  rotateMLSPublicKeyWith ["label" .= ("forged" :: String)] alice1 alice1.client scheme (Just rotation.newKey) rotation.keyPackage forged
    >>= assertLabel 400 "mls-invalid-key-rotation"

  updateClient alice1 def {mlsPublicKeys = Just (object [scheme .= b64 rotation.newKey]), label = Just "duplicate"}
    >>= assertLabel 400 "mls-duplicate-public-key"

  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" %. scheme `shouldMatch` b64 rotation.oldKey
    newLabel <- lookupField resp.json "label"
    assertBool "the label must not change" (newLabel == label)

-- | A rotation request can be retried, e.g. when its response was lost: it
-- changes nothing more, and keeps the key packages signed with the new key.
-- After a further rotation, it is refused: the signature is no longer by the
-- registered key.
testRotateX509CredentialReplay :: (HasCallStack) => App ()
testRotateX509CredentialReplay = do
  let suite = def
      scheme = csSignatureScheme suite
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient (x509Client suite) alice
  rotation <- prepareX509Rotation suite alice1
  rotate suite alice1 rotation >>= assertSuccess
  void $ uploadNewKeyPackage suite alice1

  rotate suite alice1 rotation >>= assertSuccess
  bindResponse (countKeyPackages suite alice1) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "count" `shouldMatchInt` 1

  next <- prepareX509Rotation suite alice1
  rotate suite alice1 next >>= assertSuccess
  rotate suite alice1 rotation >>= assertLabel 400 "mls-invalid-key-rotation"
  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" %. scheme `shouldMatch` b64 next.newKey

-- | The key package must carry a credential for the rotated client, even when
-- the signature by the registered key is valid.
testRotateX509CredentialOtherClientKeyPackage :: (HasCallStack) => App ()
testRotateX509CredentialOtherClientKeyPackage = do
  let suite = def
  alice <- randomUser OwnDomain def
  [alice1, alice2] <- replicateM 2 $ createMLSClient (x509Client def) alice
  oldKey <- mlscli Nothing suite alice1 ["public-key"] Nothing
  oldPrivateKey <- signaturePrivateKey suite alice1
  otherKey <- mlscli Nothing suite alice2 ["public-key"] Nothing
  (otherKp, _) <- generateKeyPackage alice2 suite
  sig <- signKeyRotation suite oldPrivateKey alice1 oldKey otherKey
  rotate suite alice1 X509Rotation {oldKey, newKey = otherKey, keyPackage = otherKp, signature = sig} >>= assertLabel 400 "mls-invalid-key-rotation"

-- | Basic credentials cannot be rotated, even with a valid proof of
-- possession of the registered key and of a new key.
testRotateBasicCredential :: (HasCallStack) => App ()
testRotateBasicCredential = do
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def alice
  rotation <- prepareRotationWith rotateCredential def alice1
  assertBool "rotation must generate a new signature key" (rotation.newKey /= rotation.oldKey)
  rotate def alice1 rotation >>= assertLabel 400 "mls-invalid-key-rotation"

-- | A user cannot rotate the key of another user's client.
testRotateX509CredentialOtherUser :: (HasCallStack) => App ()
testRotateX509CredentialOtherUser = do
  [alice, bob] <- replicateM 2 $ randomUser OwnDomain def
  alice1 <- createMLSClient (x509Client def) alice
  rotation <- prepareX509Rotation def alice1
  rotateMLSPublicKey bob alice1.client (csSignatureScheme def) (Just rotation.newKey) rotation.keyPackage rotation.signature
    >>= assertLabel 404 "client-not-found"

-- | Only a registered key can be rotated; the first key is registered
-- without a proof.
testRotateUnregisteredKey :: (HasCallStack) => App ()
testRotateUnregisteredKey = do
  alice <- randomUser OwnDomain def
  alice1 <- createWireClient alice def
  setClientGroupState alice1 ClientGroupState {groups = mempty, keystore = mempty, credType = X509CredentialType}
  rotation <- prepareX509Rotation def alice1
  rotate def alice1 rotation >>= assertLabel 400 "mls-invalid-key-rotation"
  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    key <- lookupField resp.json ("mls_public_keys." <> csSignatureScheme def)
    assertBool "no key must be registered" (isNothing key)

-- | The proof only allows the key it was made for to replace the registered
-- key: the key given in mls_public_keys must be the one of the key package.
testRotateX509CredentialOtherKey :: (HasCallStack) => App ()
testRotateX509CredentialOtherKey = do
  let suite = def
      scheme = csSignatureScheme suite
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient (x509Client suite) alice
  rotation <- prepareX509Rotation suite alice1
  for_ [Just (B8.pack "not the new key"), Nothing] $ \key ->
    rotateMLSPublicKey alice1 alice1.client scheme key rotation.keyPackage rotation.signature
      >>= assertLabel 400 "mls-invalid-key-rotation"
  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" %. scheme `shouldMatch` b64 rotation.oldKey

-- | Rotating the key of one signature scheme leaves the key and the key
-- packages of the other schemes alone, and a proof is only valid for the
-- scheme of its key package.
testRotateX509CredentialOtherScheme :: (HasCallStack) => App ()
testRotateX509CredentialOtherScheme = do
  let p256 = def
      ed25519 = Ciphersuite "0x0001"
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient def {ciphersuites = [p256, ed25519], credType = X509CredentialType} alice
  for_ [p256, ed25519] $ \suite -> uploadNewKeyPackage suite alice1
  ed25519Key <- mlscli Nothing ed25519 alice1 ["public-key"] Nothing
  rotation <- prepareX509Rotation p256 alice1

  -- a P256 proof given for the Ed25519 key
  rotate ed25519 alice1 rotation >>= assertLabel 400 "mls-invalid-key-rotation"

  rotate p256 alice1 rotation >>= assertSuccess
  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" %. csSignatureScheme p256 `shouldMatch` b64 rotation.newKey
    resp.json %. "mls_public_keys" %. csSignatureScheme ed25519 `shouldMatch` b64 ed25519Key
  for_ [(p256, 0), (ed25519, 1)] $ \(suite, count) ->
    bindResponse (countKeyPackages suite alice1) $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "count" `shouldMatchInt` count

-- | One update can rotate the key of a scheme and add a key for another
-- scheme: both are written together.
testRotateX509CredentialAndAddKey :: (HasCallStack) => App ()
testRotateX509CredentialAndAddKey = do
  let p256 = def
      ed25519 = Ciphersuite "0x0001"
  alice <- randomUser OwnDomain def
  alice1 <- createMLSClient (x509Client p256) alice
  ed25519Key <- mlscli Nothing ed25519 alice1 ["public-key"] Nothing
  rotation <- prepareX509Rotation p256 alice1
  let keys = object [csSignatureScheme p256 .= b64 rotation.newKey, csSignatureScheme ed25519 .= b64 ed25519Key]
  rotateMLSPublicKeyWith ["mls_public_keys" .= keys] alice1 alice1.client (csSignatureScheme p256) Nothing rotation.keyPackage rotation.signature
    >>= assertSuccess
  bindResponse (getClient alice alice1.client) $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "mls_public_keys" `shouldMatch` keys

-- | Replace the registered key of a client with the key of a rotation.
rotate :: (HasCallStack) => Ciphersuite -> ClientIdentity -> X509Rotation -> App Response
rotate suite cid r =
  rotateMLSPublicKey cid cid.client (csSignatureScheme suite) (Just r.newKey) r.keyPackage r.signature

x509Client :: Ciphersuite -> InitMLSClient
x509Client suite = def {ciphersuites = [suite], credType = X509CredentialType}

b64 :: ByteString -> Text
b64 = T.decodeUtf8 . Base64.encode
