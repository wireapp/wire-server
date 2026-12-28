-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it
-- under the terms of the GNU Affero General Public License as published by the
-- Free Software Foundation, either version 3 of the License, or (at your
-- option) any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.ConversationSubsystem.MLS.ProposalSpec (spec) where

import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.ByteArray qualified as BA
import Data.Domain (Domain (..))
import Data.Id
import Data.Qualified
import Data.Set qualified as Set
import Data.Time (UTCTime (..), fromGregorian)
import Data.UUID qualified as UUID
import Galley.Types.Error (InternalError)
import Imports
import Polysemy
import Polysemy.Error (Error, runError)
import Polysemy.Input (runInputConst)
import Polysemy.State (State, modify, runState)
import Test.Hspec
import Test.QuickCheck (arbitrary, generate)
import Wire.API.Conversation
import Wire.API.Conversation.Protocol
import Wire.API.Conversation.Role (roleNameWireMember)
import Wire.API.Error
import Wire.API.Error.Galley
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error
import Wire.API.MLS.AuthenticatedContent
import Wire.API.MLS.Capabilities
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.LeafNode
import Wire.API.MLS.Message
import Wire.API.MLS.Proposal
import Wire.API.MLS.ProtocolVersion
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.API.User.Client
import Wire.BackendNotificationQueueAccess (BackendNotificationQueueAccess)
import Wire.BrigAPIAccess (BrigAPIAccess (..))
import Wire.ConversationStore (ConversationStore)
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.MLS.IncomingMessage
import Wire.ConversationSubsystem.MLS.Proposal
import Wire.ExternalAccess (ExternalAccess)
import Wire.FederationAPIAccess (FederationAPIAccess (..))
import Wire.LegalHoldStore (LegalHoldStore)
import Wire.MockInterpreters.TinyLog (noopLogger)
import Wire.NotificationSubsystem (NotificationSubsystem)
import Wire.ProposalStore
import Wire.Sem.Now (Now)
import Wire.StoredConversation
import Wire.TeamCollaboratorsSubsystem (TeamCollaboratorsSubsystem)
import Wire.TeamStore (TeamStore)

-- | What became of a proposal that was submitted to 'processProposal'.
data Outcome
  = Accepted
  | IdentityMismatch
  | UnsupportedProposal
  | ProtocolError
  | ConvNotVisible
  | UnsupportedMessage
  | BackendUnreachable
  | OtherError
  deriving stock (Eq, Show)

spec :: Spec
spec = describe "Wire.ConversationSubsystem.MLS.Proposal" do
  describe "external add proposals" do
    it "stores a proposal using the registered signature key" $ do
      (key, kp) <- mkKeyPackage localClient
      submit localClient mainConv [registered (Just key)] kp
        `shouldReturn` (1, Accepted)

    it "rejects a client without a registered signature key" $ do
      (_, kp) <- mkKeyPackage localClient
      submit localClient mainConv [registered Nothing] kp
        `shouldReturn` (0, IdentityMismatch)

    it "rejects a signature key different from the registered one" $ do
      (_, kp) <- mkKeyPackage localClient
      (otherKey, _) <- mkKeyPackage localClient
      submit localClient mainConv [registered (Just otherKey)] kp
        `shouldReturn` (0, IdentityMismatch)

    it "rejects an unregistered client" $ do
      (_, kp) <- mkKeyPackage localClient
      submit localClient mainConv [] kp
        `shouldReturn` (0, UnsupportedProposal)

    it "rejects a key package of another user" $ do
      (key, kp) <- mkKeyPackage localClient {ciUser = otherUserId}
      submit localClient mainConv [registered (Just key)] kp
        `shouldReturn` (0, UnsupportedProposal)

    it "rejects a key package of a user with the same id on another backend" $ do
      (key, kp) <- mkKeyPackage remoteClient
      submit localClient mainConv [registered (Just key)] kp
        `shouldReturn` (0, UnsupportedProposal)

    it "rejects a client that is already in the group" $ do
      (key, kp) <- mkKeyPackage localClient
      let conv = mainConv {mcMembers = cmSingleton localClient 0}
      submit localClient conv [registered (Just key)] kp
        `shouldReturn` (0, ProtocolError)

    it "rejects additions to a subconversation" $ do
      (key, kp) <- mkKeyPackage localClient
      let sub = newSubConversation testConvId (SubConvId "conference") testGroupId
          activeSub = sub {scMLSData = mlsData}
      submitTo (SubConv mainConv activeSub) localClient [registered (Just key)] kp
        `shouldReturn` (0, UnsupportedProposal)

    it "rejects a message that is not signed with the key of the client" $ do
      (key, kp) <- mkKeyPackage localClient
      (_, other) <- mkKeyPackage localClient
      submitSigned (const other.keyPair) TaggedSenderNewMemberProposal (Conv mainConv) localClient [registered (Just key)] kp
        `shouldReturn` (0, ProtocolError)

    for_ [("external", TaggedSenderExternal 0), ("new member commit", TaggedSenderNewMemberCommit), ("member", TaggedSenderMember 0 mempty)] $ \(name, sender) ->
      it ("rejects a message with sender type: " <> name) $ do
        (key, kp) <- mkKeyPackage localClient
        submitSigned (.keyPair) sender (Conv mainConv) localClient [registered (Just key)] kp
          `shouldReturn` (0, UnsupportedMessage)

    it "rejects a user who is not a member of the conversation" $ do
      (key, kp) <- mkKeyPackage localClient
      submit localClient mainConv {mcLocalMembers = []} [registered (Just key)] kp
        `shouldReturn` (0, ConvNotVisible)

    it "rejects a remote client whose backend cannot be reached" $ do
      (_, kp) <- mkKeyPackage remoteClient
      submit remoteClient mainConv [] kp
        `shouldReturn` (0, BackendUnreachable)
  where
    submit sender conv = submitTo (Conv conv) sender

-- | Process an external add proposal, given the clients brig has registered for
-- the sender. Returns the number of stored proposals and the outcome.
submitTo :: ConvOrSubConv -> ClientIdentity -> [ClientInfo] -> TestKeyPackage -> IO (Int, Outcome)
submitTo = submitSigned (.keyPair) TaggedSenderNewMemberProposal

-- | Like 'submitTo', but choose the key that signs the message, and its sender.
submitSigned ::
  (TestKeyPackage -> KeyPair 'Ed25519) ->
  TaggedSender ->
  ConvOrSubConv ->
  ClientIdentity ->
  [ClientInfo] ->
  TestKeyPackage ->
  IO (Int, Outcome)
submitSigned signer taggedSender convOrSub sender infos testKp = do
  msg <-
    mkSignedPublicMessage @'Ed25519
      (signer testKp)
      testGroupId
      testEpoch
      taggedSender
      (FramedContentProposal proposal)
  runM
    . runState 0
    . catching @InternalError (const OtherError)
    . catching @MLSProposalFailure (const OtherError)
    . catching @NonFederatingBackends (const OtherError)
    . catching @UnreachableBackends (const OtherError)
    . catching @FederationError (const BackendUnreachable)
    . catching @MLSProtocolError (const ProtocolError)
    . catchingS @'MLSIdentityMismatch IdentityMismatch
    . catchingS @'MLSUnsupportedProposal UnsupportedProposal
    . catchingS @'MLSUnsupportedMessage UnsupportedMessage
    . catchingS @'ConvNotFound ConvNotVisible
    . catchingS @'MLSStaleMessage OtherError
    . catchingS @'MLSInvalidLeafNodeSignature OtherError
    . catchingS @'MLSInvalidLeafNodeIndex OtherError
    . catchingS @'MLSClientMismatch OtherError
    . noopLogger
    . runInputConst (toLocalUnsafe ownDomain ())
    . interpretProposalStore
    . interpretBrig infos
    . interpretFederation
    . unused @BackendNotificationQueueAccess
    . unused @ConversationStore
    . unused @NotificationSubsystem
    . unused @ExternalAccess
    . unused @Now
    . unused @LegalHoldStore
    . unused @TeamStore
    . unused @TeamCollaboratorsSubsystem
    $ Accepted
      <$ processProposal
        (cidQualifiedUser sender)
        (toLocalUnsafe ownDomain convOrSub)
        testGroupId
        testEpoch
        (toIncoming msg)
        proposal
  where
    proposal = mkRawMLS (AddProposal (mkRawMLS testKp.keyPackage))
    toIncoming msg =
      IncomingPublicMessageContent
        { sender = msg.content.value.sender,
          content = msg.content.value.content,
          framedContent = msg.content,
          authData = msg.authData
        }

catching :: forall e r. (e -> Outcome) -> Sem (Error e ': r) Outcome -> Sem r Outcome
catching f = fmap (either f id) . runError

catchingS :: forall e r. Outcome -> Sem (ErrorS e ': r) Outcome -> Sem r Outcome
catchingS outcome = fmap (fromRight outcome) . runError

unused :: forall e r a. Sem (e ': r) a -> Sem r a
unused = interpretH $ \_ -> error "unexpected effect in test"

interpretProposalStore :: (Polysemy.Member (State Int) r) => Sem (ProposalStore ': r) a -> Sem r a
interpretProposalStore = interpret $ \case
  StoreProposal {} -> modify succ
  _ -> error "unexpected ProposalStore call in test"

interpretBrig :: [ClientInfo] -> Sem (BrigAPIAccess ': r) a -> Sem r a
interpretBrig infos = interpret $ \case
  GetLocalMLSClients {} -> pure (Set.fromList infos)
  _ -> error "unexpected BrigAPIAccess call in test"

interpretFederation :: Sem (FederationAPIAccess FederatorClient ': r) a -> Sem r a
interpretFederation = interpret $ \case
  RunFederatedEither _ _ -> pure (Left FederationNotImplemented)
  _ -> error "unexpected FederationAPIAccess call in test"

data TestKeyPackage = TestKeyPackage
  { keyPackage :: KeyPackage,
    keyPair :: KeyPair 'Ed25519
  }

-- | Create a validly signed key package for the given client, together with its
-- public signature key.
mkKeyPackage :: ClientIdentity -> IO (ByteString, TestKeyPackage)
mkKeyPackage cid = do
  secretKey <- Ed25519.generateSecretKey
  let publicKey = Ed25519.toPublic secretKey
      signatureKey = BA.convert publicKey
      signRaw :: ByteString -> RawMLS a -> IO ByteString
      signRaw label = signWithLabel @'Ed25519 label (secretKey, publicKey)
  encryptionKey <- generate arbitrary
  initKey <- generate arbitrary
  lifetime <- generate arbitrary
  let core =
        mkRawMLS
          LeafNodeCore
            { encryptionKey,
              signatureKey,
              credential = BasicCredential (encodeMLS' cid),
              capabilities =
                Capabilities
                  { versions = [],
                    ciphersuites = [],
                    extensions = [],
                    proposals = [],
                    credentials = [fromMLSEnum BasicCredentialTag]
                  },
              source = LeafNodeSourceKeyPackage lifetime,
              extensions = []
            }
  leafSignature <-
    signRaw "LeafNodeTBS" $
      mkRawMLS LeafNodeTBS {core, extra = LeafNodeTBSExtraKeyPackage}
  let tbs =
        mkRawMLS
          KeyPackageTBS
            { protocolVersion = defaultProtocolVersion,
              cipherSuite = tagCipherSuite csSuite,
              initKey,
              leafNode = LeafNode {core, signature_ = leafSignature},
              extensions = []
            }
  signature <- signRaw "KeyPackageTBS" tbs
  pure
    ( signatureKey,
      TestKeyPackage
        { keyPackage = KeyPackage {tbs, signature_ = signature},
          keyPair = (secretKey, publicKey)
        }
    )

registered :: Maybe ByteString -> ClientInfo
registered mlsSignatureKey =
  ClientInfo
    { clientId = localClient.ciClient,
      mlsSignatureKey,
      hasKeyPackages = False
    }

mainConv :: MLSConversation
mainConv =
  MLSConversation
    { mcId = testConvId,
      mcMetadata = defConversationMetadata Nothing,
      mcMLSData = mlsData,
      mcLocalMembers = [newMember localClient.ciUser],
      mcRemoteMembers =
        [ RemoteMember
            { id_ = toRemoteUnsafe remoteClient.ciDomain remoteClient.ciUser,
              convRoleName = roleNameWireMember
            }
        ],
      mcMembers = mempty,
      mcIndexMap = mempty,
      mcMigrationState = MLSMigrationMLS
    }

mlsData :: ConversationMLSData
mlsData =
  ConversationMLSData
    { cnvmlsGroupId = testGroupId,
      cnvmlsActiveData =
        Just
          ActiveMLSConversationData
            { epoch = testEpoch,
              epochTimestamp = UTCTime (fromGregorian 2026 1 1) 0,
              ciphersuite = csSuite
            }
    }

ownDomain :: Domain
ownDomain = Domain "example.com"

localClient :: ClientIdentity
localClient =
  ClientIdentity
    { ciDomain = ownDomain,
      ciUser = Id (mkUuid "00000000-0000-0000-0000-000000000001"),
      ciClient = ClientId 3
    }

remoteClient :: ClientIdentity
remoteClient = localClient {ciDomain = Domain "other.example.com"}

otherUserId :: UserId
otherUserId = Id (mkUuid "00000000-0000-0000-0000-000000000003")

testConvId :: ConvId
testConvId = Id (mkUuid "00000000-0000-0000-0000-000000000002")

mkUuid :: String -> UUID.UUID
mkUuid = fromJust . UUID.fromString

testGroupId :: GroupId
testGroupId = GroupId "proposal-spec"

testEpoch :: Epoch
testEpoch = Epoch 1

csSuite :: CipherSuiteTag
csSuite = MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519
