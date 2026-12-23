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

module Wire.ConversationSubsystem.MLS.CallGuestPermissionsSpec (spec) where

import Data.Bifunctor (first)
import Data.Domain (Domain (..))
import Data.Id
import Data.Qualified
import Data.Time (Day (ModifiedJulianDay), UTCTime (..))
import Data.UUID qualified as UUID
import Imports
import Polysemy (run)
import Polysemy.Error (runError)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Protocol
import Wire.API.Conversation.Role (roleNameWireMember)
import Wire.API.Error.Galley (GalleyError (CallGuestForbidden))
import Wire.API.MLS.CipherSuite (CipherSuiteTag (..))
import Wire.API.MLS.Credential
import Wire.API.MLS.LeafNode (LeafIndex)
import Wire.API.MLS.Proposal
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Errors (cseToGalleyError)
import Wire.ConversationSubsystem.MLS.CallGuests
import Wire.ProposalStore (StoredProposal (..))
import Wire.StoredConversation

spec :: Spec
spec = describe "ConversationSubsystem.MLS.CallGuests permissions" $ do
  describe "checkCallGuestCommit" $ do
    prop "never rejects a commit of a member" $
      forAll genScenario $ \sc ->
        forAll arbitrary $ \epoch ->
          forAll (genProposals sc) $ \proposals ->
            checkCallGuestCommit MLSSenderMember sc.guest epoch proposals === Right ()

    prop "rejects any commit of a guest at epoch 0" $
      forAll genScenario $ \sc ->
        forAll (genProposals sc) $ \proposals ->
          checkCallGuestCommit MLSSenderCallGuest sc.guest (Epoch 0) proposals
            === Left CallGuestCreatesGroup

    prop "allows a guest commit of permitted proposals" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          forAll (genAllowedProposals sc) $ \proposals ->
            checkCallGuestCommit MLSSenderCallGuest sc.guest epoch proposals === Right ()

    prop "rejects a guest commit adding a client" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          forAll (genAllowedProposals sc) $ \proposals ->
            forAll genSource $ \source ->
              checkCallGuestCommit
                MLSSenderCallGuest
                sc.guest
                epoch
                (proposals <> [(source, ProposalEffectAdd)])
                === Left CallGuestAddsClient

    prop "rejects a guest commit removing the client of another user" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          forAll (genAllowedProposals sc) $ \proposals ->
            checkCallGuestCommit
              MLSSenderCallGuest
              sc.guest
              epoch
              (proposals <> [(ProposalFromSender, ProposalEffectRemove (Just sc.otherClient))])
              === Left CallGuestRemovesOther

    prop "rejects a guest commit removing a leaf that is not a regular client" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          checkCallGuestCommit
            MLSSenderCallGuest
            sc.guest
            epoch
            [(ProposalFromSender, ProposalEffectRemove Nothing)]
            === Left CallGuestRemovesOther

    prop "allows a guest to commit backend remove proposals of other clients" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          checkCallGuestCommit
            MLSSenderCallGuest
            sc.guest
            epoch
            [(ProposalFromBackend, ProposalEffectRemove (Just sc.otherClient))]
            === Right ()

    prop "allows a guest to remove its own clients" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          forAll genSource $ \source ->
            checkCallGuestCommit
              MLSSenderCallGuest
              sc.guest
              epoch
              [(source, ProposalEffectRemove (Just sc.guestClient))]
              === Right ()

    prop "rejects a guest commit changing the group context" $
      forAll genScenario $ \sc ->
        forAll genActiveEpoch $ \epoch ->
          forAll genSource $ \source ->
            checkCallGuestCommit
              MLSSenderCallGuest
              sc.guest
              epoch
              [(source, ProposalEffectGroupChange)]
              === Left CallGuestChangesGroup

  describe "checkCallGuestProposal" $ do
    prop "never rejects a proposal of a member" $
      forAll genScenario $ \sc ->
        forAll (genEffect sc) $ \effect ->
          checkCallGuestProposal MLSSenderMember sc.guest effect === Right ()

    prop "allows a guest to propose changes of its own clients only" $
      forAll genScenario $ \sc ->
        conjoin
          [ checkCallGuestProposal MLSSenderCallGuest sc.guest (ProposalEffectRemove (Just sc.guestClient))
              === Right (),
            checkCallGuestProposal MLSSenderCallGuest sc.guest ProposalEffectNeutral === Right (),
            checkCallGuestProposal MLSSenderCallGuest sc.guest ProposalEffectAdd
              === Left CallGuestAddsClient,
            checkCallGuestProposal MLSSenderCallGuest sc.guest (ProposalEffectRemove (Just sc.otherClient))
              === Left CallGuestRemovesOther,
            checkCallGuestProposal MLSSenderCallGuest sc.guest (ProposalEffectRemove Nothing)
              === Left CallGuestRemovesOther,
            checkCallGuestProposal MLSSenderCallGuest sc.guest ProposalEffectGroupChange
              === Left CallGuestChangesGroup
          ]

  describe "proposalEffect" $ do
    prop "classifies proposals by their kind" $ \p ->
      let expected = case p of
            AddProposal _ -> ProposalEffectAdd
            RemoveProposal _ -> ProposalEffectRemove Nothing
            UpdateProposal _ -> ProposalEffectNeutral
            PreSharedKeyProposal _ -> ProposalEffectNeutral
            ReInitProposal _ -> ProposalEffectGroupChange
            ExternalInitProposal _ -> ProposalEffectGroupChange
            GroupContextExtensionsProposal _ -> ProposalEffectGroupChange
       in proposalEffect mempty p === expected

    it "resolves the target of a removal in the index map" $ do
      let im = imFromList [(0, RegularClient memberClient), (1, HistoryClient (mkId 99))]
      proposalEffect im (RemoveProposal 0) `shouldBe` ProposalEffectRemove (Just memberClient)
      proposalEffect im (RemoveProposal 1) `shouldBe` ProposalEffectRemove Nothing
      proposalEffect im (RemoveProposal 2) `shouldBe` ProposalEffectRemove Nothing

  describe "mlsSenderRole" $ do
    it "treats every sender of a main conversation as a member" $
      mlsSenderRole fixtureConv (tUntagged guestUser) `shouldBe` MLSSenderMember
    it "treats local and remote members of the parent as members" $ do
      mlsSenderRole (fixtureSubConv Nothing) (tUntagged memberUser) `shouldBe` MLSSenderMember
      mlsSenderRole (fixtureSubConv Nothing) remoteMemberUser `shouldBe` MLSSenderMember
    it "treats other senders of a subconversation as call guests" $
      mlsSenderRole (fixtureSubConv Nothing) (tUntagged guestUser) `shouldBe` MLSSenderCallGuest

  describe "ensureCallGuestCommitAllowed" $ do
    let removeMember = mkRawMLS (RemoveProposal memberLeaf)
        backendRef = ProposalRef "backend"
        clientRef = ProposalRef "client"
        stored =
          [ StoredProposal {ref = backendRef, origin = Just ProposalOriginBackend, proposal = removeMember},
            StoredProposal {ref = clientRef, origin = Just ProposalOriginClient, proposal = removeMember}
          ]
        active = fixtureSubConv (Just (Epoch 3))
        check lcs qusr props =
          first cseToGalleyError . run . runError $
            ensureCallGuestCommitAllowed lcs qusr stored props
        isForbidden = (== Left (Just CallGuestForbidden))
    it "allows a guest to commit a referenced backend removal of a member client" $
      check active (tUntagged guestUser) [Ref backendRef]
        `shouldSatisfy` isRight
    it "rejects a guest commit referencing a client removal of a member client" $
      check active (tUntagged guestUser) [Ref clientRef]
        `shouldSatisfy` isForbidden
    it "rejects a guest commit with an inline removal of a member client" $
      check active (tUntagged guestUser) [Inline (RemoveProposal memberLeaf)]
        `shouldSatisfy` isForbidden
    it "rejects a guest commit referencing an unknown proposal" $
      check active (tUntagged guestUser) [Ref (ProposalRef "unknown")]
        `shouldSatisfy` isForbidden
    it "allows a guest to remove its own client inline" $
      check active (tUntagged guestUser) [Inline (RemoveProposal guestLeaf)]
        `shouldSatisfy` isRight
    it "rejects any guest commit while the group does not exist, whatever epoch the commit claims" $
      check (fixtureSubConv Nothing) (tUntagged guestUser) []
        `shouldSatisfy` isForbidden
    it "allows a member to commit anything, including the creation of the group" $
      check
        (fixtureSubConv Nothing)
        (tUntagged memberUser)
        [Inline (RemoveProposal guestLeaf), Ref clientRef, Ref (ProposalRef "unknown")]
        `shouldSatisfy` isRight

--------------------------------------------------------------------------------
-- Generators

-- | A guest, one of its clients, and a client of another user.
data Scenario = Scenario
  { guest :: Qualified UserId,
    guestClient :: ClientIdentity,
    otherClient :: ClientIdentity
  }
  deriving stock (Show)

genScenario :: Gen Scenario
genScenario = do
  guest <- arbitrary
  other <- arbitrary `suchThat` (/= guest)
  guestClient <- mkClientIdentity guest <$> arbitrary
  otherClient <- mkClientIdentity other <$> arbitrary
  pure Scenario {guest, guestClient, otherClient}

genActiveEpoch :: Gen Epoch
genActiveEpoch = Epoch <$> choose (1, maxBound)

genSource :: Gen ProposalSource
genSource = elements [ProposalFromBackend, ProposalFromSender]

genEffect :: Scenario -> Gen ProposalEffect
genEffect sc =
  oneof
    [ pure ProposalEffectAdd,
      ProposalEffectRemove <$> elements [Nothing, Just sc.guestClient, Just sc.otherClient],
      pure ProposalEffectNeutral,
      pure ProposalEffectGroupChange
    ]

-- | Any (bounded) list of proposals.
genProposals :: Scenario -> Gen [(ProposalSource, ProposalEffect)]
genProposals sc = do
  n <- chooseInt (0, 8)
  vectorOf n ((,) <$> genSource <*> genEffect sc)

-- | A (bounded) list of proposals that a guest may commit.
genAllowedProposals :: Scenario -> Gen [(ProposalSource, ProposalEffect)]
genAllowedProposals sc = do
  n <- chooseInt (0, 8)
  vectorOf n $
    oneof
      [ (,ProposalEffectNeutral) <$> genSource,
        (,ProposalEffectRemove (Just sc.guestClient)) <$> genSource,
        pure (ProposalFromBackend, ProposalEffectRemove (Just sc.otherClient))
      ]

--------------------------------------------------------------------------------
-- Fixtures

localDomain :: Domain
localDomain = Domain "example.com"

mkId :: Word32 -> Id a
mkId n = Id (UUID.fromWords n 0 0 0)

memberUser :: Local UserId
memberUser = toLocalUnsafe localDomain (mkId 1)

guestUser :: Local UserId
guestUser = toLocalUnsafe localDomain (mkId 2)

remoteMemberUser :: Qualified UserId
remoteMemberUser = Qualified (mkId 3) (Domain "remote.example.com")

memberClient :: ClientIdentity
memberClient = mkClientIdentity (tUntagged memberUser) (ClientId 1)

guestClient' :: ClientIdentity
guestClient' = mkClientIdentity (tUntagged guestUser) (ClientId 2)

memberLeaf :: LeafIndex
memberLeaf = 0

guestLeaf :: LeafIndex
guestLeaf = 1

fixtureMLSConv :: MLSConversation
fixtureMLSConv =
  MLSConversation
    { mcId = mkId 10,
      mcMetadata = (defConversationMetadata (Just (mkId 1))) {cnvmType = One2OneConv},
      mcMLSData = ConversationMLSData (GroupId "parent") Nothing,
      mcLocalMembers = [newMember (tUnqualified memberUser)],
      mcRemoteMembers =
        [ RemoteMember
            { id_ = toRemoteUnsafe (qDomain remoteMemberUser) (qUnqualified remoteMemberUser),
              convRoleName = roleNameWireMember
            }
        ],
      mcMembers = mempty,
      mcIndexMap = mempty,
      mcMigrationState = MLSMigrationMLS
    }

fixtureConv :: Local ConvOrSubConv
fixtureConv = toLocalUnsafe localDomain (Conv fixtureMLSConv)

-- | The conference subconversation of the fixture, at the given epoch if it
-- exists, with the member's client at leaf 0 and the guest's client at leaf 1.
fixtureSubConv :: Maybe Epoch -> Local ConvOrSubConv
fixtureSubConv mEpoch =
  toLocalUnsafe localDomain $
    SubConv
      fixtureMLSConv
      SubConversation
        { scParentConvId = mkId 10,
          scSubConvId = conferenceSubConvId,
          scMLSData =
            ConversationMLSData
              (GroupId "sub")
              ( (\epoch -> ActiveMLSConversationData epoch (UTCTime (ModifiedJulianDay 0) 0) MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519)
                  <$> mEpoch
              ),
          scMembers = cmSingleton memberClient memberLeaf <> cmSingleton guestClient' guestLeaf,
          scIndexMap =
            imFromList
              [(memberLeaf, RegularClient memberClient), (guestLeaf, RegularClient guestClient')]
        }
