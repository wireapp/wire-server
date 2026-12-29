-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.ConversationSubsystem.MLS.Proposal
  ( -- * Proposal processing
    derefOrCheckProposalFrom,
    checkProposal,
    processProposal,
    proposalProcessingStage,
    addProposedClient,
    applyProposals,

    -- * Proposal actions
    paAddClient,
    paRemoveClient,

    -- * Types
    ProposalAction (..),
    HasProposalEffects,
  )
where

import Data.Id
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Galley.Types.Error
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.State
import Polysemy.TinyLog
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Protocol
import Wire.API.Error.Galley
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error
import Wire.API.MLS.AuthenticatedContent
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.LeafNode
import Wire.API.MLS.Message
import Wire.API.MLS.Proposal
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.API.MLS.Validation
import Wire.API.MLS.Validation.Error (toText)
import Wire.BackendNotificationQueueAccess
import Wire.BrigAPIAccess
import Wire.ConversationStore (ConversationStore)
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.MLS.ClientInfo
import Wire.ConversationSubsystem.MLS.IncomingMessage
import Wire.ExternalAccess
import Wire.FederationAPIAccess (FederationAPIAccess)
import Wire.LegalHoldStore (LegalHoldStore)
import Wire.NotificationSubsystem
import Wire.ProposalStore
import Wire.Sem.Now (Now)
import Wire.StoredConversation
import Wire.TeamCollaboratorsSubsystem
import Wire.TeamStore

data ProposalAction = ProposalAction
  { paAdd :: ClientMap (LeafIndex, Maybe KeyPackage),
    paRemove :: ClientMap LeafIndex,
    paHistoryClientAdd :: Set (HistoryClientId, LeafIndex),
    paHistoryClientRemove :: Set (HistoryClientId, LeafIndex)
  }
  deriving (Show)

instance Semigroup ProposalAction where
  ProposalAction add1 rem1 hadd1 hrem1 <> ProposalAction add2 rem2 hadd2 hrem2 =
    ProposalAction (add1 <> add2) (rem1 <> rem2) (hadd1 <> hadd2) (hrem1 <> hrem2)

instance Monoid ProposalAction where
  mempty = ProposalAction mempty mempty mempty mempty

paAddClient :: GroupMember -> LeafIndex -> Maybe KeyPackage -> ProposalAction
paAddClient (RegularClient cid) idx kp = mempty {paAdd = cmSingleton cid (idx, kp)}
paAddClient (HistoryClient hid) idx _ = mempty {paHistoryClientAdd = Set.singleton (hid, idx)}

paRemoveClient :: GroupMember -> LeafIndex -> ProposalAction
paRemoveClient (RegularClient cid) idx = mempty {paRemove = cmSingleton cid idx}
paRemoveClient (HistoryClient hid) idx = mempty {paHistoryClientRemove = Set.singleton (hid, idx)}

-- | This is used to sort proposals into the correct processing order, as defined by the spec
data ProposalProcessingStage
  = ProposalProcessingStageExtensions
  | ProposalProcessingStageUpdate
  | ProposalProcessingStageRemove
  | ProposalProcessingStageAdd
  | ProposalProcessingStagePreSharedKey
  | ProposalProcessingStageExternalInit
  | ProposalProcessingStageReInit
  deriving (Eq, Ord)

proposalProcessingStage :: Proposal -> ProposalProcessingStage
proposalProcessingStage (AddProposal _) = ProposalProcessingStageAdd
proposalProcessingStage (RemoveProposal _) = ProposalProcessingStageRemove
proposalProcessingStage (UpdateProposal _) = ProposalProcessingStageUpdate
proposalProcessingStage (PreSharedKeyProposal _) = ProposalProcessingStagePreSharedKey
proposalProcessingStage (ReInitProposal _) = ProposalProcessingStageReInit
proposalProcessingStage (ExternalInitProposal _) = ProposalProcessingStageExternalInit
proposalProcessingStage (GroupContextExtensionsProposal _) = ProposalProcessingStageExtensions

type HasProposalEffects r =
  ( Member BackendNotificationQueueAccess r,
    Member BrigAPIAccess r,
    Member ConversationStore r,
    Member NotificationSubsystem r,
    Member (Error InternalError) r,
    Member (Error FederationError) r,
    Member (Error MLSProposalFailure) r,
    Member (Error MLSProtocolError) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error NonFederatingBackends) r,
    Member (Error UnreachableBackends) r,
    Member ExternalAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Input (Local ())) r,
    Member Now r,
    Member LegalHoldStore r,
    Member ProposalStore r,
    Member TeamStore r,
    Member TinyLog r,
    Member TeamCollaboratorsSubsystem r
  )

-- | Dereference a commit proposal, looking up refs in a prefetched list of
-- pending proposals instead of issuing one point-read per ref.
derefOrCheckProposalFrom ::
  ( Member (Error MLSProtocolError) r,
    Member (Error ConversationSubsystemError) r,
    Member (State IndexMap) r
  ) =>
  [StoredProposal] ->
  CipherSuiteTag ->
  ProposalOrRef ->
  Sem r Proposal
derefOrCheckProposalFrom stored _ciphersuite (Ref ref) =
  note ConversationSubsystemErrorMLSProposalNotFound $
    (.proposal.value) <$> find ((== ref) . (.ref)) stored
derefOrCheckProposalFrom _stored ciphersuite (Inline p) = do
  im <- get
  checkProposal ciphersuite im p
  pure p

checkProposal ::
  ( Member (Error MLSProtocolError) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  CipherSuiteTag ->
  IndexMap ->
  Proposal ->
  Sem r ()
checkProposal ciphersuite im p = void $ evalState im $ applyProposal ciphersuite p

addProposedClient ::
  ( Member (State IndexMap) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Either GroupMember KeyPackage ->
  Sem r ProposalAction
addProposedClient cidOrKp = do
  (cid, mKp) <- case cidOrKp of
    Left cid -> pure (cid, Nothing)
    Right kp -> do
      cid <- getKeyPackageIdentity kp
      pure (cid, Just kp)
  im <- get
  let (idx, im') = imAddClient im cid
  put im'
  pure (paAddClient cid idx mKp)

applyProposals ::
  ( Member (State IndexMap) r,
    Member (Error MLSProtocolError) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  CipherSuiteTag ->
  [Proposal] ->
  Sem r ProposalAction
applyProposals ciphersuite =
  -- proposals are sorted before processing
  foldMap (applyProposal ciphersuite)
    . sortOn proposalProcessingStage

applyProposal ::
  ( Member (State IndexMap) r,
    Member (Error MLSProtocolError) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  CipherSuiteTag ->
  Proposal ->
  Sem r ProposalAction
applyProposal ciphersuite (AddProposal kp) = do
  (cs, _lifetime) <-
    either
      ( \case
          InvalidLeafNodeSignature -> throw ConversationSubsystemErrorMLSInvalidLeafNodeSignature
          validationError -> throw (mlsProtocolError ("Invalid key package in Add proposal: " <> (toText validationError)))
      )
      pure
      $ validateKeyPackage Nothing kp.value
  unless (ciphersuite == cs) $
    throw (mlsProtocolError "Key package ciphersuite does not match conversation")
  -- we are not checking lifetime constraints here
  addProposedClient (Right kp.value)
applyProposal _ciphersuite (RemoveProposal idx) = do
  im <- get
  (cid, im') <- note ConversationSubsystemErrorMLSInvalidLeafNodeIndex $ imRemoveClient im idx
  put im'
  pure (paRemoveClient cid idx)
applyProposal _activeData _ = pure mempty

processProposal ::
  (HasProposalEffects r) =>
  Qualified UserId ->
  Local ConvOrSubConv ->
  GroupId ->
  Epoch ->
  IncomingPublicMessageContent ->
  RawMLS Proposal ->
  Sem r ()
processProposal qusr lConvOrSub groupId epoch pub prop = do
  let mlsMeta = (tUnqualified lConvOrSub).mlsMeta
  -- Check if the group ID matches that of a conversation
  unless (groupId == cnvmlsGroupId mlsMeta) $ throw ConversationSubsystemErrorConvNotFound

  -- Proposals from existing members are not authorized independently of the
  -- commit that applies them. They must therefore only be submitted as part
  -- of a commit bundle, where the committer's conversation role can be
  -- checked. External proposals are retained for the join flow, where clients
  -- propose to add themselves, and are restricted by 'checkExternalProposal'
  -- below.
  unless (pub.sender == SenderNewMemberProposal) $ throw ConversationSubsystemErrorMLSUnsupportedMessage

  case cnvmlsActiveData mlsMeta of
    Nothing -> throw $ mlsProtocolError "Bare proposals at epoch 0 are not supported"
    Just activeData -> do
      -- Check if the epoch number matches that of a conversation
      unless (epoch == activeData.epoch) $ throw ConversationSubsystemErrorMLSStaleMessage

      -- FUTUREWORK: validate the member's conversation role
      checkProposal activeData.ciphersuite (tUnqualified lConvOrSub).indexMap prop.value
      checkExternalProposal qusr lConvOrSub activeData.ciphersuite pub prop.value
      let propRef =
            authContentRef
              activeData.ciphersuite
              (incomingMessageAuthenticatedContent pub)
      storeProposal
        groupId
        epoch
        StoredProposal
          { ref = propRef,
            origin = Just ProposalOriginClient,
            proposal = prop
          }

getKeyPackageIdentity ::
  (Member (Error ConversationSubsystemError) r) =>
  KeyPackage ->
  Sem r GroupMember
getKeyPackageIdentity =
  either (\_ -> throw ConversationSubsystemErrorMLSUnsupportedProposal) pure
    . keyPackageIdentity

-- | Check that an external proposal is authentic and can be applied by a commit.
--
-- Internal commits have to reference all pending proposals, so storing one that
-- clients or the commit validation reject would block internal commits until the
-- next epoch.
--
-- This only covers what is known when the proposal is made. A proposal can still
-- become impossible to commit afterwards, e.g. if the client is deleted, or if
-- the same client is proposed again.
checkExternalProposal ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error FederationError) r,
    Member (Error MLSProtocolError) r
  ) =>
  Qualified UserId ->
  Local ConvOrSubConv ->
  CipherSuiteTag ->
  IncomingPublicMessageContent ->
  Proposal ->
  Sem r ()
checkExternalProposal qusr lConvOrSub ciphersuite pub prop = do
  (conv, kp) <- case (tUnqualified lConvOrSub, prop) of
    (Conv conv, AddProposal kp) -> pure (conv, kp.value)
    -- Clients cannot be added to subconversations by proposals.
    _ -> throw ConversationSubsystemErrorMLSUnsupportedProposal
  cid <-
    getKeyPackageIdentity kp >>= \case
      RegularClient cid -> pure cid
      -- We currently do not support history-client adds in external proposals/commits.
      HistoryClient _ -> throw ConversationSubsystemErrorMLSUnsupportedProposal
  -- requesting user must match key package owner
  when (cidQualifiedUser cid /= qusr) $
    throw ConversationSubsystemErrorMLSUnsupportedProposal
  -- 1-1 conversations are looked up without checking membership
  unless (isConvMember conv) $ throw ConversationSubsystemErrorConvNotFound
  unless (verifyNonMemberSignature ciphersuite kp.leafNode.signatureKey pub.framedContent pub.authData.value) $
    throw (mlsProtocolError "Invalid signature of external proposal")
  let existingClients = fold $ cmLookup qusr conv.mcMembers
  when (Map.member cid.ciClient existingClients) $
    throw (mlsProtocolError "Cannot add a client that is already part of the group")
  clientData <- fetchClientData lConvOrSub ciphersuite qusr
  -- client referenced in key package must be one of the user's clients
  unless (Set.member cid.ciClient clientData.allClients) $
    throw ConversationSubsystemErrorMLSUnsupportedProposal
  checkSignatureKey
    clientData.keyPolicy
    (Just kp.leafNode)
    (Map.lookup cid.ciClient clientData.infoMap)
  where
    isConvMember :: MLSConversation -> Bool
    isConvMember conv =
      foldQualified
        lConvOrSub
        (\lusr -> any ((== tUnqualified lusr) . (.id_)) conv.mcLocalMembers)
        (\rusr -> any ((== rusr) . (.id_)) conv.mcRemoteMembers)
        qusr
