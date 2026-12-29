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

module Wire.ConversationSubsystem.MLS.Commit.Core
  ( getCommitData,
    incrementEpoch,
    incrementEpochNoRead,
    checkUpdatePath,
    HasProposalActionEffects,
    ProposalErrors,
    HandleMLSProposalFailures (..),
  )
where

import Control.Comonad
import Data.Qualified
import Galley.Types.Error
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.Internal
import Polysemy.State
import Polysemy.TinyLog
import Wire.API.Conversation.Config (ConversationSubsystemConfig)
import Wire.API.Conversation.Protocol
import Wire.API.Error
import Wire.API.Error.Galley
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Commit
import Wire.API.MLS.Credential
import Wire.API.MLS.LeafNode
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.API.MLS.Validation
import Wire.API.MLS.Validation.Error (toText)
import Wire.API.User.Client
import Wire.BackendNotificationQueueAccess
import Wire.BrigAPIAccess
import Wire.ConversationStore
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.MLS.ClientInfo
import Wire.ConversationSubsystem.MLS.Conversation
import Wire.ConversationSubsystem.MLS.IncomingMessage
import Wire.ConversationSubsystem.MLS.Proposal
import Wire.ExternalAccess
import Wire.FederationAPIAccess
import Wire.LegalHoldStore (LegalHoldStore)
import Wire.NotificationSubsystem
import Wire.ProposalStore (ProposalStore, StoredProposal, getAllPendingProposals)
import Wire.Sem.Now (Now)
import Wire.Sem.Random (Random)
import Wire.TeamCollaboratorsSubsystem
import Wire.TeamStore

type HasProposalActionEffects r =
  ( Member BackendNotificationQueueAccess r,
    Member BrigAPIAccess r,
    Member ConversationStore r,
    Member (Error InternalError) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error MLSProposalFailure) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error MLSProtocolError) r,
    Member (Error NonFederatingBackends) r,
    Member (Error UnreachableBackends) r,
    Member (Error ConversationSubsystemError) r,
    Member ExternalAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Input ConversationSubsystemConfig) r,
    Member Now r,
    Member LegalHoldStore r,
    Member ProposalStore r,
    Member TeamStore r,
    Member TinyLog r,
    Member NotificationSubsystem r,
    Member Random r,
    Member TeamCollaboratorsSubsystem r
  )

getCommitData ::
  (HasProposalEffects r) =>
  SenderIdentity ->
  Local ConvOrSubConv ->
  Epoch ->
  CipherSuiteTag ->
  IncomingBundle ->
  Sem r (IndexMap, ProposalAction, [StoredProposal])
getCommitData senderIdentity lConvOrSub epoch ciphersuite bundle = do
  let convOrSub = tUnqualified lConvOrSub
      groupId = cnvmlsGroupId convOrSub.mlsMeta

  -- Fetch all pending proposals once: used both for dereferencing commit
  -- proposal refs and by checkReferences downstream.
  storedProposals <- getAllPendingProposals groupId epoch
  (newIndexMap, combinedAction) <-
    runState convOrSub.indexMap $ do
      creatorAction <-
        if epoch == Epoch 0
          then addProposedClient (Left . RegularClient $ senderIdentity.client)
          else mempty
      proposals <-
        traverse
          (derefOrCheckProposalFrom storedProposals ciphersuite)
          bundle.commit.value.proposals
      action <- applyProposals ciphersuite proposals
      pure (creatorAction <> action)
  pure (newIndexMap, combinedAction, storedProposals)

incrementEpoch ::
  ( Member ConversationStore r,
    Member (Error ConversationSubsystemError) r
  ) =>
  ConvOrSubConv ->
  Sem r ConvOrSubConv
incrementEpoch (Conv c) = do
  let epoch' = succ (cnvmlsEpoch (mcMLSData c))
  setConversationEpoch (mcId c) epoch'
  conv <- getConversation (mcId c) >>= note ConversationSubsystemErrorConvNotFound
  fmap Conv (mkMLSConversation conv >>= note ConversationSubsystemErrorConvNotFound)
incrementEpoch (SubConv c s) = do
  let epoch' = succ (cnvmlsEpoch (scMLSData s))
  setSubConversationEpoch (scParentConvId s) (scSubConvId s) epoch'
  subconv <-
    getSubConversation (mcId c) (scSubConvId s) >>= note ConversationSubsystemErrorConvNotFound
  pure (SubConv c subconv)

-- | Bump the MLS epoch without re-reading the conversation afterwards.
-- Use when the caller discards the result; avoids 2-3 CQL round trips.
incrementEpochNoRead ::
  (Member ConversationStore r) =>
  ConvOrSubConv ->
  Sem r ()
incrementEpochNoRead =
  \case
    Conv c ->
      setConversationEpoch (mcId c) (succ (cnvmlsEpoch (mcMLSData c)))
    SubConv _c s ->
      setSubConversationEpoch (scParentConvId s) (scSubConvId s) (succ (cnvmlsEpoch (scMLSData s)))

-- | Check that the leaf node in an update path, if present, has the correct signature key.
checkUpdatePath ::
  ( Member (Error ConversationSubsystemError) r,
    Member (Error MLSProtocolError) r,
    Member (Error FederationError) r,
    Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r
  ) =>
  Local ConvOrSubConv ->
  SenderIdentity ->
  CipherSuiteTag ->
  UpdatePath ->
  Sem r ()
checkUpdatePath lConvOrSub senderIdentity ciphersuite path = for_ senderIdentity.index $ \index -> do
  let groupId = cnvmlsGroupId (tUnqualified lConvOrSub).mlsMeta
  let extra = LeafNodeTBSExtraCommit groupId index
  case validateLeafNode ciphersuite (Just . RegularClient $ senderIdentity.client) extra path.leaf.value of
    Left InvalidLeafNodeSignature -> throw ConversationSubsystemErrorMLSInvalidLeafNodeSignature
    Left errMsg ->
      throw $
        mlsProtocolError ("Tried to add invalid LeafNode: " <> toText errMsg)
    Right _ -> pure ()
  clientInfo <-
    getSingleClientInfo
      lConvOrSub
      (cidQualifiedUser senderIdentity.client)
      senderIdentity.client.ciClient
      ciphersuite
  checkSignatureKey SignatureKeyOptional (Just path.leaf.value) clientInfo.mlsSignatureKey

--------------------------------------------------------------------------------
-- Error handling of proposal execution

-- The following errors are caught by 'executeProposalAction' and wrapped in a
-- 'MLSProposalFailure'. This way errors caused by the execution of proposals are
-- separated from those caused by the commit processing itself.
type ProposalErrors =
  '[ Error FederationError,
     Error InvalidInput,
     Error ConversationSubsystemError
   ]

class HandleMLSProposalFailures effs r where
  handleMLSProposalFailures :: Sem (Append effs r) a -> Sem r a

class HandleMLSProposalFailure eff r where
  handleMLSProposalFailure :: Sem (eff ': r) a -> Sem r a

instance HandleMLSProposalFailures '[] r where
  handleMLSProposalFailures = id

instance
  ( HandleMLSProposalFailures effs r,
    HandleMLSProposalFailure eff (Append effs r)
  ) =>
  HandleMLSProposalFailures (eff ': effs) r
  where
  handleMLSProposalFailures = handleMLSProposalFailures @effs . handleMLSProposalFailure @eff

instance
  (APIError e, Member (Error MLSProposalFailure) r) =>
  HandleMLSProposalFailure (Error e) r
  where
  handleMLSProposalFailure = mapError (MLSProposalFailure . toResponse)
