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

-- | Access rules for call guests: local users invited into the conference
-- subconversation of an MLS 1:1 conversation. Guests are never members of the
-- parent conversation, so they only ever see that one subconversation.
module Wire.ConversationSubsystem.MLS.CallGuests
  ( callGuestTTL,
    callGuestsSupported,
    activeCallGuests,
    isActiveCallGuest,
    isMemberOrCallGuest,
    callGuestRecipients,
    getConversationAsMemberOrCallGuest,

    -- * Permissions of call guests inside the subconversation
    MLSSenderRole (..),
    ProposalSource (..),
    ProposalEffect (..),
    CallGuestViolation (..),
    mlsSenderRole,
    proposalEffect,
    checkCallGuestCommit,
    checkCallGuestProposal,
    ensureCallGuestCommitAllowed,
    ensureCallGuestProposalAllowed,
  )
where

import Control.Monad.Extra ((||^))
import Data.Id
import Data.Qualified
import Data.Time.Clock
import Imports
import Polysemy
import Polysemy.Error
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Protocol (cnvmlsEpoch)
import Wire.API.MLS.Credential
import Wire.API.MLS.Epoch
import Wire.API.MLS.Proposal
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.CallGuestStore
import Wire.ConversationStore (ConversationStore)
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.Util (getConversationAsMember, getConversationWithError, isConvMember, isMember, isRemoteMember)
import Wire.ProposalStore (StoredProposal (..))
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.StoredConversation
import Wire.TeamSubsystem (TeamSubsystem)

-- | Lifetime of a call invitation.
callGuestTTL :: NominalDiffTime
callGuestTTL = 2 * 60 * 60

-- | Call guests exist only on the conference subconversation of a 1:1.
callGuestsSupported :: ConvType -> SubConvId -> Bool
callGuestsSupported ctype sub = ctype == One2OneConv && sub == conferenceSubConvId

-- | The non-expired guests of a subconversation.
activeCallGuests ::
  (Member CallGuestStore r, Member Now r) =>
  ConvId ->
  SubConvId ->
  Sem r [StoredCallGuest]
activeCallGuests cid sub = do
  now <- Now.get
  filter (\g -> g.expiresAt > now) <$> getCallGuests cid sub

-- | Whether a (qualified) user is a non-expired guest of the subconversation
-- of the given local parent. Guests are always local users.
isActiveCallGuest ::
  (Member CallGuestStore r, Member Now r) =>
  Local ConvId ->
  ConvType ->
  SubConvId ->
  Qualified UserId ->
  Sem r Bool
isActiveCallGuest lcnv ctype sub quid
  | not (callGuestsSupported ctype sub) = pure False
  | qDomain quid /= tDomain lcnv = pure False
  | otherwise =
      any (\g -> g.user == qUnqualified quid)
        <$> activeCallGuests (tUnqualified lcnv) sub

-- | Whether a user is a member of the given local conversation, or an active
-- call guest of its subconversation.
isMemberOrCallGuest ::
  (Member CallGuestStore r, Member Now r) =>
  Local ConvId ->
  StoredConversation ->
  SubConvId ->
  Qualified UserId ->
  Sem r Bool
isMemberOrCallGuest lcnv conv sub qusr =
  pure (isConvMember lcnv conv qusr) ||^ isActiveCallGuest lcnv conv.metadata.cnvmType sub qusr

-- | The users, besides the parent's members, to whom messages of the given
-- subconversation are delivered: its active call guests, if any. The parent
-- conversation itself never has guest recipients.
callGuestRecipients ::
  (Member CallGuestStore r, Member Now r) =>
  ConvOrSubConv ->
  Sem r [UserId]
callGuestRecipients = \case
  Conv _ -> pure []
  SubConv mlsConv sub
    | callGuestsSupported mlsConv.mcMetadata.cnvmType sub.scSubConvId ->
        map (.user) <$> activeCallGuests mlsConv.mcId sub.scSubConvId
    | otherwise -> pure []

-- | Fetch a local conversation on behalf of a user who is either a member, or
-- an active call guest of the given subconversation.
getConversationAsMemberOrCallGuest ::
  ( Member ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member TeamSubsystem r,
    Member CallGuestStore r,
    Member Now r
  ) =>
  Qualified UserId ->
  Local ConvId ->
  SubConvId ->
  Sem r StoredConversation
getConversationAsMemberOrCallGuest qusr lcnv sub = do
  conv <- getConversationWithError lcnv
  allowed <- isMemberOrCallGuest lcnv conv sub qusr
  -- 'getConversationAsMember' only picks the error for everybody else
  if allowed
    then pure conv
    else getConversationAsMember qusr lcnv

--------------------------------------------------------------------------------
-- Permissions of call guests inside the subconversation

-- | The role of the sender of a commit or proposal, relative to the parent
-- conversation of the (sub)conversation the message is sent to.
data MLSSenderRole
  = -- | A member of the conversation, or of the parent of the subconversation.
    MLSSenderMember
  | -- | A call guest of the subconversation: not a member of its parent.
    MLSSenderCallGuest
  deriving stock (Eq, Show)

-- | Where a proposal of a commit comes from.
data ProposalSource
  = -- | A pending remove proposal created by the backend (e.g. when a member
    -- left or deleted a client), referenced by the commit.
    ProposalFromBackend
  | -- | An inline proposal of the committer, or a referenced proposal that was
    -- not created by the backend.
    ProposalFromSender
  deriving stock (Eq, Show)

-- | What a proposal does, as far as the permissions of call guests are
-- concerned.
data ProposalEffect
  = -- | Adds a client to the group.
    ProposalEffectAdd
  | -- | Removes the client at a leaf, 'Nothing' if that leaf is not a regular
    -- client of the group.
    ProposalEffectRemove (Maybe ClientIdentity)
  | -- | Does not change the membership or the group context (update, PSK).
    ProposalEffectNeutral
  | -- | Changes the group itself (group context extensions, re-init, external
    -- init), or could not be resolved.
    ProposalEffectGroupChange
  deriving stock (Eq, Show)

-- | Why a commit or proposal of a call guest is rejected. All violations are
-- reported to clients as the same generic error.
data CallGuestViolation
  = -- | Guests cannot create or re-initialise the subconversation.
    CallGuestCreatesGroup
  | -- | Guests cannot add clients.
    CallGuestAddsClient
  | -- | Guests can only remove their own clients, or commit removals proposed
    -- by the backend.
    CallGuestRemovesOther
  | -- | Guests cannot change the group context.
    CallGuestChangesGroup
  deriving stock (Eq, Show)

-- | The role of a user sending to a local conversation or subconversation.
-- Access to the subconversation was checked when fetching it, so a sender who
-- is not a member of the parent is one of its call guests.
mlsSenderRole :: Local ConvOrSubConv -> Qualified UserId -> MLSSenderRole
mlsSenderRole lConvOrSub qusr = case tUnqualified lConvOrSub of
  Conv _ -> MLSSenderMember
  SubConv mlsConv _
    | isParentMember mlsConv -> MLSSenderMember
    | otherwise -> MLSSenderCallGuest
  where
    isParentMember mlsConv =
      foldQualified
        lConvOrSub
        (\lusr -> isMember (tUnqualified lusr) mlsConv.mcLocalMembers)
        (\rusr -> isRemoteMember rusr mlsConv.mcRemoteMembers)
        qusr

-- | Classify a proposal, resolving the target of a removal in the index map of
-- the group before the commit.
proposalEffect :: IndexMap -> Proposal -> ProposalEffect
proposalEffect im = \case
  AddProposal _ -> ProposalEffectAdd
  RemoveProposal idx -> ProposalEffectRemove $ case imLookup im idx of
    Just (RegularClient cid) -> Just cid
    Just (HistoryClient _) -> Nothing
    Nothing -> Nothing
  UpdateProposal _ -> ProposalEffectNeutral
  PreSharedKeyProposal _ -> ProposalEffectNeutral
  ReInitProposal _ -> ProposalEffectGroupChange
  ExternalInitProposal _ -> ProposalEffectGroupChange
  GroupContextExtensionsProposal _ -> ProposalEffectGroupChange

-- | Whether a regular (internal) commit is allowed, given the epoch of the
-- group before the commit (0 if the group does not exist yet). Members are
-- never restricted. A call guest cannot commit at epoch 0 (that would create
-- the subconversation), cannot add anyone, cannot change the group context,
-- and can only remove its own clients or clients targeted by pending backend
-- remove proposals; an update path alone is always allowed.
checkCallGuestCommit ::
  MLSSenderRole ->
  Qualified UserId ->
  Epoch ->
  [(ProposalSource, ProposalEffect)] ->
  Either CallGuestViolation ()
checkCallGuestCommit role guest epoch proposals = case role of
  MLSSenderMember -> Right ()
  MLSSenderCallGuest -> do
    when (epoch == Epoch 0) $ Left CallGuestCreatesGroup
    traverse_ (uncurry (checkGuestProposalEffect guest)) proposals

-- | Whether a standalone proposal is allowed. Members are never restricted.
-- A call guest may only propose to remove or update its own client(s).
checkCallGuestProposal ::
  MLSSenderRole ->
  Qualified UserId ->
  ProposalEffect ->
  Either CallGuestViolation ()
checkCallGuestProposal role guest effect = case role of
  MLSSenderMember -> Right ()
  MLSSenderCallGuest -> checkGuestProposalEffect guest ProposalFromSender effect

-- | Whether a call guest may apply a proposal of the given source.
checkGuestProposalEffect ::
  Qualified UserId ->
  ProposalSource ->
  ProposalEffect ->
  Either CallGuestViolation ()
checkGuestProposalEffect guest source = \case
  ProposalEffectAdd -> Left CallGuestAddsClient
  ProposalEffectRemove target ->
    unless (source == ProposalFromBackend || maybe False ((== guest) . cidQualifiedUser) target) $
      Left CallGuestRemovesOther
  ProposalEffectNeutral -> Right ()
  ProposalEffectGroupChange -> Left CallGuestChangesGroup

-- | Reject a regular commit of a call guest that exceeds its permissions (see
-- 'checkCallGuestCommit'). The epoch is the stored one rather than the one
-- claimed by the commit. Referenced proposals are looked up in the pending
-- proposals of the epoch; unknown references are already rejected while
-- dereferencing the commit, and are treated as group changes here as a
-- safety net.
ensureCallGuestCommitAllowed ::
  (Member (Error ConversationSubsystemError) r) =>
  Local ConvOrSubConv ->
  Qualified UserId ->
  [StoredProposal] ->
  [ProposalOrRef] ->
  Sem r ()
ensureCallGuestCommitAllowed lConvOrSub qusr stored proposals =
  throwCallGuestViolation $
    checkCallGuestCommit
      (mlsSenderRole lConvOrSub qusr)
      qusr
      (cnvmlsEpoch convOrSub.mlsMeta)
      (map classify proposals)
  where
    convOrSub = tUnqualified lConvOrSub
    classify = \case
      Inline p -> (ProposalFromSender, proposalEffect convOrSub.indexMap p)
      Ref ref -> case find ((== ref) . (.ref)) stored of
        Nothing -> (ProposalFromSender, ProposalEffectGroupChange)
        Just sp ->
          ( if sp.origin == Just ProposalOriginBackend then ProposalFromBackend else ProposalFromSender,
            proposalEffect convOrSub.indexMap sp.proposal.value
          )

-- | Reject a standalone proposal of a call guest that exceeds its permissions
-- (see 'checkCallGuestProposal'). This runs before the generic checks of
-- standalone proposals, which currently reject all but external add
-- proposals, so that guests always get the same error; the allowed cases are
-- defence in depth should those checks be relaxed.
ensureCallGuestProposalAllowed ::
  (Member (Error ConversationSubsystemError) r) =>
  Local ConvOrSubConv ->
  Qualified UserId ->
  RawMLS Proposal ->
  Sem r ()
ensureCallGuestProposalAllowed lConvOrSub qusr prop =
  throwCallGuestViolation $
    checkCallGuestProposal
      (mlsSenderRole lConvOrSub qusr)
      qusr
      (proposalEffect (tUnqualified lConvOrSub).indexMap prop.value)

-- | Reject a violation with the generic call guest error.
throwCallGuestViolation ::
  (Member (Error ConversationSubsystemError) r) =>
  Either CallGuestViolation () ->
  Sem r ()
throwCallGuestViolation = either (const $ throw ConversationSubsystemErrorCallGuestForbidden) pure
