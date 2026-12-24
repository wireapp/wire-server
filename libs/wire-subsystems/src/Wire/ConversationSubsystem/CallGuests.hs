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

-- | Adding, listing and removing call guests of the conference subconversation
-- of a local MLS 1:1 conversation. See "Wire.ConversationSubsystem.MLS.CallGuests"
-- for how guests access the subconversation.
module Wire.ConversationSubsystem.CallGuests
  ( addCallGuests,
    getCallGuestList,
    removeCallGuest,
    removeCallGuestFromAllCalls,
  )
where

import Control.Monad.Codensity
import Data.Bifunctor (first)
import Data.Id
import Data.Json.Util
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Data.Time.Clock
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.TinyLog (TinyLog)
import Wire.API.Connection (Relation (Blocked))
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.CallGuest
import Wire.API.Conversation.Config (ConversationSubsystemConfig)
import Wire.API.Conversation.Protocol
import Wire.API.Event.Conversation
import Wire.API.Federation.Error
import Wire.API.MLS.Credential
import Wire.API.MLS.SubConversation
import Wire.API.Team.Feature
import Wire.BackendNotificationQueueAccess (BackendNotificationQueueAccess)
import Wire.BrigAPIAccess (BrigAPIAccess, getConnectionsUnqualifiedBidi)
import Wire.CallGuestStore
import Wire.ConversationStore (ConversationStore)
import Wire.ConversationStore qualified as ConvStore
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.MLS.CallGuests
import Wire.ConversationSubsystem.MLS.Conversation (mkMLSConversation)
import Wire.ConversationSubsystem.MLS.Removal (createAndSendRemoveProposals)
import Wire.ConversationSubsystem.Util
import Wire.ExternalAccess (ExternalAccess)
import Wire.FeaturesConfigSubsystem
import Wire.NotificationSubsystem
import Wire.ProposalStore (ProposalStore)
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.Sem.Random (Random)
import Wire.StoredConversation
import Wire.TeamCollaboratorsSubsystem (TeamCollaboratorsSubsystem)
import Wire.TeamStore (TeamStore)
import Wire.TeamSubsystem (TeamSubsystem)

-- | Invite local users into the call. The inviter must be a member of the
-- conversation with call invitations and conference calling enabled, and the
-- other local member must have call invitations enabled too, and the
-- smaller guest cap of the members applies; each
-- invitee must be a local non-member, in the inviter's team or connected to
-- them, and must not have blocked, or be blocked by, the other member of the
-- conversation. Inviting an active guest again extends their invitation. The
-- request size and the guest cap are checked before any lookup of the
-- invitees; the store checks the cap again, atomically, when it inserts them.
-- Returns all active guests after the addition.
addCallGuests ::
  ( Member ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member TeamSubsystem r,
    Member TeamStore r,
    Member TeamCollaboratorsSubsystem r,
    Member BrigAPIAccess r,
    Member FeaturesConfigSubsystem r,
    Member CallGuestStore r,
    Member Now r,
    Member NotificationSubsystem r,
    Member ExternalAccess r
  ) =>
  Local UserId ->
  Qualified ConvId ->
  SubConvId ->
  AddCallGuestsRequest ->
  Sem r CallGuestList
addCallGuests lusr qcnv sub req = do
  let invitees = Set.toList (Set.fromList req.qualifiedUsers)
  -- the upper bound of every team's cap, checked before any lookup; the cap
  -- of the members' teams is checked below
  when (null invitees || length invitees > snd callInvitationsMaxGuestsBound) $
    throw ConversationSubsystemErrorInvalidCallGuestOperation
  lcnv <- ensureLocalCallGuestConv lusr qcnv
  conv <- getConversationAsMember (tUntagged lusr) lcnv
  ensureCallGuestsSupported conv sub
  callInvitations <- getSingleFeatureForUser @_ @CallInvitationsConfig (tUnqualified lusr)
  conferenceCalling <- getSingleFeatureForUser @_ @ConferenceCallingConfig (tUnqualified lusr)
  unless
    ( callInvitations.status == FeatureStatusEnabled
        && conferenceCalling.status == FeatureStatusEnabled
    )
    $ throw ConversationSubsystemErrorCallInvitationsDisabled
  -- the other member's team has a say too, as the guests join their call:
  -- the feature must be enabled for them, and the smaller cap applies
  otherCaps <- for (filter (/= tUnqualified lusr) (map (.id_) conv.localMembers)) $ \other -> do
    otherCallInvitations <- getSingleFeatureForUser @_ @CallInvitationsConfig other
    unless (otherCallInvitations.status == FeatureStatusEnabled) $
      throw ConversationSubsystemErrorCallInvitationsDisabled
    pure otherCallInvitations.config.maxGuests
  let maxGuests = foldl' min callInvitations.config.maxGuests otherCaps
  current <- activeCallGuests (tUnqualified lcnv) sub
  let currentGuests = Set.fromList (map (.user) current)
  for_ invitees $ \invitee ->
    when (qDomain invitee /= tDomain lusr || isConvMember lcnv conv invitee) $
      throw ConversationSubsystemErrorInvalidCallGuestOperation
  -- active guests invited again only get a new expiry
  let newcomers = filter (\invitee -> qUnqualified invitee `Set.notMember` currentGuests) invitees
  when (length current + length newcomers > maxGuests) $
    throw ConversationSubsystemErrorTooManyCallGuests
  ensureConnectedOrSameTeam lusr invitees
  ensureNotBlockedByOtherMembers lusr conv (map qUnqualified invitees)
  now <- Now.get
  let createdAt = fromUTCTimeMillis (toUTCTimeMillis now)
      new =
        [ StoredCallGuest
            { user = qUnqualified invitee,
              inviter = tUntagged lusr,
              createdAt,
              expiresAt = addUTCTime callGuestTTL createdAt
            }
        | invitee <- invitees
        ]
      newGuests = map (toCallGuest lcnv) new
  -- expired guests whose clients are still in the call stay removable
  inCall <- maybe [] (callUsers lcnv) <$> ConvStore.getSubConversation (tUnqualified lcnv) sub
  added <- upsertCallGuests (tUnqualified lcnv) sub now maxGuests inCall new
  unless added $ throw ConversationSubsystemErrorTooManyCallGuests
  guests <- activeCallGuests (tUnqualified lcnv) sub
  pushCallGuestEvent
    lusr
    lcnv
    sub
    conv
    (map (.user) guests)
    (EdCallGuestAdd (CallGuestAdd sub newGuests))
  pure (CallGuestList (map (toCallGuest lcnv) guests))

-- | The active guests of the call, for members and active guests.
getCallGuestList ::
  ( Member ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member TeamSubsystem r,
    Member CallGuestStore r,
    Member Now r
  ) =>
  Local UserId ->
  Qualified ConvId ->
  SubConvId ->
  Sem r CallGuestList
getCallGuestList lusr qcnv sub = do
  lcnv <- ensureLocalCallGuestConv lusr qcnv
  conv <- getConversationAsMemberOrCallGuest (tUntagged lusr) lcnv sub
  ensureCallGuestsSupported conv sub
  CallGuestList . map (toCallGuest lcnv) <$> activeCallGuests (tUnqualified lcnv) sub

-- | Remove a guest from the call: members may remove any guest, including an
-- expired one (to clean up its clients), an active guest may remove themself.
-- The guest's clients get backend remove proposals in the subconversation, to
-- be committed by the remaining participants.
removeCallGuest ::
  ( Member ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member (Error FederationError) r,
    Member TeamSubsystem r,
    Member CallGuestStore r,
    Member Now r,
    Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member BackendNotificationQueueAccess r,
    Member ProposalStore r,
    Member (Input ConversationSubsystemConfig) r,
    Member Random r,
    Member TinyLog r
  ) =>
  Local UserId ->
  Qualified ConvId ->
  SubConvId ->
  Qualified UserId ->
  Sem r ()
removeCallGuest lusr qcnv sub target = do
  lcnv <- ensureLocalCallGuestConv lusr qcnv
  conv <-
    if target == tUntagged lusr
      then getConversationAsMemberOrCallGuest (tUntagged lusr) lcnv sub
      else getConversationAsMember (tUntagged lusr) lcnv
  ensureCallGuestsSupported conv sub
  stored <- getCallGuests (tUnqualified lcnv) sub
  unless (qDomain target == tDomain lcnv && any (\g -> g.user == qUnqualified target) stored) $
    throw ConversationSubsystemErrorInvalidCallGuestOperation
  current <- activeCallGuests (tUnqualified lcnv) sub
  deleteCallGuest (tUnqualified lcnv) sub (qUnqualified target)
  removeGuestClients lusr lcnv conv sub target
  pushCallGuestEvent
    lusr
    lcnv
    sub
    conv
    (qUnqualified target : map (.user) current)
    (EdCallGuestRemove (CallGuestRemove sub [target]))

-- | Remove a user who is being deleted from every call they are a guest of,
-- expired or not: their rows go, their clients get backend remove proposals,
-- and the members and remaining guests are notified.
removeCallGuestFromAllCalls ::
  ( Member ConversationStore r,
    Member (Error FederationError) r,
    Member CallGuestStore r,
    Member Now r,
    Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member BackendNotificationQueueAccess r,
    Member ProposalStore r,
    Member (Input ConversationSubsystemConfig) r,
    Member Random r,
    Member TinyLog r
  ) =>
  Local UserId ->
  Sem r ()
removeCallGuestFromAllCalls lusr = do
  calls <- getCallGuestSubConversations (tUnqualified lusr)
  for_ calls $ \(cid, sub) -> do
    let lcnv = qualifyAs lusr cid
    others <- filter (/= tUnqualified lusr) . map (.user) <$> activeCallGuests cid sub
    deleteCallGuest cid sub (tUnqualified lusr)
    ConvStore.getConversation cid >>= traverse_ \conv -> do
      removeGuestClients lusr lcnv conv sub (tUntagged lusr)
      pushCallGuestEvent
        lusr
        lcnv
        sub
        conv
        others
        (EdCallGuestRemove (CallGuestRemove sub [tUntagged lusr]))

-- | Send backend remove proposals for all clients of the guest in the
-- subconversation to its remaining participants.
removeGuestClients ::
  ( Member ConversationStore r,
    Member (Error FederationError) r,
    Member CallGuestStore r,
    Member Now r,
    Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member BackendNotificationQueueAccess r,
    Member ProposalStore r,
    Member (Input ConversationSubsystemConfig) r,
    Member Random r,
    Member TinyLog r
  ) =>
  Local UserId ->
  Local ConvId ->
  StoredConversation ->
  SubConvId ->
  Qualified UserId ->
  Sem r ()
removeGuestClients lusr lcnv conv sub target = do
  mMlsConv <- mkMLSConversation conv
  mSubConv <- ConvStore.getSubConversation (tUnqualified lcnv) sub
  for_ ((,) <$> mMlsConv <*> mSubConv) $ \(mlsConv, subConv) -> do
    let clients =
          map (first (mkClientIdentity target))
            . Map.assocs
            . fold
            . cmLookup target
            $ subConv.scMembers
    unless (null clients) $ do
      ConvStore.planClientRemoval subConv.scMLSData.cnvmlsGroupId (map fst clients)
      lowerCodensity $
        createAndSendRemoveProposals
          (qualifyAs lcnv (SubConv mlsConv subConv))
          (map snd clients)
          (tUntagged lusr)
          subConv.scMembers

-- | Reject invitees who have blocked another local member of the
-- conversation, or whom such a member has blocked: that member did not choose
-- the guests of the call.
ensureNotBlockedByOtherMembers ::
  ( Member BrigAPIAccess r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Local UserId ->
  StoredConversation ->
  [UserId] ->
  Sem r ()
ensureNotBlockedByOtherMembers lusr conv invitees = do
  let others = filter (/= tUnqualified lusr) (map (.id_) conv.localMembers)
  unless (null others || null invitees) $ do
    (blockedBy, blocking) <- getConnectionsUnqualifiedBidi others invitees (Just Blocked) (Just Blocked)
    unless (null blockedBy && null blocking) $
      throw ConversationSubsystemErrorNotConnected

-- | Push a call guest event of the parent conversation to its local members
-- and the given guests.
pushCallGuestEvent ::
  ( Member Now r,
    Member NotificationSubsystem r,
    Member ExternalAccess r
  ) =>
  Local UserId ->
  Local ConvId ->
  SubConvId ->
  StoredConversation ->
  [UserId] ->
  EventData ->
  Sem r ()
pushCallGuestEvent lusr lcnv sub conv guests eventData = do
  now <- Now.get
  let event =
        Event
          { evtConv = tUntagged lcnv,
            evtSubConv = Just sub,
            evtFrom = EventFromUser (tUntagged lusr),
            evtTime = now,
            evtTeam = Nothing,
            evtData = eventData
          }
      recipients = Set.toList (Set.fromList (map (.id_) conv.localMembers <> guests))
  pushConversationEvent Nothing () event (qualifyAs lcnv recipients) []

-- | The local users with clients in the subconversation.
callUsers :: Local x -> SubConversation -> [UserId]
callUsers loc subConv =
  [ qUnqualified u
  | u <- Map.keys subConv.scMembers.unClientMap,
    qDomain u == tDomain loc
  ]

toCallGuest :: Local x -> StoredCallGuest -> CallGuest
toCallGuest loc g =
  CallGuest
    { qualifiedId = tUntagged (qualifyAs loc g.user),
      inviter = g.inviter,
      createdAt = toUTCTimeMillis g.createdAt,
      expiresAt = toUTCTimeMillis g.expiresAt
    }

ensureLocalCallGuestConv ::
  (Member (Error ConversationSubsystemError) r) =>
  Local UserId ->
  Qualified ConvId ->
  Sem r (Local ConvId)
ensureLocalCallGuestConv lusr =
  foldQualified lusr pure (const $ throw ConversationSubsystemErrorInvalidCallGuestOperation)

ensureCallGuestsSupported ::
  (Member (Error ConversationSubsystemError) r) =>
  StoredConversation ->
  SubConvId ->
  Sem r ()
ensureCallGuestsSupported conv sub =
  unless (fullMLS && callGuestsSupported conv.metadata.cnvmType sub) $
    throw ConversationSubsystemErrorInvalidCallGuestOperation
  where
    fullMLS = case mlsMetadata conv of
      Just (_, MLSMigrationMLS) -> True
      _ -> False
