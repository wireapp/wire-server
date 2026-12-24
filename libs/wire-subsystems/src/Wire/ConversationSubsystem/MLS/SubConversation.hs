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

module Wire.ConversationSubsystem.MLS.SubConversation
  ( getSubConversation,
    getLocalSubConversation,
    deleteSubConversation,
    getSubConversationGroupInfo,
    getSubConversationGroupInfoFromLocalConv,
    leaveSubConversation,
    HasLeaveSubConversationEffects,
    LeaveSubConversationStaticErrors,
    leaveLocalSubConversation,
    MLSGetSubConvStaticErrors,
    MLSDeleteSubConvStaticErrors,
    resetLocalSubConversation,
  )
where

import Control.Arrow
import Control.Monad.Codensity hiding (reset)
import Data.Id
import Data.Qualified
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.Resource
import Polysemy.TinyLog
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Config (ConversationSubsystemConfig)
import Wire.API.Conversation.Protocol
import Wire.API.Error.Galley
import Wire.API.Federation.API
import Wire.API.Federation.API.Galley
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error
import Wire.API.MLS.Credential
import Wire.API.MLS.Group.Serialisation
import Wire.API.MLS.Group.Serialisation qualified as Group
import Wire.API.MLS.GroupInfo
import Wire.API.MLS.Keys (MLSKeysByPurpose, MLSPrivateKeys)
import Wire.API.MLS.SubConversation
import Wire.API.Routes.Public.Galley.MLS
import Wire.BackendNotificationQueueAccess
import Wire.CallGuestStore (CallGuestStore, deleteCallGuests)
import Wire.ConversationStore qualified as Conversation
import Wire.ConversationStore.MLS.Types as Conversation
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.MLS.CallGuests (getConversationAsMemberOrCallGuest, isActiveCallGuest)
import Wire.ConversationSubsystem.MLS.Conversation (mkMLSConversation)
import Wire.ConversationSubsystem.MLS.Enabled (assertMLSEnabled)
import Wire.ConversationSubsystem.MLS.GroupInfo (getGroupInfoFromRemoteConv)
import Wire.ConversationSubsystem.MLS.Removal (createAndSendRemoveProposals)
import Wire.ConversationSubsystem.MLS.Util (withCommitLock)
import Wire.ConversationSubsystem.Util
import Wire.ExternalAccess (ExternalAccess)
import Wire.FederationAPIAccess
import Wire.NotificationSubsystem
import Wire.ProposalStore (ProposalStore)
import Wire.Sem.Now (Now)
import Wire.Sem.Random (Random)
import Wire.StoredConversation
import Wire.StoredConversation qualified as Data
import Wire.TeamSubsystem (TeamSubsystem)

type MLSGetSubConvStaticErrors =
  '[ Error ConversationSubsystemError
   ]

getSubConversation ::
  ( Member Conversation.ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member (Error FederationError) r,
    Member (FederationAPIAccess FederatorClient) r,
    Member TeamSubsystem r,
    Member CallGuestStore r,
    Member Now r
  ) =>
  Local UserId ->
  Qualified ConvId ->
  SubConvId ->
  Sem r PublicSubConversation
getSubConversation lusr qconv sconv = do
  foldQualified
    lusr
    (\lcnv -> getLocalSubConversation (tUntagged lusr) lcnv sconv)
    (\rcnv -> getRemoteSubConversation lusr rcnv sconv)
    qconv

getLocalSubConversation ::
  ( Member Conversation.ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member TeamSubsystem r,
    Member CallGuestStore r,
    Member Now r
  ) =>
  Qualified UserId ->
  Local ConvId ->
  SubConvId ->
  Sem r PublicSubConversation
getLocalSubConversation qusr lconv sconv = do
  c <- getConversationAsMemberOrCallGuest qusr lconv sconv

  unless (Data.convType c == RegularConv || Data.convType c == One2OneConv) $
    throw ConversationSubsystemErrorMLSSubConvUnsupportedConvType

  msub <- Conversation.getSubConversation (tUnqualified lconv) sconv
  sub <- case msub of
    Nothing -> do
      (_mlsMeta, mlsProtocol) <- note ConversationSubsystemErrorConvNotFound (mlsMetadata c)

      case mlsProtocol of
        MLSMigrationMixed -> throw ConversationSubsystemErrorMLSSubConvUnsupportedConvType
        MLSMigrationMLS -> pure ()

      -- deriving this deterministically to prevent race conditions with
      -- multiple threads creating the subconversation
      pure (newSubConversationFromParent lconv sconv)
    Just sub -> pure sub
  pure (toPublicSubConv (tUntagged (qualifyAs lconv sub)))

getRemoteSubConversation ::
  forall r.
  ( Members
      '[ Error ConversationSubsystemError,
         Error FederationError,
         FederationAPIAccess FederatorClient
       ]
      r,
    RethrowErrors MLSGetSubConvStaticErrors r
  ) =>
  Local UserId ->
  Remote ConvId ->
  SubConvId ->
  Sem r PublicSubConversation
getRemoteSubConversation lusr rcnv sconv = do
  res <- runFederated rcnv $ do
    fedClient @'Galley @"get-sub-conversation" $
      GetSubConversationsRequest
        { gsreqUser = tUnqualified lusr,
          gsreqConv = tUnqualified rcnv,
          gsreqSubConv = sconv
        }
  case res of
    GetSubConversationsResponseError e ->
      rethrowErrors @MLSGetSubConvStaticErrors @r e
    GetSubConversationsResponseSuccess subconv ->
      pure subconv

getSubConversationGroupInfo ::
  ( Members
      '[ Conversation.ConversationStore,
         Error FederationError,
         Error ConversationSubsystemError,
         FederationAPIAccess FederatorClient,
         Input (Maybe (MLSKeysByPurpose MLSPrivateKeys)),
         Error ConversationSubsystemError,
         Error ConversationSubsystemError,
         CallGuestStore,
         Now
       ]
      r
  ) =>
  Local UserId ->
  Qualified ConvId ->
  SubConvId ->
  Sem r GroupInfoData
getSubConversationGroupInfo lusr qcnvId subconv = do
  assertMLSEnabled
  foldQualified
    lusr
    (getSubConversationGroupInfoFromLocalConv (tUntagged lusr) subconv)
    (getGroupInfoFromRemoteConv lusr . fmap (flip SubConv subconv))
    qcnvId

getSubConversationGroupInfoFromLocalConv ::
  ( Member Conversation.ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member CallGuestStore r,
    Member Now r
  ) =>
  Qualified UserId ->
  SubConvId ->
  Local ConvId ->
  Sem r GroupInfoData
getSubConversationGroupInfoFromLocalConv qusr subConvId lcnvId = do
  cnv <- getConversationWithError lcnvId
  unless (isConvMember lcnvId cnv qusr) $ do
    guest <- isActiveCallGuest lcnvId cnv.metadata.cnvmType subConvId qusr
    unless guest $ throw ConversationSubsystemErrorConvNotFound
  Conversation.getSubConversationGroupInfo (tUnqualified lcnvId) subConvId
    >>= note ConversationSubsystemErrorMLSMissingGroupInfo

type MLSDeleteSubConvStaticErrors =
  '[ Error ConversationSubsystemError
   ]

deleteSubConversation ::
  ( Member Conversation.ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member (Error FederationError) r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member Resource r,
    Member Conversation.MLSCommitLockStore r,
    Member TeamSubsystem r,
    Member TinyLog r,
    Member CallGuestStore r
  ) =>
  Local UserId ->
  Qualified ConvId ->
  SubConvId ->
  MLSReset ->
  Sem r ()
deleteSubConversation lusr qconv sconv reset = do
  assertMLSEnabled
  foldQualified
    lusr
    (\lcnv -> resetLocalSubConversation (tUntagged lusr) lcnv sconv reset)
    (\rcnv -> resetRemoteSubConversation lusr rcnv sconv reset)
    qconv

resetRemoteSubConversation ::
  ( Member (Error ConversationSubsystemError) r,
    Member (Error FederationError) r,
    Member (FederationAPIAccess FederatorClient) r
  ) =>
  Local UserId ->
  Remote ConvId ->
  SubConvId ->
  MLSReset ->
  Sem r ()
resetRemoteSubConversation lusr rcnvId scnvId reset = do
  let deleteRequest =
        DeleteSubConversationFedRequest
          { dscreqUser = tUnqualified lusr,
            dscreqConv = tUnqualified rcnvId,
            dscreqSubConv = scnvId,
            dscreqGroupId = reset.groupId,
            dscreqEpoch = reset.epoch
          }
  response <-
    runFederated
      rcnvId
      (fedClient @'Galley @"delete-sub-conversation" deleteRequest)
  case response of
    DeleteSubConversationResponseError e -> rethrowErrors @MLSDeleteSubConvStaticErrors e
    DeleteSubConversationResponseSuccess -> pure ()

type HasLeaveSubConversationEffects r =
  ( Member BackendNotificationQueueAccess r,
    Member Conversation.ConversationStore r,
    Member ExternalAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member NotificationSubsystem r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member Now r,
    Member ProposalStore r,
    Member Random r,
    Member TinyLog r,
    Member CallGuestStore r
  )

type LeaveSubConversationStaticErrors =
  '[ Error ConversationSubsystemError
   ]

leaveSubConversation ::
  ( HasLeaveSubConversationEffects r,
    Member (Error MLSProtocolError) r,
    Member (Error FederationError) r,
    Member (Error ConversationSubsystemError) r,
    Member Resource r,
    Members LeaveSubConversationStaticErrors r,
    Member Conversation.MLSCommitLockStore r,
    Member TeamSubsystem r,
    Member (Input ConversationSubsystemConfig) r
  ) =>
  Local UserId ->
  ClientId ->
  Qualified ConvId ->
  SubConvId ->
  Sem r ()
leaveSubConversation lusr cli qcnv sub =
  foldQualified
    lusr
    (leaveLocalSubConversation cid)
    (leaveRemoteSubConversation cid)
    qcnv
    sub
  where
    cid = mkClientIdentity (tUntagged lusr) cli

leaveLocalSubConversation ::
  ( HasLeaveSubConversationEffects r,
    Member (Error MLSProtocolError) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error FederationError) r,
    Member Resource r,
    Member Conversation.MLSCommitLockStore r,
    Member TeamSubsystem r,
    Member (Input ConversationSubsystemConfig) r
  ) =>
  ClientIdentity ->
  Local ConvId ->
  SubConvId ->
  Sem r ()
leaveLocalSubConversation cid lcnv sub = do
  assertMLSEnabled
  cnv <- getConversationAsMemberOrCallGuest (cidQualifiedUser cid) lcnv sub
  mlsConv <- note ConversationSubsystemErrorConvNotFound =<< mkMLSConversation cnv
  subConv <-
    note ConversationSubsystemErrorConvNotFound
      =<< Conversation.getSubConversation (tUnqualified lcnv) sub
  idx <-
    note (mlsProtocolError "Client is not a member of the subconversation") $
      cmLookupIndex cid (scMembers subConv)
  let (gid, epoch) = (cnvmlsGroupId &&& cnvmlsEpoch) (scMLSData subConv)
  -- plan to remove the leaver from the member list
  Conversation.planClientRemoval gid (Identity cid)
  let cm = cmRemoveClient cid (scMembers subConv)
  if cmNull cm
    then
      resetLocalSubConversationOf lcnv sub $
        MLSReset gid epoch
    else
      lowerCodensity $
        createAndSendRemoveProposals
          (qualifyAs lcnv (SubConv mlsConv subConv))
          (Identity idx)
          (cidQualifiedUser cid)
          cm

leaveRemoteSubConversation ::
  ( Members
      '[ Error ConversationSubsystemError,
         Error ConversationSubsystemError,
         Error FederationError,
         Error MLSProtocolError,
         FederationAPIAccess FederatorClient
       ]
      r
  ) =>
  ClientIdentity ->
  Remote ConvId ->
  SubConvId ->
  Sem r ()
leaveRemoteSubConversation cid rcnv sub = do
  res <-
    runFederated rcnv $
      fedClient @'Galley @"leave-sub-conversation" $
        LeaveSubConversationRequest
          { lscrUser = ciUser cid,
            lscrClient = ciClient cid,
            lscrConv = tUnqualified rcnv,
            lscrSubConv = sub
          }
  case res of
    LeaveSubConversationResponseError e ->
      rethrowErrors @LeaveSubConversationStaticErrors e
    LeaveSubConversationResponseProtocolError e ->
      throw (mlsProtocolError e)
    LeaveSubConversationResponseOk -> pure ()

-- | Reset a subconversation on behalf of a member of the parent, discarding
-- its call guests. Call guests may not reset.
resetLocalSubConversation ::
  ( Member Conversation.ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member Resource r,
    Member Conversation.MLSCommitLockStore r,
    Member TeamSubsystem r,
    Member TinyLog r,
    Member CallGuestStore r
  ) =>
  Qualified UserId ->
  Local ConvId ->
  SubConvId ->
  MLSReset ->
  Sem r ()
resetLocalSubConversation qusr lcnvId scnvId reset = do
  void $ getConversationAsMember qusr lcnvId
  resetLocalSubConversationOf lcnvId scnvId reset

-- | Reset a subconversation without checking the caller, discarding its call
-- guests: an invitation covers a single call, and this also happens when the
-- last client leaves the call. The new group id is minted like that of a new
-- subconversation (see 'newSubConversationFromParent').
resetLocalSubConversationOf ::
  ( Member Conversation.ConversationStore r,
    Member (Error ConversationSubsystemError) r,
    Member Resource r,
    Member Conversation.MLSCommitLockStore r,
    Member TinyLog r,
    Member CallGuestStore r
  ) =>
  Local ConvId ->
  SubConvId ->
  MLSReset ->
  Sem r ()
resetLocalSubConversationOf lcnvId scnvId reset = do
  let cnvId = tUnqualified lcnvId
      lConvOrSubId = qualifyAs lcnvId (SubConv cnvId scnvId)

  lowerCodensity $ do
    withCommitLock lConvOrSubId reset.groupId reset.epoch
    lift $ do
      sconv <- Conversation.getSubConversation cnvId scnvId >>= note ConversationSubsystemErrorConvNotFound
      let (gid, epoch) = (cnvmlsGroupId &&& cnvmlsEpoch) (scMLSData sconv)
      unless (reset.groupId == gid) $ throw ConversationSubsystemErrorConvNotFound
      unless (reset.epoch == epoch) $ throw ConversationSubsystemErrorMLSStaleMessage
      Conversation.removeAllMLSClients gid
      -- discard the guests before the new group exists, so that none of them
      -- can join it
      deleteCallGuests cnvId scnvId

      -- swallowing the error and starting with GroupIdGen 0 if nextGenGroupId fails
      let newGid =
            fromRight
              ( Group.newGroupId
                  RegularConv
                  (flip SubConv scnvId <$> tUntagged lcnvId)
              )
              $ nextGenGroupId gid

      -- the following overwrites any prior information about the subconversation
      void $ Conversation.upsertSubConversation cnvId scnvId newGid
