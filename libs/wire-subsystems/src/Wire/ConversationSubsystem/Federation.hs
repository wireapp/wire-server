{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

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

module Wire.ConversationSubsystem.Federation where

import Control.Error hiding (note)
import Control.Lens
import Data.Bifunctor
import Data.ByteString.Conversion (toByteString')
import Data.Default
import Data.Domain (Domain)
import Data.Id
import Data.Json.Util
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map qualified as Map
import Data.Map.Lens (toMapOf)
import Data.Qualified
import Data.Range (Range (fromRange))
import Data.Set qualified as Set
import Data.Singletons (SingI (..), sing)
import Data.Tagged
import Data.Text.Lazy qualified as LT
import Galley.Types.Conversations.One2One
import Galley.Types.Error
import Imports
import Network.Wai.Utilities.Exception
import Polysemy
import Polysemy.Async (Async)
import Polysemy.Error
import Polysemy.Input
import Polysemy.Internal.Kind (Append)
import Polysemy.Resource
import Polysemy.TinyLog
import Polysemy.TinyLog qualified as P
import System.Logger.Class qualified as Log
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation qualified as Public
import Wire.API.Conversation.Action
import Wire.API.Conversation.Config (ConversationSubsystemConfig)
import Wire.API.Error
import Wire.API.Error.Galley
import Wire.API.Event.Conversation
import Wire.API.Federation.API.Common (EmptyResponse (..))
import Wire.API.Federation.API.Galley hiding (id)
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error
import Wire.API.MLS.Credential
import Wire.API.MLS.GroupInfo
import Wire.API.MLS.Keys
import Wire.API.MLS.ProtocolVersion (defaultProtocolVersion)
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.API.MLS.TargetedMessage
import Wire.API.MLS.TransientMessage
import Wire.API.Message
import Wire.API.Push.V2 (RecipientClients (..))
import Wire.API.Routes.Public.Galley.MLS
import Wire.API.ServantProto
import Wire.API.Team.FeatureFlags (FeatureFlags)
import Wire.API.User (BaseProtocolTag (..))
import Wire.BackendNotificationQueueAccess
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.CallGuestStore (CallGuestStore)
import Wire.CodeStore
import Wire.ConversationStore qualified as E
import Wire.ConversationSubsystem.Action
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..), catchCSE, cseToGalleyError)
import Wire.ConversationSubsystem.MLS.Enabled
import Wire.ConversationSubsystem.MLS.GroupInfo
import Wire.ConversationSubsystem.MLS.GroupInfoCheck (GroupInfoCheckEnabled)
import Wire.ConversationSubsystem.MLS.IncomingMessage
import Wire.ConversationSubsystem.MLS.Message
import Wire.ConversationSubsystem.MLS.One2One
import Wire.ConversationSubsystem.MLS.Removal
import Wire.ConversationSubsystem.MLS.SubConversation hiding (leaveSubConversation)
import Wire.ConversationSubsystem.MLS.Util
import Wire.ConversationSubsystem.MLS.Welcome
import Wire.ConversationSubsystem.Message
import Wire.ConversationSubsystem.Notify (pushSystemEvent)
import Wire.ConversationSubsystem.Util
import Wire.ExternalAccess (ExternalAccess)
import Wire.FeaturesConfigSubsystem
import Wire.FederationAPIAccess (FederationAPIAccess)
import Wire.FederationSubsystem (FederationSubsystem)
import Wire.FireAndForget qualified as E
import Wire.LegalHoldStore (LegalHoldStore)
import Wire.MeetingNotifier
import Wire.NotificationSubsystem
import Wire.ProposalStore (ProposalStore)
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.Sem.Random (Random)
import Wire.StoredConversation
import Wire.StoredConversation qualified as Data
import Wire.TeamCollaboratorsSubsystem
import Wire.TeamStore
import Wire.TeamSubsystem (TeamSubsystem)
import Wire.UserClientIndexStore (UserClientIndexStore)
import Wire.UserList (UserList (UserList))
import Wire.Util

onClientRemoved ::
  ( Member BackendNotificationQueueAccess r,
    Member CallGuestStore r,
    Member E.ConversationStore r,
    Member ExternalAccess r,
    Member (Error FederationError) r,
    Member NotificationSubsystem r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member (Input (Local ())) r,
    Member Now r,
    Member ProposalStore r,
    Member Random r,
    Member TinyLog r,
    Member (Input ConversationSubsystemConfig) r
  ) =>
  Domain ->
  ClientRemovedRequest ->
  Sem r EmptyResponse
onClientRemoved domain req = do
  let qusr = Qualified req.user domain
  whenM isMLSEnabled $ do
    for_ req.convs $ \convId -> do
      mConv <- E.getConversation convId
      for mConv $ \conv -> do
        lconv <- qualifyLocal conv
        removeClient lconv qusr (req.client)
  pure EmptyResponse

onConversationCreated ::
  ( Member BrigAPIAccess r,
    Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member (Input (Local ())) r,
    Member E.ConversationStore r,
    Member P.TinyLog r
  ) =>
  Domain ->
  ConversationCreated ConvId ->
  Sem r EmptyResponse
onConversationCreated domain rc = do
  let qrc = fmap (toRemoteUnsafe domain) rc
  loc <- qualifyLocal ()
  let (localUserIds, _) = partitionQualified loc (map omQualifiedId (toList (nonCreatorMembers rc)))

  addedUserIds <-
    addLocalUsersToRemoteConv
      (cnvId qrc)
      (tUntagged (ccRemoteOrigUserId qrc))
      localUserIds

  let connectedMembers =
        Set.filter
          ( foldQualified
              loc
              (flip Set.member addedUserIds . tUnqualified)
              (const True)
              . omQualifiedId
          )
          (nonCreatorMembers rc)
  -- Make sure to notify only about local users connected to the adder
  let qrcConnected = qrc {nonCreatorMembers = connectedMembers}

  for_ (fromConversationCreated loc qrcConnected) $ \(mem, c) -> do
    let evtData = createConversationEventData c
        event =
          Event
            (tUntagged (cnvId qrcConnected))
            Nothing
            (EventFromUser (tUntagged (ccRemoteOrigUserId qrcConnected)))
            qrcConnected.time
            Nothing
            evtData
    pushConversationEvent Nothing () event (qualifyAs loc [qUnqualified . Public.memId $ mem]) []
  pure EmptyResponse

getConversations ::
  ( Member E.ConversationStore r,
    Member (Input (Local ())) r
  ) =>
  Domain ->
  GetConversationsRequest ->
  Sem r GetRemoteConversationViewsResponse
getConversations domain (GetConversationsRequest uid cids) = do
  let ruid = toRemoteUnsafe domain uid
  loc <- qualifyLocal ()
  GetRemoteConversationViewsResponse
    . mapMaybe (conversationToRemote (tDomain loc) ruid)
    <$> E.getConversations cids

-- | Update the local database with information on conversation members joining
-- or leaving. Finally, push out notifications to local users.
onConversationUpdated ::
  ( Member BrigAPIAccess r,
    Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member (Input (Local ())) r,
    Member E.ConversationStore r,
    Member P.TinyLog r
  ) =>
  Domain ->
  ConversationUpdate ->
  Sem r EmptyResponse
onConversationUpdated requestingDomain cu = do
  let rcu = toRemoteUnsafe requestingDomain cu
  void $ updateLocalStateOfRemoteConv rcu Nothing
  pure EmptyResponse

onSystemMemberUpdate ::
  ( Member E.ConversationStore r,
    Member NotificationSubsystem r,
    Member P.TinyLog r
  ) =>
  Domain ->
  SystemMemberUpdateNotification ->
  Sem r EmptyResponse
onSystemMemberUpdate requestingDomain e = do
  localMembers <- filterSystemNotificationRecipients requestingDomain e.conversation e.alreadyPresentUsers
  pushSystemEvent
    Nothing
    ( SystemEvent
        (Qualified e.conversation requestingDomain)
        Nothing
        e.time
        Nothing
        (EdSystemMemberUpdate e.update)
    )
    (Set.fromList localMembers)
  pure EmptyResponse

onSystemDelete ::
  ( Member E.ConversationStore r,
    Member NotificationSubsystem r,
    Member P.TinyLog r
  ) =>
  Domain ->
  SystemDeleteNotification ->
  Sem r EmptyResponse
onSystemDelete requestingDomain e = do
  let rconvId = toRemoteUnsafe requestingDomain e.conversation
  localMembers <- filterSystemNotificationRecipients requestingDomain e.conversation e.alreadyPresentUsers
  E.deleteMembersInRemoteConversation rconvId localMembers
  pushSystemEvent
    Nothing
    ( SystemEvent
        (Qualified e.conversation requestingDomain)
        Nothing
        e.time
        Nothing
        EdSystemConvDelete
    )
    (Set.fromList localMembers)
  pure EmptyResponse

onSystemAdminlessReminder ::
  ( Member E.ConversationStore r,
    Member NotificationSubsystem r,
    Member P.TinyLog r
  ) =>
  Domain ->
  SystemAdminlessReminderNotification ->
  Sem r EmptyResponse
onSystemAdminlessReminder requestingDomain notification = do
  localMembers <-
    filterSystemNotificationRecipients
      requestingDomain
      notification.conversation
      notification.alreadyPresentUsers
  pushSystemEvent
    Nothing
    ( SystemEvent
        (Qualified notification.conversation requestingDomain)
        Nothing
        notification.time
        Nothing
        (EdSystemAdminlessReminder notification.reminder)
    )
    (Set.fromList localMembers)
  pure EmptyResponse

onAdminlessReminder ::
  ( Member E.ConversationStore r,
    Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member (Input (Local ())) r,
    Member P.TinyLog r
  ) =>
  Domain ->
  AdminlessReminderNotification ->
  Sem r EmptyResponse
onAdminlessReminder requestingDomain notification = do
  loc <- qualifyLocal ()
  localMembers <-
    filterSystemNotificationRecipients
      requestingDomain
      notification.conversation
      notification.alreadyPresentUsers
  pushConversationEvent
    Nothing
    ()
    ( Event
        (Qualified notification.conversation requestingDomain)
        Nothing
        (EventFromUser notification.origUserId)
        notification.time
        Nothing
        (EdAdminlessReminder notification.reminder)
    )
    (qualifyAs loc localMembers)
    []
  pure EmptyResponse

filterSystemNotificationRecipients ::
  ( Member E.ConversationStore r,
    Member P.TinyLog r
  ) =>
  Domain ->
  ConvId ->
  [UserId] ->
  Sem r [UserId]
filterSystemNotificationRecipients requestingDomain conversation users = do
  let rconvId = toRemoteUnsafe requestingDomain conversation
  (members, allMembers) <- E.selectRemoteMembers users rconvId
  unless allMembers $
    P.warn $
      Log.field "conversation" (toByteString' conversation)
        Log.~~ Log.field "domain" (toByteString' requestingDomain)
        Log.~~ Log.field "users" (show users)
        Log.~~ Log.msg
          ("Federated system notification contained users that are not members of the conversation" :: ByteString)
  pure members

-- as of now this will not generate the necessary events on the leaver's domain
leaveConversation ::
  ( Member BackendNotificationQueueAccess r,
    Member CallGuestStore r,
    Member E.ConversationStore r,
    Member (Error InternalError) r,
    Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member Now r,
    Member ProposalStore r,
    Member Random r,
    Member TinyLog r,
    Member TeamSubsystem r,
    Member (Input ConversationSubsystemConfig) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  LeaveConversationRequest ->
  Sem r LeaveConversationResponse
leaveConversation requestingDomain lc = do
  let leaver = Qualified lc.leaver requestingDomain
  lcnv <- qualifyLocal lc.convId

  res <-
    runError
      . catchCSE
        ( \case
            ConversationSubsystemErrorConvNotFound -> Just RemoveFromConversationErrorNotFound
            ConversationSubsystemErrorActionDeniedLeaveConversation -> Just RemoveFromConversationErrorRemovalNotAllowed
            ConversationSubsystemErrorInvalidOperation -> Just RemoveFromConversationErrorRemovalNotAllowed
            _ -> Nothing
        )
      . mapError @NoChanges (const RemoveFromConversationErrorUnchanged)
      $ do
        conv <- maskConvAccessDenied $ getConversationAsMember leaver lcnv
        outcome <-
          runError @FederationError $
            lcuUpdate
              <$> updateLocalConversationLeave
                lcnv
                leaver
                Nothing
        case outcome of
          Left e -> do
            logFederationError lcnv e
            throw . internalErr $ e
          Right _ -> pure conv

  case res of
    Left e -> pure $ LeaveConversationResponse (Left e)
    Right conv -> do
      let remotes = filter ((== qDomain leaver) . tDomain) ((.id_) <$> conv.remoteMembers)
      let botsAndMembers = BotsAndMembers mempty (Set.fromList remotes) mempty
      do
        outcome <-
          runError @FederationError $
            sendConversationActionNotifications
              SConversationLeaveTag
              leaver
              False
              Nothing
              (qualifyAs lcnv conv)
              botsAndMembers
              ()
              def
        case outcome of
          Left e -> do
            logFederationError lcnv e
            throw . internalErr $ e
          Right _ -> pure ()

      pure $ LeaveConversationResponse (Right ())
  where
    internalErr = InternalErrorWithDescription . LT.pack . displayExceptionNoBacktrace

-- FUTUREWORK: report errors to the originating backend
-- FUTUREWORK: error handling for missing / mismatched clients
-- FUTUREWORK: support bots
onMessageSent ::
  ( Member NotificationSubsystem r,
    Member ExternalAccess r,
    Member E.ConversationStore r,
    Member (Input (Local ())) r,
    Member P.TinyLog r
  ) =>
  Domain ->
  RemoteMessage ConvId ->
  Sem r EmptyResponse
onMessageSent domain rmUnqualified = do
  let rm = fmap (toRemoteUnsafe domain) rmUnqualified
      convId = tUntagged rm.conversation
      msgMetadata =
        MessageMetadata
          { mmNativePush = rm.push,
            mmTransient = rm.transient,
            mmNativePriority = rm.priority,
            mmData = _data rm
          }
      recipientMap = userClientMap rm.recipients
      msgs = toMapOf (itraversed <.> itraversed) recipientMap
  (members, allMembers) <-
    first Set.fromList
      <$> E.selectRemoteMembers (Map.keys recipientMap) rm.conversation
  unless allMembers $
    P.warn $
      Log.field "conversation" (toByteString' (qUnqualified convId))
        Log.~~ Log.field "domain" (toByteString' (qDomain convId))
        Log.~~ Log.msg
          ( "Attempt to send remote message to local\
            \ users not in the conversation" ::
              ByteString
          )
  loc <- qualifyLocal ()
  void $
    sendLocalMessages
      loc
      rm.time
      rm.sender
      rm.senderClient
      Nothing
      (Just convId)
      mempty
      msgMetadata
      (Map.filterWithKey (\(uid, _) _ -> Set.member uid members) msgs)
  pure EmptyResponse

sendMessage ::
  ( Member BrigAPIAccess r,
    Member UserClientIndexStore r,
    Member (Input IntraListing) r,
    Member (Input FeatureFlags) r,
    Member E.ConversationStore r,
    Member (Error InvalidInput) r,
    Member (FederationAPIAccess FederatorClient) r,
    Member BackendNotificationQueueAccess r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member Now r,
    Member ExternalAccess r,
    Member TeamSubsystem r,
    Member P.TinyLog r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  ProteusMessageSendRequest ->
  Sem r MessageSendResponse
sendMessage originDomain msr = do
  let sender = Qualified msr.sender originDomain
  msg <- either throwErr pure (fromProto (fromBase64ByteString msr.rawMessage))
  lcnv <- qualifyLocal msr.convId
  MessageSendResponse <$> postQualifiedOtrMessage User sender Nothing lcnv msg
  where
    throwErr = throw . InvalidPayload . LT.pack

onUserDeleted ::
  ( Member BackendNotificationQueueAccess r,
    Member CallGuestStore r,
    Member E.ConversationStore r,
    Member E.FireAndForget r,
    Member (Error FederationError) r,
    Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member Now r,
    Member ProposalStore r,
    Member Random r,
    Member TinyLog r,
    Member (Input ConversationSubsystemConfig) r
  ) =>
  Domain ->
  UserDeletedConversationsNotification ->
  Sem r EmptyResponse
onUserDeleted origDomain udcn = do
  let deletedUser = toRemoteUnsafe origDomain udcn.user
      untaggedDeletedUser = tUntagged deletedUser
      convIds = conversations udcn

  E.spawnMany $
    fromRange convIds <&> \c -> do
      lc <- qualifyLocal c
      mconv <- E.getConversation c
      E.deleteMemberRowsOnly E.MlsHandledByCaller c (UserList [] [deletedUser])
      for_ mconv $ \conv -> do
        when (isRemoteMember deletedUser (conv.remoteMembers)) $
          case Data.convType conv of
            -- No need for a notification on One2One conv as the user is being
            -- deleted and that notification should suffice.  But a local MLS
            -- 1:1 conversation can have a remote member (see
            -- 'Wire.ConversationSubsystem.Query.getMLSOne2OneConversation'),
            -- and its group must not keep a leaf for the deleted user.
            -- ('removeUser' does nothing for a Proteus conversation.)
            Public.One2OneConv ->
              removeUser (qualifyAs lc conv) RemoveUserIncludeMain untaggedDeletedUser
            -- No need for a notification on Connect Conv as there should be no
            -- other user in the conv.
            Public.ConnectConv -> pure ()
            -- The self conv cannot be on a remote backend.
            Public.SelfConv -> pure ()
            Public.RegularConv -> do
              let botsAndMembers = convBotsAndMembers conv
              removeUser (qualifyAs lc conv) RemoveUserIncludeMain (tUntagged deletedUser)
              outcome <-
                runError @FederationError $
                  sendConversationActionNotifications
                    (sing @'ConversationLeaveTag)
                    untaggedDeletedUser
                    False
                    Nothing
                    (qualifyAs lc conv)
                    botsAndMembers
                    ()
                    def
              case outcome of
                Left e -> logFederationError lc e
                Right _ -> pure ()
  pure EmptyResponse

updateConversation ::
  forall r.
  ( Member BackendNotificationQueueAccess r,
    Member CallGuestStore r,
    Member BrigAPIAccess r,
    Member CodeStore r,
    Member E.FireAndForget r,
    Member (Error FederationError) r,
    Member (Error InvalidInput) r,
    Member ExternalAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member NotificationSubsystem r,
    Member Now r,
    Member LegalHoldStore r,
    Member ProposalStore r,
    Member TeamSubsystem r,
    Member TinyLog r,
    Member Resource r,
    Member E.ConversationStore r,
    Member Random r,
    Member FederationSubsystem r,
    Member (Input (Local ())) r,
    Member TeamCollaboratorsSubsystem r,
    Member E.MLSCommitLockStore r,
    Member TeamStore r,
    Member (Input ConversationSubsystemConfig) r,
    Member FeaturesConfigSubsystem r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  ConversationUpdateRequest ->
  Sem r ConversationUpdateResponse
updateConversation origDomain updateRequest = do
  loc <- qualifyLocal ()
  let rusr = toRemoteUnsafe origDomain updateRequest.user
      lcnv = qualifyAs loc updateRequest.convId

  mkResponse $ case updateRequest.action of
    SomeConversationAction tag action -> case tag of
      SConversationJoinTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationJoin lcnv (tUntagged rusr) Nothing action
      SConversationLeaveTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationLeave lcnv (tUntagged rusr) Nothing
      SConversationRemoveMembersTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationRemoveMembers lcnv (tUntagged rusr) Nothing action
      SConversationMemberUpdateTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationMemberUpdate lcnv (tUntagged rusr) Nothing action
      SConversationDeleteTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationDelete lcnv (tUntagged rusr) Nothing
      SConversationRenameTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationRename lcnv (tUntagged rusr) Nothing action
      SConversationMessageTimerUpdateTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationMessageTimerUpdate lcnv (tUntagged rusr) Nothing action
      SConversationReceiptModeUpdateTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationReceiptModeUpdate lcnv (tUntagged rusr) Nothing action
      SConversationAccessDataTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationAccessData lcnv (tUntagged rusr) Nothing action
      SConversationUpdateProtocolTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationUpdateProtocol lcnv (tUntagged rusr) Nothing action
      SConversationUpdateAddPermissionTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationUpdateAddPermission lcnv (tUntagged rusr) Nothing action
      SConversationResetTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationReset lcnv (tUntagged rusr) Nothing action
      SConversationHistoryUpdateTag ->
        catchCSE cseToGalleyError
          . fmap lcuUpdate
          $ updateLocalConversationHistoryUpdate lcnv (tUntagged rusr) Nothing action
  where
    mkResponse =
      fmap (either ConversationUpdateResponseError Imports.id)
        . runError @GalleyError
        . fmap (fromRight ConversationUpdateResponseNoChanges)
        . runError @NoChanges
        . fmap (either ConversationUpdateResponseNonFederatingBackends Imports.id)
        . runError @NonFederatingBackends
        . fmap (either ConversationUpdateResponseUnreachableBackends Imports.id)
        . runError @UnreachableBackends
        . fmap ConversationUpdateResponseUpdate

type MLSBundleStaticErrors = MLSMessageStaticErrors

handleMLSMessageErrors ::
  ( r1
      ~ Append
          MLSBundleStaticErrors
          ( Error MLSOutOfSyncError
              ': Error GroupInfoDiagnostics
              ': Error UnreachableBackends
              ': Error NonFederatingBackends
              ': Error MLSProposalFailure
              ': Error GalleyError
              ': Error MLSProtocolError
              ': r
          )
  ) =>
  (MLSMessageResponse -> a) ->
  Sem r1 a ->
  Sem r a
handleMLSMessageErrors onError =
  fmap (either (onError . MLSMessageResponseProtocolError . unTagged) Imports.id)
    . runError @MLSProtocolError
    . fmap (either (onError . MLSMessageResponseError) Imports.id)
    . runError
    . fmap (either (onError . MLSMessageResponseProposalFailure . pfInner) Imports.id)
    . runError
    . fmap (either (onError . MLSMessageResponseNonFederatingBackends) Imports.id)
    . runError
    . fmap (either (onError . MLSMessageResponseUnreachableBackends . Set.fromList . (.backends)) Imports.id)
    . runError @UnreachableBackends
    . fmap (either (onError . MLSMessageResponseGroupInfoDiagnostics) Imports.id)
    . runError @GroupInfoDiagnostics
    . fmap (either (onError . MLSMessageResponseOutOfSyncError) Imports.id)
    . runError @MLSOutOfSyncError
    . mapToGalleyError @MLSBundleStaticErrors

sendMLSCommitBundle ::
  ( Member MeetingNotifier r,
    Member CallGuestStore r,
    Member BackendNotificationQueueAccess r,
    Member BrigAPIAccess r,
    Member E.ConversationStore r,
    Member ExternalAccess r,
    Member (Error FederationError) r,
    Member (Error InternalError) r,
    Member (FederationAPIAccess FederatorClient) r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member (Input (Maybe GroupInfoCheckEnabled)) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member Now r,
    Member LegalHoldStore r,
    Member Resource r,
    Member TeamStore r,
    Member FederationSubsystem r,
    Member TeamSubsystem r,
    Member P.TinyLog r,
    Member Random r,
    Member ProposalStore r,
    Member TeamCollaboratorsSubsystem r,
    Member E.MLSCommitLockStore r,
    Member FeaturesConfigSubsystem r,
    Member (Input ConversationSubsystemConfig) r,
    Member Async r
  ) =>
  Domain ->
  MLSMessageSendRequest ->
  Sem r MLSMessageResponse
sendMLSCommitBundle remoteDomain msr = handleMLSMessageErrors Imports.id $ do
  assertMLSEnabled
  loc <- qualifyLocal ()
  let sender = toRemoteUnsafe remoteDomain msr.sender
  bundle <-
    either (throw . mlsProtocolError) pure $
      decodeMLS' (fromBase64ByteString msr.rawMessage)

  ibundle <- note ConversationSubsystemErrorMLSUnsupportedMessage $ mkIncomingBundle bundle
  (ctype, qConvOrSub) <- getConvFromGroupId ibundle.groupId
  when (qUnqualified qConvOrSub /= msr.convOrSubId) $ throw ConversationSubsystemErrorMLSGroupConversationMismatch

  -- this cannot throw the error since we always pass the sender which is qualified to be remote
  MLSMessageResponseUpdates
    . fmap lcuUpdate
    <$> catchCSE
      ( \case
          ConversationSubsystemErrorMLSLegalholdIncompatible ->
            Just (InternalErrorWithDescription "expected group conversation while handling policy conflicts")
          _ -> Nothing
      )
      ( postMLSCommitBundle
          loc
          -- Type application to prevent future changes from introducing errors.
          -- It is only safe to assume that we can discard the error when the sender
          -- is actually remote.
          -- Since `tUntagged` works on local and remote, a future changed may
          -- go unchecked without this.
          (tUntagged @QRemote sender)
          msr.senderClient
          ctype
          qConvOrSub
          Nothing
          (fromMaybe def msr.enableOutOfSyncCheck)
          ibundle
      )

sendMLSMessage ::
  ( Member BackendNotificationQueueAccess r,
    Member CallGuestStore r,
    Member BrigAPIAccess r,
    Member E.ConversationStore r,
    Member ExternalAccess r,
    Member (Error FederationError) r,
    Member (Error InternalError) r,
    Member (FederationAPIAccess FederatorClient) r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member Now r,
    Member LegalHoldStore r,
    Member P.TinyLog r,
    Member ProposalStore r,
    Member TeamCollaboratorsSubsystem r,
    Member TeamStore r
  ) =>
  Domain ->
  MLSMessageSendRequest ->
  Sem r MLSMessageResponseV5
sendMLSMessage remoteDomain msr = handleMLSMessageErrors MLSMessageResponseV5Error $ do
  assertMLSEnabled
  loc <- qualifyLocal ()
  let sender = toRemoteUnsafe remoteDomain msr.sender
  raw <- either (throw . mlsProtocolError) pure $ decodeMLS' (fromBase64ByteString msr.rawMessage)
  msg <- note ConversationSubsystemErrorMLSUnsupportedMessage $ mkIncomingMessage raw
  (ctype, qConvOrSub) <- getConvFromGroupId msg.groupId
  when (qUnqualified qConvOrSub /= msr.convOrSubId) $ throw ConversationSubsystemErrorMLSGroupConversationMismatch
  (updates, timestamp) <-
    postMLSMessage
      loc
      (tUntagged sender)
      msr.senderClient
      ctype
      qConvOrSub
      Nothing
      (fromMaybe def msr.enableOutOfSyncCheck)
      msg
  pure $ MLSMessageResponseV5Success (MLSMessageSendSuccess (map lcuUpdate updates) timestamp)

sendMLSTargetedMessage ::
  ( Members MLSMessageStaticErrors r,
    Member CallGuestStore r,
    -- See 'escapeLeafIndexError': this error must escape the in-band
    -- 'MLSMessageResponseError' channel to preserve the sender-side 533.
    Member (Error DynError) r,
    Member (Error FederationError) r,
    Member BackendNotificationQueueAccess r,
    Member E.ConversationStore r,
    Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member Now r,
    Member P.TinyLog r,
    Member (Input (Local ())) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r
  ) =>
  Domain ->
  MLSMessageSendRequest ->
  Sem r MLSMessageResponseV5
sendMLSTargetedMessage remoteDomain req = handleMLSMessageErrors MLSMessageResponseV5Error . catchCSE escapeLeafIndexError $ do
  assertMLSEnabled
  loc <- qualifyLocal ()
  let sender = toRemoteUnsafe remoteDomain req.sender
  let rawMessage = fromBase64ByteString req.rawMessage
  case ( decodeMLS' @TransientTargetedMessageBatch rawMessage,
         decodeMLS' @TargetedMessageBatch rawMessage
       ) of
    (Right batch, _) -> do
      firstMessage <- note (mlsProtocolError "transient targeted message batch is empty") (listToMaybe batch.transientMessages)
      let groupId = (transientTargetedMessageData firstMessage.value).groupId
      (ctype, qConvOrSub) <- getConvFromGroupId groupId
      when (qUnqualified qConvOrSub /= req.convOrSubId) $ throw ConversationSubsystemErrorMLSGroupConversationMismatch
      foldQualified
        loc
        ( fmap (MLSMessageResponseV5Success . MLSMessageSendSuccess [])
            . validateAndPropagateTransientTargetedMessages
              (tUntagged sender)
              req.senderClient
              ctype
              groupId
              batch.transientMessages
        )
        (\_ -> throw $ mlsProtocolError "federated targeted message was not sent to its conversation backend")
        qConvOrSub
    (_, Right batch) -> do
      firstMessage <- note (mlsProtocolError "targeted message batch is empty") (listToMaybe batch.messages)
      (ctype, qConvOrSub) <- getConvFromGroupId (persistentTargetedMessageData firstMessage.value).groupId
      when (qUnqualified qConvOrSub /= req.convOrSubId) $ throw ConversationSubsystemErrorMLSGroupConversationMismatch
      foldQualified
        loc
        (\convOrSubId -> MLSMessageResponseV5Success . MLSMessageSendSuccess [] <$> validateAndPropagateTargetedMessages (tUntagged sender) req.senderClient ctype convOrSubId batch.messages)
        (\_ -> throw $ mlsProtocolError "federated targeted message was not sent to its conversation backend")
        qConvOrSub
    (Left _, Left decodeError) -> throw (mlsProtocolError decodeError)
  where
    -- An invalid leaf node index must escape 'handleMLSMessageErrors': on
    -- develop it was thrown as @ErrorS 'MLSInvalidLeafNodeIndex@ outside the
    -- in-band 'MLSMessageResponseError' channel, so the remote backend
    -- answered with an HTTP error status and the sender's federator client
    -- wrapped it as 533 federation-remote-error. Rethrowing it as a 'DynError'
    -- keeps that wire behavior while the rest of the subsystem throws CSE.
    escapeLeafIndexError ConversationSubsystemErrorMLSInvalidLeafNodeIndex =
      Just (dynError @(MapError 'MLSInvalidLeafNodeIndex))
    escapeLeafIndexError _ = Nothing

sendMLSTransientMessage ::
  ( Members MLSMessageStaticErrors r,
    Member CallGuestStore r,
    Member (Error FederationError) r,
    Member BackendNotificationQueueAccess r,
    Member E.ConversationStore r,
    Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member Now r,
    Member P.TinyLog r,
    Member (Input (Local ())) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r
  ) =>
  Domain ->
  MLSMessageSendRequest ->
  Sem r MLSMessageResponseV5
sendMLSTransientMessage remoteDomain req = handleMLSMessageErrors MLSMessageResponseV5Error $ do
  assertMLSEnabled
  loc <- qualifyLocal ()
  let sender = toRemoteUnsafe remoteDomain req.sender
      messageBytes = fromBase64ByteString req.rawMessage
  transient <- either (throw . mlsProtocolError) pure $ decodeMLS' messageBytes
  let aad = transientMessageAad transient
  unless (aad.wireFormat == transientMessageWireFormat) $ throw ConversationSubsystemErrorMLSUnsupportedMessage
  unless (aad.protocolVersion == defaultProtocolVersion) $ throw ConversationSubsystemErrorMLSUnsupportedMessage
  (ctype, qConvOrSub) <- getConvFromGroupId aad.groupContext.groupId
  when (qUnqualified qConvOrSub /= req.convOrSubId) $ throw ConversationSubsystemErrorMLSGroupConversationMismatch
  foldQualified
    loc
    ( fmap (MLSMessageResponseV5Success . MLSMessageSendSuccess [])
        . validateAndPropagateTransientMessage
          (tUntagged sender)
          req.senderClient
          ctype
          aad.groupContext.groupId
          (RawMLS messageBytes transient)
    )
    (\_ -> throw $ mlsProtocolError "federated transient message was not sent to its conversation backend")
    qConvOrSub

getSubConversationForRemoteUser ::
  ( Member E.ConversationStore r,
    Member CallGuestStore r,
    Member Now r,
    Member (Input (Local ())) r,
    Member TeamSubsystem r
  ) =>
  Domain ->
  GetSubConversationsRequest ->
  Sem r GetSubConversationsResponse
getSubConversationForRemoteUser domain GetSubConversationsRequest {..} =
  fmap (either GetSubConversationsResponseError GetSubConversationsResponseSuccess)
    . runError @GalleyError
    . mapToGalleyError @MLSGetSubConvStaticErrors
    $ do
      let qusr = Qualified gsreqUser domain
      lconv <- qualifyLocal gsreqConv
      getLocalSubConversation qusr lconv gsreqSubConv

leaveSubConversation ::
  ( HasLeaveSubConversationEffects r,
    Member (Error FederationError) r,
    Member (Input (Local ())) r,
    Member Resource r,
    Member TeamSubsystem r,
    Member E.MLSCommitLockStore r,
    Member (Input ConversationSubsystemConfig) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  LeaveSubConversationRequest ->
  Sem r LeaveSubConversationResponse
leaveSubConversation domain lscr = do
  let rusr = toRemoteUnsafe domain (lscrUser lscr)
      cid = mkClientIdentity (tUntagged rusr) (lscrClient lscr)
  lcnv <- qualifyLocal (lscrConv lscr)
  fmap (either (LeaveSubConversationResponseProtocolError . unTagged) Imports.id)
    . runError @MLSProtocolError
    . fmap (either LeaveSubConversationResponseError Imports.id)
    . runError @GalleyError
    . catchCSE
      ( \case
          ConversationSubsystemErrorMLSStaleMessage -> Just MLSStaleMessage
          ConversationSubsystemErrorMLSProposalNotFound -> Just MLSProposalNotFound
          ConversationSubsystemErrorMLSCommitMissingReferences -> Just MLSCommitMissingReferences
          ConversationSubsystemErrorMLSSelfRemovalNotAllowed -> Just MLSSelfRemovalNotAllowed
          ConversationSubsystemErrorMLSClientSenderUserMismatch -> Just MLSClientSenderUserMismatch
          ConversationSubsystemErrorMLSSubConvClientNotInParent -> Just MLSSubConvClientNotInParent
          ConversationSubsystemErrorMLSHistoryClientConflict -> Just MLSHistoryClientConflict
          ConversationSubsystemErrorMLSHistoryClientDuplication -> Just MLSHistoryClientDuplication
          _ -> Nothing
      )
    . mapToGalleyError @LeaveSubConversationStaticErrors
    $ leaveLocalSubConversation cid lcnv (lscrSubConv lscr)
      $> LeaveSubConversationResponseOk

deleteSubConversationForRemoteUser ::
  ( Member E.ConversationStore r,
    Member CallGuestStore r,
    Member (Input (Local ())) r,
    Member Resource r,
    Member TeamSubsystem r,
    Member E.MLSCommitLockStore r,
    Member TinyLog r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  DeleteSubConversationFedRequest ->
  Sem r DeleteSubConversationResponse
deleteSubConversationForRemoteUser domain DeleteSubConversationFedRequest {..} =
  fmap
    ( either
        DeleteSubConversationResponseError
        (\() -> DeleteSubConversationResponseSuccess)
    )
    . runError @GalleyError
    . catchCSE
      ( \case
          ConversationSubsystemErrorMLSStaleMessage -> Just MLSStaleMessage
          ConversationSubsystemErrorMLSProposalNotFound -> Just MLSProposalNotFound
          ConversationSubsystemErrorMLSCommitMissingReferences -> Just MLSCommitMissingReferences
          ConversationSubsystemErrorMLSSelfRemovalNotAllowed -> Just MLSSelfRemovalNotAllowed
          ConversationSubsystemErrorMLSClientSenderUserMismatch -> Just MLSClientSenderUserMismatch
          ConversationSubsystemErrorMLSSubConvClientNotInParent -> Just MLSSubConvClientNotInParent
          ConversationSubsystemErrorMLSHistoryClientConflict -> Just MLSHistoryClientConflict
          ConversationSubsystemErrorMLSHistoryClientDuplication -> Just MLSHistoryClientDuplication
          _ -> Nothing
      )
    . mapToGalleyError @MLSDeleteSubConvStaticErrors
    $ do
      let qusr = Qualified dscreqUser domain
          dsc = MLSReset dscreqGroupId dscreqEpoch
      lconv <- qualifyLocal dscreqConv
      resetLocalSubConversation qusr lconv dscreqSubConv dsc

getLegacyOne2OneConversation ::
  ( Member (Input (Local ())) r,
    Member BrigAPIAccess r,
    Member (Error InvalidInput) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  GetOne2OneConversationRequest ->
  Sem r GetOne2OneConversationResponse
getLegacyOne2OneConversation domain (GetOne2OneConversationRequest self other) = do
  res <-
    runError @ConversationSubsystemError $ do
      lother <- qualifyLocal other
      let rself = toRemoteUnsafe domain self
      ensureConnectedToRemotes lother [rself]
      foldQualified
        lother
        (const . throw $ FederationFunctionNotSupported "Getting 1:1 conversations is not supported over federation API < V2.")
        (const (pure GetOne2OneConversationBackendMismatch))
        (one2OneConvId BaseProtocolMLSTag (tUntagged lother) (tUntagged rself))
  case res of
    Right x -> pure x
    Left ConversationSubsystemErrorNotConnected -> pure GetOne2OneConversationNotConnected
    Left e -> throw e

getOne2OneConversation ::
  ( Member E.ConversationStore r,
    Member (Input (Local ())) r,
    Member (Error InternalError) r,
    Member BrigAPIAccess r,
    Member (Error ConversationSubsystemError) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r
  ) =>
  Domain ->
  GetOne2OneConversationRequest ->
  Sem r GetOne2OneConversationResponseV2
getOne2OneConversation domain (GetOne2OneConversationRequest self other) = do
  res <-
    runError @ConversationSubsystemError $ do
      lother <- qualifyLocal other
      let rself = toRemoteUnsafe domain self
      let getLocal lconv = do
            mconv <- E.getConversation (tUnqualified lconv)
            mlsPublicKeys <- mlsKeysToPublic <$$> getMLSPrivateKeys
            conv <- case mconv of
              Nothing -> pure (localMLSOne2OneConversationAsRemote lconv)
              Just conv ->
                note
                  (InternalErrorWithDescription "Unexpected member list in 1-1 conversation")
                  (conversationToRemote (tDomain lother) rself conv)
            pure . GetOne2OneConversationV2Ok $ RemoteMLSOne2OneConversation conv mlsPublicKeys

      ensureConnectedToRemotes lother [rself]

      foldQualified
        lother
        getLocal
        (const (pure GetOne2OneConversationV2BackendMismatch))
        (one2OneConvId BaseProtocolMLSTag (tUntagged lother) (tUntagged rself))
  case res of
    Right x -> pure x
    Left ConversationSubsystemErrorNotConnected -> pure GetOne2OneConversationV2NotConnected
    Left ConversationSubsystemErrorMLSNotEnabled -> pure GetOne2OneConversationV2MLSNotEnabled
    Left e -> throw e

--------------------------------------------------------------------------------
-- Error handling machinery

class ToGalleyRuntimeError (effs :: EffectRow) r where
  mapToGalleyError ::
    (Member (Error GalleyError) r) =>
    Sem (Append effs r) a ->
    Sem r a

instance ToGalleyRuntimeError '[] r where
  mapToGalleyError = Imports.id

-- | Typed-list entry for errors already in the 'ConversationSubsystemError'
-- row: map the action-related constructors to 'GalleyError', rethrow the rest.
instance
  ( ToGalleyRuntimeError effs r,
    Member (Error GalleyError) (Append effs r)
  ) =>
  ToGalleyRuntimeError (Error ConversationSubsystemError ': effs) r
  where
  mapToGalleyError act =
    mapToGalleyError @effs @r $
      runError act >>= \case
        Left e ->
          maybe
            (error "unreachable: unmapped ConversationSubsystemError at fed boundary")
            throw
            (cseToGalleyError e)
        Right x -> pure x

onMLSMessageSent ::
  ( Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member E.ConversationStore r,
    Member P.TinyLog r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  RemoteMLSMessage ->
  Sem r EmptyResponse
onMLSMessageSent domain rmm = do
  res <-
    runError @ConversationSubsystemError $ do
      assertMLSEnabled
      loc <- qualifyLocal ()
      let rcnv = toRemoteUnsafe domain rmm.conversation
      let users = Map.keys rmm.recipients
      (members, allMembers) <-
        first Set.fromList
          <$> E.selectRemoteMembers (toList users) rcnv
      unless allMembers $
        P.warn $
          Log.field "conversation" (toByteString' (tUnqualified rcnv))
            Log.~~ Log.field "domain" (toByteString' (tDomain rcnv))
            Log.~~ Log.msg
              ( "Attempt to send remote message to local\
                \ users not in the conversation" ::
                  ByteString
              )
      let recipients =
            filter (\r -> Set.member (recipientUserId r) members)
              . map (\(u, clts) -> Recipient u (RecipientClientsSome clts))
              . Map.assocs
              $ rmm.recipients
      -- FUTUREWORK: support local bots
      let messageBytes = fromBase64ByteString rmm.message
          (eventData, metadata) =
            case decodeMLS' @TransientMessage messageBytes of
              Right _ -> (EdMLSTransientMessage messageBytes, defMessageMetadata {mmTransient = True})
              Left _ -> (EdMLSMessage messageBytes, rmm.metadata)
          e = Event (tUntagged rcnv) rmm.subConversation (EventFromUser rmm.sender) rmm.time Nothing eventData

      runMessagePush loc (Just (tUntagged rcnv)) $
        newMessagePush mempty Nothing metadata recipients e
  case res of
    Right () -> pure EmptyResponse
    Left e@ConversationSubsystemErrorMLSNotEnabled -> logError domain rmm.conversation (Just e) $> EmptyResponse
    Left e -> throw e

onMLSTransientMessageSent ::
  ( Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member E.ConversationStore r,
    Member P.TinyLog r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  RemoteMLSTransientMessage ->
  Sem r EmptyResponse
onMLSTransientMessageSent domain (RemoteMLSTransientMessage rmm) =
  case decodeMLS' @TransientMessage (fromBase64ByteString rmm.message) of
    Left _ -> do
      P.warn $
        Log.field "conversation" (toByteString' rmm.conversation)
          Log.~~ Log.field "domain" (toByteString' domain)
          Log.~~ Log.msg ("Dropping malformed federated transient MLS message" :: ByteString)
      pure EmptyResponse
    Right _ -> onMLSMessageSent domain rmm

onMLSTargetedMessageSent ::
  ( Member (Error ConversationSubsystemError) r,
    Member ExternalAccess r,
    Member NotificationSubsystem r,
    Member (Input (Local ())) r,
    Member E.ConversationStore r,
    Member P.TinyLog r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r
  ) =>
  Domain ->
  RemoteMLSTargetedMessage ->
  Sem r EmptyResponse
onMLSTargetedMessageSent domain targeted = do
  res <-
    runError @ConversationSubsystemError $ do
      assertMLSEnabled
      loc <- qualifyLocal ()
      let rconv = toRemoteUnsafe domain targeted.conversation
      (members, allMembers) <- E.selectRemoteMembers [targeted.recipient] rconv
      senderIsMember <-
        if qDomain targeted.sender == domain
          then pure True
          else
            if qDomain targeted.sender == tDomain loc
              then E.checkLocalMemberRemoteConv (qUnqualified targeted.sender) rconv
              else do
                (senderMembers, _) <- E.selectRemoteMembers [qUnqualified targeted.sender] rconv
                pure (qUnqualified targeted.sender `elem` senderMembers)
      unless senderIsMember $
        P.warn $
          Log.field "sender" (toByteString' (qUnqualified targeted.sender))
            Log.~~ Log.field "conversation" (toByteString' targeted.conversation)
            Log.~~ Log.msg
              ("Federated targeted MLS message sender is not a conversation member" :: ByteString)
      unless allMembers $
        P.warn $
          Log.field "conversation" (toByteString' targeted.conversation)
            Log.~~ Log.field "domain" (toByteString' domain)
            Log.~~ Log.field "recipient" (toByteString' targeted.recipient)
            Log.~~ Log.msg
              ("Federated targeted MLS message recipient is not a conversation member" :: ByteString)
      when (senderIsMember && targeted.recipient `elem` members) $ do
        let messageBytes = fromBase64ByteString targeted.message
            (eventData, metadata) = case decodeMLS' @TransientTargetedMessage messageBytes of
              Right _ -> (EdMLSTransientTargetedMessage messageBytes, defMessageMetadata {mmTransient = True})
              Left _ -> (EdMLSTargetedMessage messageBytes, defMessageMetadata)
            event =
              Event
                (tUntagged rconv)
                targeted.subConversation
                (EventFromUser targeted.sender)
                targeted.time
                Nothing
                eventData
            recipient =
              Recipient
                targeted.recipient
                (RecipientClientsSome (targeted.recipientClient :| []))
        runMessagePush loc (Just (tUntagged rconv)) $
          newMessagePush mempty Nothing metadata [recipient] event
  case res of
    Right () -> pure EmptyResponse
    Left e@ConversationSubsystemErrorMLSNotEnabled -> logError domain targeted.conversation (Just e) $> EmptyResponse
    Left e -> throw e

logError :: (Member P.TinyLog r) => Domain -> ConvId -> Maybe ConversationSubsystemError -> Sem r ()
logError domain conv (Just ConversationSubsystemErrorMLSNotEnabled) =
  P.warn $
    Log.field "conversation" (toByteString' conv)
      Log.~~ Log.field "domain" (toByteString' domain)
      Log.~~ Log.msg
        ("Cannot process remote MLS message because MLS is disabled on this backend" :: ByteString)
logError _ _ _ = pure ()

mlsSendWelcome ::
  ( Member (Error ConversationSubsystemError) r,
    Member (Error InternalError) r,
    Member NotificationSubsystem r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member (Input (Local ())) r,
    Member Now r
  ) =>
  Domain ->
  MLSWelcomeRequest ->
  Sem r MLSWelcomeResponse
mlsSendWelcome origDomain req = do
  res <-
    runError @ConversationSubsystemError $ do
      assertMLSEnabled
      loc <- qualifyLocal ()
      now <- Now.get
      welcome <-
        either (throw . InternalErrorWithDescription . LT.fromStrict) pure $
          decodeMLS' (fromBase64ByteString req.welcomeMessage)
      sendLocalWelcomes req.qualifiedConvId (Qualified req.originatingUser origDomain) Nothing now welcome (qualifyAs loc req.recipients)
  case res of
    Right () -> pure MLSWelcomeSent
    Left ConversationSubsystemErrorMLSNotEnabled -> pure MLSWelcomeMLSNotEnabled
    Left e -> throw e

queryGroupInfo ::
  ( Member E.ConversationStore r,
    Member CallGuestStore r,
    Member Now r,
    Member (Input (Local ())) r,
    Member (Input (Maybe (MLSKeysByPurpose MLSPrivateKeys))) r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  GetGroupInfoRequest ->
  Sem r GetGroupInfoResponse
queryGroupInfo origDomain req =
  fmap (either GetGroupInfoResponseError GetGroupInfoResponseState)
    . runError @GalleyError
    . catchCSE
      ( \case
          ConversationSubsystemErrorMLSMissingGroupInfo -> Just MLSMissingGroupInfo
          _ -> Nothing
      )
    . mapToGalleyError @MLSGroupInfoStaticErrors
    $ do
      assertMLSEnabled
      let sender = toRemoteUnsafe origDomain . (.sender) $ req
      state <- case req.conv of
        Conv convId -> do
          lconvId <- qualifyLocal convId
          getGroupInfoFromLocalConv (tUntagged sender) lconvId
        SubConv convId subConvId -> do
          lconvId <- qualifyLocal convId
          getSubConversationGroupInfoFromLocalConv (tUntagged sender) subConvId lconvId
      pure
        . Base64ByteString
        . unGroupInfoData
        $ state

updateTypingIndicator ::
  ( Member NotificationSubsystem r,
    Member (FederationAPIAccess FederatorClient) r,
    Member E.ConversationStore r,
    Member Now r,
    Member (Input (Local ())) r,
    Member TeamSubsystem r,
    Member (Error ConversationSubsystemError) r
  ) =>
  Domain ->
  TypingDataUpdateRequest ->
  Sem r TypingDataUpdateResponse
updateTypingIndicator origDomain TypingDataUpdateRequest {..} = do
  let qusr = Qualified userId origDomain
  lcnv <- qualifyLocal convId

  ret <- runError @ConversationSubsystemError $ do
    conv <- maskConvAccessDenied $ getConversationAsMember qusr lcnv
    notifyTypingIndicator conv qusr Nothing typingStatus
  case ret of
    Right x -> pure (TypingDataUpdateSuccess x)
    Left ConversationSubsystemErrorConvNotFound -> pure (TypingDataUpdateError ConvNotFound)
    Left e -> throw e

onTypingIndicatorUpdated ::
  (Member NotificationSubsystem r) =>
  Domain ->
  TypingDataUpdated ->
  Sem r EmptyResponse
onTypingIndicatorUpdated origDomain TypingDataUpdated {..} = do
  let qcnv = Qualified convId origDomain
  pushTypingIndicatorEvents origUserId time usersInConv Nothing qcnv typingStatus
  pure EmptyResponse

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

-- | Log a federation error that is impossible in processing a remote request
-- for a local conversation.
logFederationError ::
  (Member P.TinyLog r) =>
  Local ConvId ->
  FederationError ->
  Sem r ()
logFederationError lc e =
  P.warn $
    Log.field "conversation" (toByteString' (tUnqualified lc))
      Log.~~ Log.field "domain" (toByteString' (tDomain lc))
      Log.~~ Log.msg
        ( "An impossible federation error occurred when deleting\
          \ a user from a local conversation: "
            <> displayException e
        )
