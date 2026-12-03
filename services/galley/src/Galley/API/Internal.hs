{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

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
module Galley.API.Internal
  ( internalAPI,
    InternalAPI,
    deleteLoop,
    safeForever,
  )
where

import Control.Error (lastMay)
import Control.Exception.Safe (catchAny)
import Control.Lens hiding (Getter, Setter, (.=))
import Data.ByteString.UTF8 qualified as UTF8
import Data.Default
import Data.Domain (Domain, domainText)
import Data.Id as Id
import Data.Json.Util (ToJSONObject (toJSONObject))
import Data.Map qualified as Map
import Data.Qualified
import Data.Range
import Data.Set qualified as Set
import Data.Singletons
import Data.Time
import Galley.API.LegalHold (unsetTeamLegalholdWhitelistedH)
import Galley.API.Public.Servant
import Galley.API.Teams
import Galley.API.Teams qualified as Teams
import Galley.API.Teams.Export qualified as Export
import Galley.API.Teams.Features
import Galley.App
import Galley.Monad
import Galley.Types.Clients
import Galley.Types.Error
import Imports hiding (head)
import Network.AMQP qualified as Q
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.TinyLog qualified as P
import Servant
import System.Logger.Class hiding (Path, name)
import System.Logger.Class qualified as Log
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Action
import Wire.API.Conversation.Protocol (Protocol (ProtocolProteus))
import Wire.API.Error
import Wire.API.Error.Galley
import Wire.API.Event.Conversation
import Wire.API.Event.LeaveReason
import Wire.API.Federation.API
import Wire.API.Federation.API.Galley
import Wire.API.Federation.Error
import Wire.API.MLS.Credential (ClientIdentity (..))
import Wire.API.MLS.Group (MLSMemberClient (..), MLSMemberClientList (..))
import Wire.API.Push.V2 qualified as PushV2
import Wire.API.Routes.API
import Wire.API.Routes.Internal.Brig.EJPD
import Wire.API.Routes.Internal.Galley
import Wire.API.Routes.Internal.Galley.TeamsIntra
import Wire.API.Routes.MultiTablePaging (mtpHasMore, mtpPagingState, mtpResults)
import Wire.API.Routes.MultiTablePaging qualified as MTP
import Wire.API.Team.Feature
import Wire.API.Team.FeatureFlags (FeatureFlags)
import Wire.API.Team.LegalHold (UserLegalHoldStatusEntry (..))
import Wire.API.User (UserIds (cUsers))
import Wire.API.User.Client
import Wire.BackendNotificationQueueAccess
import Wire.BoundedQueue.STM qualified as Q
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.ConversationStore hiding (getConversations)
import Wire.ConversationStore qualified as ConversationStore
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem as Conv
import Wire.ConversationSubsystem.LegalholdConflicts (LegalholdConflicts, LegalholdConflictsOldClients)
import Wire.CustomBackendStore
import Wire.FeaturesConfigSubsystem
import Wire.FederationSubsystem (getFederationStatus)
import Wire.LegalHoldStore as LegalHoldStore
import Wire.ListItems
import Wire.NotificationSubsystem
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.Sem.Paging.Cassandra
import Wire.ServiceStore
import Wire.StoredConversation
import Wire.StoredConversation qualified as Data
import Wire.TeamStore
import Wire.TeamStore qualified as E
import Wire.TeamSubsystem (TeamSubsystem)
import Wire.TeamSubsystem qualified as TeamSubsystem
import Wire.UserClientIndexStore as UserClientIndexStore
import Wire.UserList
import Wire.Util

internalAPI :: API InternalAPI GalleyEffects
internalAPI =
  hoistAPI @InternalAPIBase Imports.id $
    mkNamedAPI @"status" (pure ())
      <@> mkNamedAPI @"delete-user" rmUser
      <@> mkNamedAPI @"connect" createConnectConversation
      <@> mkNamedAPI @"get-conversation-clients" iGetMLSClientListForConv
      <@> mkNamedAPI @"get-conversation-member-clients" iGetMLSMemberClients
      <@> mkNamedAPI @"delete-mls-member-client" iDeleteMLSMemberClient
      <@> mkNamedAPI @"guard-legalhold-policy-conflicts" guardLegalholdPolicyConflictsH
      <@> legalholdWhitelistedTeamsAPI
      <@> iTeamsAPI
      <@> miscAPI
      <@> mkNamedAPI @"upsert-one2one" internalUpsertOne2OneConversation
      <@> featureAPI
      <@> federationAPI
      <@> conversationAPI
      <@> iEJPDAPI
      <@> cellsAPI

iEJPDAPI :: API IEJPDAPI GalleyEffects
iEJPDAPI = mkNamedAPI @"get-conversations-by-user" ejpdGetConvInfo

-- | An unpaginated, internal http interface to `conversationIdsPageFrom`.  Used for
-- EJPD reports.  Called locally with very little data for each conv, so we don't expect
-- pagination to ever be needed.
ejpdGetConvInfo ::
  forall r.
  ( Member ConversationStore r,
    Member ConversationSubsystem r,
    Member (Input (Local ())) r
  ) =>
  UserId ->
  Sem r [EJPDConvInfo]
ejpdGetConvInfo uid = do
  luid <- qualifyLocal uid
  firstPage <- conversationIdsPageFrom luid initialPageRequest
  getPages luid firstPage
  where
    initialPageRequest = mkPageRequest (MTP.MultiTablePagingState MTP.PagingLocals Nothing)
    mkPageRequest = MTP.GetMultiTablePageRequest (toRange (Proxy @1000)) . Just

    getPages :: Local UserId -> ConvIdsPage -> Sem r [EJPDConvInfo]
    getPages luid page = do
      let convids = MTP.mtpResults page
          mk :: StoredConversation -> Maybe EJPDConvInfo
          mk conv = do
            let ejpdConvInfo = EJPDConvInfo (fromMaybe "n/a" conv.metadata.cnvmName) (tUntagged $ qualifyAs luid conv.id_)
            -- we don't want self conversations as they don't tell us anything about connections
            -- we don't want connect conversations, because the peer has not responded yet
            case conv.metadata.cnvmType of
              RegularConv -> Just ejpdConvInfo
              -- FUTUREWORK(mangoiv): with GHC 9.12 we can refactor this to or-patterns
              One2OneConv -> Nothing
              SelfConv -> Nothing
              ConnectConv -> Nothing
      renderedPage <- mapMaybe mk <$> ConversationStore.getConversations (fst $ partitionQualified luid convids)
      if MTP.mtpHasMore page
        then do
          newPage <- conversationIdsPageFrom luid (mkPageRequest . MTP.mtpPagingState $ page)
          morePages <- getPages luid newPage
          pure $ renderedPage <> morePages
        else pure renderedPage

federationAPI :: API IFederationAPI GalleyEffects
federationAPI =
  mkNamedAPI @"get-federation-status" (const getFederationStatus)

conversationAPI :: API IConversationAPI GalleyEffects
conversationAPI =
  mkNamedAPI @"conversation-get-member" internalGetMember
    <@> mkNamedAPI @"conversation-accept-v2" acceptConv
    <@> mkNamedAPI @"conversation-block" blockConv
    <@> mkNamedAPI @"conversation-unblock" unblockConv
    <@> mkNamedAPI @"conversation-meta" getConversationMeta
    <@> mkNamedAPI @"conversation-mls-one-to-one" getMLSOne2OneConversationInternal
    <@> mkNamedAPI @"conversation-mls-one-to-one-established" isMLSOne2OneEstablished
    <@> mkNamedAPI @"get-conversation-by-id" getLocalConversationInternal
    <@> mkNamedAPI @"is-conversation-out-of-sync" ConversationStore.isConversationOutOfSync

legalholdWhitelistedTeamsAPI :: API ILegalholdWhitelistedTeamsAPI GalleyEffects
legalholdWhitelistedTeamsAPI = mkAPI $ \tid -> hoistAPIHandler Imports.id (base tid)
  where
    base :: TeamId -> API ILegalholdWhitelistedTeamsAPIBase GalleyEffects
    base tid =
      mkNamedAPI @"set-team-legalhold-whitelisted" (LegalHoldStore.setTeamLegalholdWhitelisted tid)
        <@> mkNamedAPI @"unset-team-legalhold-whitelisted" (unsetTeamLegalholdWhitelistedH tid)
        <@> mkNamedAPI @"get-team-legalhold-whitelisted" (LegalHoldStore.isTeamLegalholdWhitelisted tid)

iTeamsAPI :: API ITeamsAPI GalleyEffects
iTeamsAPI = mkAPI $ \tid -> hoistAPIHandler Imports.id (base tid)
  where
    hoistAPISegment ::
      (ServerT (seg :> inner) (Sem r) ~ ServerT inner (Sem r)) =>
      API inner r ->
      API (seg :> inner) r
    hoistAPISegment = hoistAPI Imports.id

    base :: TeamId -> API ITeamsAPIBase GalleyEffects
    base tid =
      mkNamedAPI @"get-team-internal" (Teams.getTeamInternalH tid)
        <@> mkNamedAPI @"create-binding-team" (Teams.createBindingTeam tid)
        <@> mkNamedAPI @"delete-binding-team" (Teams.internalDeleteBindingTeam tid)
        <@> mkNamedAPI @"get-team-name" (Teams.getTeamNameInternalH tid)
        <@> mkNamedAPI @"update-team-status" (Teams.updateTeamStatus tid)
        <@> hoistAPISegment
          ( mkNamedAPI @"unchecked-add-team-member" (Teams.uncheckedAddTeamMember tid)
              <@> mkNamedAPI @"unchecked-get-team-members-csv" (Export.getTeamMembersCSVUnchecked tid)
              <@> mkNamedAPI @"unchecked-get-team-members" (TeamSubsystem.internalGetTeamMembersWithLimit tid)
              <@> mkNamedAPI @"unchecked-select-team-member-infos" (\userIds -> TeamSubsystem.internalSelectTeamMemberInfos tid (cUsers userIds))
              <@> mkNamedAPI @"unchecked-select-team-members" (\userIds -> TeamSubsystem.internalSelectTeamMembers tid (cUsers userIds))
              <@> mkNamedAPI @"unchecked-get-team-member" (Teams.uncheckedGetTeamMember tid)
              <@> mkNamedAPI @"can-user-join-team" (Teams.canUserJoinTeam tid)
              <@> mkNamedAPI @"unchecked-update-team-member" (Teams.uncheckedUpdateTeamMember Nothing Nothing tid)
              <@> mkNamedAPI @"unchecked-get-team-admins" (TeamSubsystem.internalGetTeamAdmins tid)
          )
        <@> mkNamedAPI @"user-is-team-owner" (Teams.userIsTeamOwner tid)
        <@> mkNamedAPI @"finalize-delete-team" (\lusr mconn -> TeamSubsystem.internalFinalizeDeleteTeam lusr mconn tid $> NoContent)
        <@> hoistAPISegment
          ( mkNamedAPI @"get-search-visibility-internal" (Teams.getSearchVisibilityInternal tid)
              <@> mkNamedAPI @"set-search-visibility-internal" (Teams.setSearchVisibilityInternal (featureEnabledForTeam (Proxy @SearchVisibilityAvailableConfig)) tid)
          )

miscAPI :: API IMiscAPI GalleyEffects
miscAPI =
  mkNamedAPI @"get-team-members" Teams.getBindingTeamMembers
    <@> mkNamedAPI @"get-team-id" lookupBindingTeam
    <@> mkNamedAPI @"test-get-clients" (\uid -> clientIds uid <$> getClients [uid])
    <@> mkNamedAPI @"test-add-client" createClient
    <@> mkNamedAPI @"remove-client" removeClient
    <@> mkNamedAPI @"add-service" createService
    <@> mkNamedAPI @"delete-service" deleteService
    <@> mkNamedAPI @"i-add-bot" addBot
    <@> mkNamedAPI @"delete-bot" rmBot
    <@> mkNamedAPI @"put-custom-backend" setCustomBackend
    <@> mkNamedAPI @"delete-custom-backend" deleteCustomBackend
    <@> mkNamedAPI @"get-user-lh-status" (\uid mtid -> TeamSubsystem.getLHStatus mtid uid)
    <@> mkNamedAPI @"get-users-lh-status" (\userIds -> map (uncurry UserLegalHoldStatusEntry) <$> TeamSubsystem.getLHStatusForUsers (cUsers userIds))

featureAPI1Full ::
  forall cfg r.
  (_) =>
  API (IFeatureAPI1Full cfg) r
featureAPI1Full =
  mkNamedAPI @'("iget", cfg) getFeatureInternal
    <@> mkNamedAPI @'("iput", cfg) setFeatureInternal
    <@> mkNamedAPI @'("ipatch", cfg) patchFeatureInternal

featureAPI1Get ::
  forall cfg r.
  (_) =>
  API (IFeatureStatusGet cfg) r
featureAPI1Get = mkNamedAPI @'("iget", cfg) getFeatureInternal

allFeaturesAPI :: API (IAllFeaturesAPI Features) GalleyEffects
allFeaturesAPI =
  featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Get
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Get
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Get
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full
    <@> featureAPI1Full

featureAPI :: API IFeatureAPI GalleyEffects
featureAPI =
  allFeaturesAPI
    -- legacy endpoints
    <@> mkNamedAPI @'("ilock", FileSharingConfig) (updateLockStatus @FileSharingConfig)
    <@> mkNamedAPI @'("ilock", ConferenceCallingConfig) (updateLockStatus @ConferenceCallingConfig)
    <@> mkNamedAPI @'("ilock", SelfDeletingMessagesConfig) (updateLockStatus @SelfDeletingMessagesConfig)
    <@> mkNamedAPI @'("ilock", GuestLinksConfig) (updateLockStatus @GuestLinksConfig)
    <@> mkNamedAPI @'("ilock", SndFactorPasswordChallengeConfig) (updateLockStatus @SndFactorPasswordChallengeConfig)
    <@> mkNamedAPI @'("ilock", MLSConfig) (updateLockStatus @MLSConfig)
    <@> mkNamedAPI @'("ilock", OutlookCalIntegrationConfig) (updateLockStatus @OutlookCalIntegrationConfig)
    <@> mkNamedAPI @'("ilock", MlsE2EIdConfig) (updateLockStatus @MlsE2EIdConfig)
    <@> mkNamedAPI @'("ilock", MlsMigrationConfig) (updateLockStatus @MlsMigrationConfig)
    <@> mkNamedAPI @'("ilock", EnforceFileDownloadLocationConfig) (updateLockStatus @EnforceFileDownloadLocationConfig)
    <@> mkNamedAPI @'("ilock", DomainRegistrationConfig) (updateLockStatus @DomainRegistrationConfig)
    <@> mkNamedAPI @'("ilock", ChannelsConfig) (updateLockStatus @ChannelsConfig)
    <@> mkNamedAPI @'("ilock", PreventAdminlessGroupsConfig) (updateLockStatus @PreventAdminlessGroupsConfig)
    <@> mkNamedAPI @'("ilock", CellsConfig) (updateLockStatus @CellsConfig)
    <@> mkNamedAPI @'("ilock", ConsumableNotificationsConfig) (updateLockStatus @ConsumableNotificationsConfig)
    <@> mkNamedAPI @'("ilock", ChatBubblesConfig) (updateLockStatus @ChatBubblesConfig)
    <@> mkNamedAPI @'("ilock", AppsConfig) (updateLockStatus @AppsConfig)
    <@> mkNamedAPI @'("ilock", SimplifiedUserConnectionRequestQRCodeConfig) (updateLockStatus @SimplifiedUserConnectionRequestQRCodeConfig)
    <@> mkNamedAPI @'("ilock", StealthUsersConfig) (updateLockStatus @StealthUsersConfig)
    <@> mkNamedAPI @'("ilock", MeetingsConfig) (updateLockStatus @MeetingsConfig)
    <@> mkNamedAPI @'("ilock", MeetingsPremiumConfig) (updateLockStatus @MeetingsPremiumConfig)
    <@> mkNamedAPI @'("ilock", BackgroundEffectsConfig) (updateLockStatus @BackgroundEffectsConfig)
    <@> mkNamedAPI @'("ilock", TotpConfig) (updateLockStatus @TotpConfig)
    -- all features
    <@> mkNamedAPI @"feature-configs-internal" (maybe getAllTeamFeaturesForServer getAllTeamFeaturesForUser)

cellsAPI :: API ICellsAPI GalleyEffects
cellsAPI = mkNamedAPI @"set-cells-state" updateCellsState

rmUser ::
  forall r.
  ( Member BackendNotificationQueueAccess r,
    Member UserClientIndexStore r,
    Member ConversationStore r,
    Member (Error DynError) r,
    Member (Error FederationError) r,
    Member NotificationSubsystem r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member Now r,
    Member (ListItems LegacyPaging TeamId) r,
    Member P.TinyLog r,
    Member TeamStore r,
    Member FeaturesConfigSubsystem r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  Sem r ()
rmUser lusr conn = do
  let nRange1000 = toRange (Proxy @1000) :: Range 1 1000 Int32
  -- NB: the order of 'leaveTeams' and 'goConvPages' is load-bearing,
  -- and they partition the work between them rather than overlapping.
  --
  -- 'leaveTeams' removes the user from the conversations of their team,
  -- and it does so by deleting rows from the same @conversation_member@ table
  -- that 'conversationIdsPageFrom' reads. So by the time 'goConvPages' runs, the
  -- team conversations are no longer enumerated and 'leaveLocalConversations'
  -- only sees the remaining, non-team ones.
  --
  -- That is correct only because each step removes the user from MLS groups
  -- itself: 'leaveTeams' via 'deleteUserFromTeamConversations' and 'goConvPages'
  -- via 'removeUser' below. If either stops doing that, the members left in
  -- those groups never receive a remove proposal and the deleted user's leaf
  -- goes stale.
  --
  -- Swapping the two steps is not a fix: 'leaveLocalConversations'
  -- does not delete team 1:1 conversations the way
  -- 'deleteUserFromTeamConversations' does: the two emit different
  -- events (a 'ConversationRemoveMembers' action event vs. an
  -- 'EdMembersLeave' member-leave event). This smells like our
  -- architecture is a bit lopsided, but would need further
  -- investigation.
  --
  -- MLS 1:1 conversations are the exception to that partition: they never
  -- carry a team id, so they are not team conversations, and they are not
  -- all about the team either (a 1:1 backed by a connection has nothing to do
  -- with it, and a user without a team has 1:1s too).  When a user merely
  -- leaves a team, 'deleteUserFromTeamConversations' cleans up the ones the
  -- team no longer justifies; here it is told not to
  -- ('AccountDeletionHandlesOne2Ones'), because 'goConvPages' removes the
  -- user from all of them anyway.  That way they are handled in one place
  -- and one pass, and not looked at twice.
  --
  -- Team memberships are drained with the 'LegacyPaging' instantiation (a
  -- plain, exclusive TeamId keyset cursor), which both the Cassandra and the
  -- Postgres interpreters support.
  leaveTeams Nothing
  allConvIds <- conversationIdsPageFrom lusr (GetPaginatedConversationIds Nothing nRange1000)
  goConvPages nRange1000 allConvIds

  deleteClients (tUnqualified lusr)
  where
    nRange100 = toRange (Proxy @100) :: Range 1 100 Int32

    leaveTeams :: Maybe TeamId -> Sem r ()
    leaveTeams mcursor = do
      page <- listTeams @LegacyPaging (tUnqualified lusr) mcursor nRange100
      for_ (resultSetResult page) $ \tid -> do
        toNotify <-
          handleImpossibleErrors $
            getFeatureForTeam @_ @LimitedEventFanoutConfig tid
              >>= ( \case
                      FeatureStatusEnabled -> Left <$> E.getTeamAdmins tid
                      FeatureStatusDisabled -> Right <$> TeamSubsystem.getTeamMembersForFanout tid
                  )
                . (.status)
        uncheckedDeleteTeamMember lusr conn AccountDeletionHandlesOne2Ones tid (tUnqualified lusr) toNotify
      when (resultSetType page == ResultSetTruncated) $
        for_ (lastMay (resultSetResult page)) (leaveTeams . Just)
    goConvPages :: Range 1 1000 Int32 -> ConvIdsPage -> Sem r ()
    goConvPages range page = do
      let (localConvs, remoteConvs) = partitionQualified lusr (mtpResults page)
      leaveLocalConversations localConvs
      traverse_ leaveRemoteConversations (rangedChunks remoteConvs)
      when (mtpHasMore page) $ do
        let nextState = mtpPagingState page
            nextQuery = GetPaginatedConversationIds (Just nextState) range
        newCids <- conversationIdsPageFrom lusr nextQuery
        goConvPages range newCids

    -- The @'NotATeamMember@ and @'TeamNotFound@ errors cannot happen at this
    -- point: the user is a team member because we fetched the list of teams
    -- they are member of, and conversely the list of teams was fetched exactly
    -- for this user so it cannot be that the team is not found. Therefore, this
    -- helper just drops the errors.
    handleImpossibleErrors ::
      Sem
        ( ErrorS 'NotATeamMember
            ': ErrorS 'TeamNotFound
            ': r
        )
        a ->
      Sem r a
    handleImpossibleErrors action =
      mapToDynamicError @'TeamNotFound (mapToDynamicError @'NotATeamMember action)

    leaveLocalConversations :: [ConvId] -> Sem r ()
    leaveLocalConversations ids = do
      cc <- ConversationStore.getConversations ids
      now <- Now.get
      pp <- for cc $ \c -> case Data.convType c of
        SelfConv -> pure Nothing
        One2OneConv
          -- A Proteus 1:1 conversation has no MLS group, and its remaining
          -- party is told about the deletion by the user-deleted event, so the
          -- member row is all there is to remove.
          | c.protocol == ProtocolProteus ->
              ConversationStore.deleteMemberRowsOnly ConversationStore.ProteusOnlyConversation c.id_ (UserList [tUnqualified lusr] []) $> Nothing
          -- An MLS 1:1 conversation is left like a regular one: without the
          -- remove proposal, the remaining party's MLS group keeps a stale leaf
          -- for a user that does not exist any more, and without the
          -- member-leave event, the proposal would refer to a member that the
          -- remaining party's conversation state still lists.  This is the
          -- only place that removes a deleted user from their MLS 1:1
          -- conversations (see the comment at the top of 'rmUser').
          | otherwise -> leaveWithEvent now c
        ConnectConv -> ConversationStore.deleteMemberRowsOnly ConversationStore.ProteusOnlyConversation c.id_ (UserList [tUnqualified lusr] []) $> Nothing
        RegularConv -> leaveWithEvent now c

      pushNotifications (catMaybes pp)

    -- Remove the user from the conversation (and its MLS group, if any), and
    -- tell the remaining members, local and remote.
    leaveWithEvent :: UTCTime -> StoredConversation -> Sem r (Maybe Push)
    leaveWithEvent now c
      | tUnqualified lusr `isMember` c.localMembers = do
          let qUser = tUntagged lusr
          runError (removeUser (qualifyAs lusr c) RemoveUserIncludeMain qUser) >>= \case
            Left e -> P.err $ Log.msg ("failed to send remove proposal: " <> internalErrorDescription e)
            Right _ -> pure ()
          ConversationStore.deleteMemberRowsOnly ConversationStore.MlsHandledByCaller c.id_ (UserList [tUnqualified lusr] [])
          let e =
                Event
                  { evtConv = tUntagged (qualifyAs lusr c.id_),
                    evtSubConv = Nothing,
                    evtFrom = EventFromUser qUser,
                    evtTime = now,
                    evtTeam = Nothing,
                    evtData = EdMembersLeave EdReasonDeleted (QualifiedUserIdList [qUser])
                  }
          for_ (bucketRemote (fmap (.id_) c.remoteMembers)) $ notifyRemoteMembers now qUser c
          pure . Just $
            def
              { origin = Just (tUnqualified lusr),
                json = toJSONObject e,
                recipients = map localMemberToRecipient c.localMembers,
                isCellsEvent = shouldPushToCells c.metadata e,
                conn,
                route = PushV2.RouteDirect
              }
      | otherwise = pure Nothing

    -- FUTUREWORK: This could be optimized to reduce the number of RPCs
    -- made. When a team is deleted the burst of RPCs created here could
    -- lead to performance issues. We should cover this in a performance
    -- test.
    notifyRemoteMembers :: UTCTime -> Qualified UserId -> StoredConversation -> Remote [UserId] -> Sem r ()
    notifyRemoteMembers now qUser c remotes = do
      let cid = c.id_
          convUpdate =
            ConversationUpdate
              { time = now,
                origUserId = qUser,
                convId = cid,
                alreadyPresentUsers = tUnqualified remotes,
                action = SomeConversationAction (sing @'ConversationLeaveTag) (),
                extraConversationData = def
              }
      enqueueNotification Q.Persistent remotes $ do
        makeConversationUpdateBundle convUpdate
          >>= sendBundle

    leaveRemoteConversations :: Range 1 UserDeletedNotificationMaxConvs [Remote ConvId] -> Sem r ()
    leaveRemoteConversations cids =
      for_ (bucketRemote (fromRange cids)) $ \remoteConvs -> do
        let userDelete = UserDeletedConversationsNotification (tUnqualified lusr) (unsafeRange (tUnqualified remoteConvs))
        let rpc = fedQueueClient @'OnUserDeletedConversationsTag userDelete
        enqueueNotification Q.Persistent remoteConvs rpc

deleteLoop :: App ()
deleteLoop = do
  q <- view deleteQueue
  safeForever "deleteLoop" $ do
    i@(TeamItem tid usr con) <- Q.pop q
    env <- ask
    liftIO (evalGalleyToIO env (doDelete usr con tid))
      `catchAny` someError q i
  where
    someError q i x = do
      err $ "error" .= show x ~~ msg (val "failed to delete")
      ok <- Q.tryPush q i
      unless ok $
        err (msg (val "delete queue is full, dropping item") ~~ "item" .= show i)
      liftIO $ threadDelay 1000000

    doDelete usr con tid = do
      lusr <- qualifyLocal usr
      TeamSubsystem.internalFinalizeDeleteTeam lusr con tid

safeForever :: String -> App () -> App ()
safeForever funName action =
  forever $
    action `catchAny` \exc -> do
      err $ "error" .= show exc ~~ msg (val $ UTF8.fromString funName <> " failed")
      threadDelay 60000000 -- pause to keep worst-case noise in logs manageable

guardLegalholdPolicyConflictsH ::
  ( Member BrigAPIAccess r,
    Member (Input FeatureFlags) r,
    Member P.TinyLog r,
    Member (ErrorS 'MissingLegalholdConsent) r,
    Member (ErrorS 'MissingLegalholdConsentOldClients) r,
    Member TeamSubsystem r
  ) =>
  GuardLegalholdPolicyConflicts ->
  Sem r ()
guardLegalholdPolicyConflictsH glh = do
  mapError @LegalholdConflicts (const $ Tagged @'MissingLegalholdConsent ()) $
    mapError @LegalholdConflictsOldClients (const $ Tagged @'MissingLegalholdConsentOldClients ()) $
      guardLegalholdPolicyConflicts (glhProtectee glh) (glhUserClients glh)

-- | Get an MLS conversation client list
iGetMLSClientListForConv ::
  forall r.
  (Member ConversationStore r) =>
  GroupId ->
  Sem r ClientList
iGetMLSClientListForConv gid = do
  cm <- ConversationStore.lookupMLSClients gid
  pure $ ClientList (concatMap (Map.keys . snd) (Map.assocs (unClientMap cm)))

-- | Get the member client rows of an MLS group, including leaf indices.
-- Clients with a pending removal are excluded.
iGetMLSMemberClients ::
  forall r.
  (Member ConversationStore r) =>
  GroupId ->
  Sem r MLSMemberClientList
iGetMLSMemberClients gid = do
  cm <- ConversationStore.lookupMLSClients gid
  pure $
    MLSMemberClientList
      [ MLSMemberClient
          { mmcClient = ClientIdentity (qDomain quid) (qUnqualified quid) cid,
            mmcLeafIndex = idx
          }
      | (quid, clients) <- Map.assocs (unClientMap cm),
        (cid, idx) <- Map.assocs clients
      ]

-- | Deletes a single member-client row; support/ops manual repair tool and
-- damage injector for integration tests.
iDeleteMLSMemberClient ::
  forall r.
  (Member ConversationStore r, Member P.TinyLog r) =>
  GroupId ->
  Domain ->
  UserId ->
  ClientId ->
  Sem r ()
iDeleteMLSMemberClient gid dom uid cid = do
  P.warn $
    Log.msg ("deleting MLS member-client row" :: ByteString)
      . Log.field "groupId" (UTF8.fromString (show gid))
      . Log.field "userDomain" (domainText dom)
      . Log.field "user" (idToText uid)
      . Log.field "client" (clientToText cid)
  ConversationStore.removeMLSClients gid (Qualified uid dom) (Set.singleton cid)
