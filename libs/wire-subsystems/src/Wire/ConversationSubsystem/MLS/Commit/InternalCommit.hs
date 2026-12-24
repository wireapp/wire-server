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

module Wire.ConversationSubsystem.MLS.Commit.InternalCommit (processInternalCommit) where

import Control.Comonad
import Control.Error.Util (hush)
import Control.Lens
import Control.Lens.Extras (is)
import Control.Monad.Codensity
import Data.Default
import Data.Id
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Data.Tuple.Extra
import Galley.Types.Conversations.One2One (one2OneConvId)
import Galley.Types.Error
import Imports
import Polysemy
import Polysemy.Async (Async)
import Polysemy.Async qualified as P
import Polysemy.Error
import Polysemy.Input (Input)
import Polysemy.Resource (Resource)
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Action
import Wire.API.Conversation.Config (ConversationSubsystemConfig)
import Wire.API.Conversation.Protocol
import Wire.API.Conversation.Role
import Wire.API.Error.Galley
import Wire.API.Event.LeaveReason
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Commit
import Wire.API.MLS.Credential
import Wire.API.MLS.Proposal
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.API.Unreachable
import Wire.API.User (BaseProtocolTag (BaseProtocolMLSTag))
import Wire.ConversationStore
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Action
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.MLS.CheckClients
import Wire.ConversationSubsystem.MLS.Commit.Core
import Wire.ConversationSubsystem.MLS.Conversation
import Wire.ConversationSubsystem.MLS.IncomingMessage
import Wire.ConversationSubsystem.MLS.One2One
import Wire.ConversationSubsystem.MLS.Proposal
import Wire.ConversationSubsystem.MLS.Util
import Wire.ConversationSubsystem.Util
import Wire.FederationSubsystem
import Wire.ProposalStore
import Wire.Sem.Random (Random)
import Wire.StoredConversation
import Wire.TeamSubsystem (TeamSubsystem)
import Wire.UserList (toUserList)

processInternalCommit ::
  forall r.
  ( HasProposalEffects r,
    Member Resource r,
    Member Async r,
    Member Random r,
    Member MLSCommitLockStore r,
    Member FederationSubsystem r,
    Member TeamSubsystem r,
    Member (Input ConversationSubsystemConfig) r
  ) =>
  SenderIdentity ->
  Maybe ConnId ->
  Local ConvOrSubConv ->
  CipherSuiteTag ->
  Bool ->
  Epoch ->
  ProposalAction ->
  Commit ->
  [StoredProposal] ->
  Codensity (Sem r) [LocalConversationUpdate]
processInternalCommit senderIdentity con lConvOrSub ciphersuite ciphersuiteUpdate epoch action commit storedProposals = do
  let convOrSub = tUnqualified lConvOrSub
      qusr = cidQualifiedUser senderIdentity.client
      cm = convOrSub.members
      newUserClients = Map.assocs (unClientMap (paAdd action))
  lift $ checkReferences storedProposals commit

  -- check update path
  lift $ traverse_ (checkUpdatePath lConvOrSub senderIdentity ciphersuite) commit.path

  withCommitLock (fmap (.id) lConvOrSub) (cnvmlsGroupId convOrSub.mlsMeta) epoch
  lift $ do
    -- no client can be directly added to a subconversation
    when (is _SubConv convOrSub && any ((senderIdentity.client /=) . fst) (cmAssocs (paAdd action))) $
      throw (mlsProtocolError "Add proposals in subconversations are not supported")

    when (is _SubConv convOrSub && (not (Set.null action.paHistoryClientAdd) || not (Set.null action.paHistoryClientRemove))) $
      throw (mlsProtocolError "History client proposals in subconversations are not supported")

    events <-
      if convOrSub.migrationState == MLSMigrationMLS
        then do
          -- Note [client removal]
          -- We support two types of removals:
          --  1. when a user is removed from a group, all their clients have to be removed
          --  2. when a client is deleted, that particular client (but not necessarily
          --     other clients of the same user) has to be removed.
          --
          -- Type 2 requires no special processing on the backend, so here we filter
          -- out all removals of that type, so that further checks and processing can
          -- be applied only to type 1 removals.
          --
          -- Furthermore, subconversation clients can be removed arbitrarily, so this
          -- processing is only necessary for main conversations. In the
          -- subconversation case, an empty list is returned.
          membersToRemove <- case convOrSub of
            SubConv _ _ -> pure []
            Conv _ -> mapMaybe hush <$$> for (Map.assocs (unClientMap (paRemove action))) $
              \(qtarget, Map.keysSet -> clients) -> runError @() $ do
                let clientsInConv = foldMap Map.keysSet (cmLookup qtarget cm)
                let removedClients = Set.intersection clients clientsInConv

                -- ignore user if none of their clients are being removed
                when (Set.null removedClients) $ throw ()

                -- return error if the user is trying to remove themself
                when (cidQualifiedUser senderIdentity.client == qtarget) $
                  throw ConversationSubsystemErrorMLSSelfRemovalNotAllowed

                -- FUTUREWORK: add tests against this situation for conv v subconv
                when (removedClients /= clientsInConv) $ do
                  logMLSClientMismatch
                    "remove"
                    qtarget
                    clients
                    clientsInConv
                    (cnvmlsGroupId convOrSub.mlsMeta)
                    epoch
                  throw ConversationSubsystemErrorMLSClientMismatch

                pure qtarget

          -- For each user, we compare their clients with the ones being added
          -- to the conversation, and return a list of users for of which we
          -- were unable to get a list of MLS-capable clients.
          --
          -- Again, for subconversations there is no need to check anything
          -- here, so we simply return the empty list.
          failedAddFetching <- case convOrSub.id of
            SubConv _ _ -> pure [] -- FUTUREWORK: fold this case into checkClients
            Conv _ -> checkClients lConvOrSub ciphersuite (cnvmlsGroupId convOrSub.mlsMeta) epoch (paAdd action)
          for_
            (unreachableFromList failedAddFetching)
            (throw . unreachableUsersToUnreachableBackends)

          -- Some types of conversations are created lazily on the first
          -- commit. We do that here, with the commit lock held, but before
          -- applying changes to the member list.
          case convOrSub.id of
            SubConv cnv sub | epoch == Epoch 0 -> do
              -- create subconversation if it doesn't exist
              msub' <- getSubConversation cnv sub
              when (isNothing msub') $
                void $
                  upsertSubConversation
                    cnv
                    sub
                    convOrSub.mlsMeta.cnvmlsGroupId
              pure []
            Conv _
              | convOrSub.meta.cnvmType == One2OneConv
                  && epoch == Epoch 0 -> do
                  -- create 1-1 conversation with the users as members, set
                  -- epoch to 0 for now, it will be incremented later
                  let senderUser = cidQualifiedUser senderIdentity.client
                      mlsConv = fmap (.conv) lConvOrSub
                      lconv = fmap mcConv mlsConv
                  conv <- case filter ((/= senderUser) . fst) newUserClients of
                    [(otherUser, _)] ->
                      createMLSOne2OneConversation
                        senderUser
                        otherUser
                        mlsConv
                    _ ->
                      throw
                        ( mlsProtocolError
                            "The first commit in a 1-1 conversation should add exactly 1 other user"
                        )
                  -- notify otherUser about being added to this 1-1 conversation
                  let bm = convBotsAndMembers conv
                  members <-
                    note
                      ( InternalErrorWithDescription
                          "Unexpected empty member list in MLS 1-1 conversation"
                      )
                      $ nonEmpty (bmQualifiedMembers lconv bm)
                  update <-
                    sendConversationActionNotifications
                      SConversationJoinTag
                      senderUser
                      False
                      con
                      lconv
                      bm
                      ConversationJoin
                        { users = members,
                          role = roleNameWireMember,
                          joinType = def
                        }
                      def
                  pure [update]
            -- The other party of an existing 1-1 conversation is being added
            -- back.  They can only have left it because the backend removed
            -- them when the relationship that justified the conversation ended
            -- (see
            -- 'Wire.ConversationSubsystem.Update.deleteUserFromTeamOne2OneConversations'),
            -- and the conversation was kept for the remaining party.  Adding
            -- members is not allowed in 1-1 conversations in general (see
            -- 'checkConversationType'), so this is checked here instead: the
            -- added user must be the one this conversation is the 1-1 with, and
            -- the two must be allowed to talk again, by the same rule as for
            -- getting the conversation in the first place.
            Conv cnvId
              | convOrSub.meta.cnvmType == One2OneConv,
                null membersToRemove,
                [otherUser] <-
                  filter
                    (`Set.notMember` existingMembers (fmap (mcConv . (.conv)) lConvOrSub))
                    (map fst newUserClients) -> do
                  let senderUser = cidQualifiedUser senderIdentity.client
                      lconv = fmap (mcConv . (.conv)) lConvOrSub
                  unless
                    ( otherUser /= senderUser
                        && one2OneConvId BaseProtocolMLSTag senderUser otherUser
                          == tUntagged (qualifyAs lConvOrSub cnvId)
                    )
                    $ throw
                      ( mlsProtocolError
                          "Only the other party of a 1-1 conversation can be added to it"
                      )
                  lsender <-
                    foldQualified
                      lConvOrSub
                      pure
                      (const (throw ConversationSubsystemErrorConvAccessDenied))
                      senderUser
                  ensureConnectedOrSameTeam lsender [otherUser]
                  handleNoChanges $ do
                    (extraTargets, joinAction) <-
                      addMembersToLocalConversation
                        (fmap (.id_) lconv)
                        (toUserList lconv [otherUser])
                        roleNameWireMember
                        def
                    update <-
                      sendConversationActionNotifications
                        SConversationJoinTag
                        senderUser
                        False
                        con
                        lconv
                        (convBotsAndMembers (tUnqualified lconv) <> extraTargets)
                        joinAction
                        def
                    pure [update]
            SubConv _ _ -> pure []
            Conv _ -> do
              -- remove users from the conversation and send events
              removeEvents <-
                foldMap
                  (removeMembers qusr con lConvOrSub)
                  (nonEmpty membersToRemove)

              -- add users to the conversation and send events
              addEvents <-
                foldMap (addMembers qusr con lConvOrSub)
                  . nonEmpty
                  . map fst
                  $ newUserClients
              pure (addEvents <> removeEvents)
        else do
          -- In the mixed state, membership is governed by Proteus, so only the
          -- added clients themselves are validated.
          failedAddFetching <- case convOrSub.id of
            SubConv _ _ -> pure []
            Conv _ ->
              checkAddedClients
                lConvOrSub
                ciphersuite
                (cnvmlsGroupId convOrSub.mlsMeta)
                epoch
                (paAdd action)
          for_
            (unreachableFromList failedAddFetching)
            (throw . unreachableUsersToUnreachableBackends)
          pure []

    let gid = cnvmlsGroupId convOrSub.mlsMeta
    -- Remove clients from the conversation state. This includes client removals
    -- of all types (see Note [client removal]).
    for_ (Map.assocs (unClientMap (paRemove action))) $ \(qtarget, clients) -> do
      removeMLSClients gid qtarget (Map.keysSet clients)

    -- add clients to the conversation state
    -- Note: safe to run concurrently because the children only perform store
    -- writes on disjoint rows. The store children fail via IO exceptions
    -- (addMLSClients runs through embedClient, a pure IO embed), which the
    -- Async interpretation rethrows. An 'Error'-effect throw in a child is
    -- forwarded by the in-thread mapError interpreters (cf. Galley.App) to
    -- the residual error, whose interpreter sits outside asyncToIOFinal;
    -- Polysemy collapses the child result to 'Nothing'. The 'Nothing' guard
    -- below turns that into a hard commit failure instead of a silently
    -- dropped write.
    results <-
      P.sequenceConcurrently $
        flip fmap newUserClients $ \(qtarget, newClients) ->
          addMLSClients gid qtarget $
            Set.fromList [(cid, idx) | (cid, (idx, _)) <- Map.assocs newClients]
    when (Nothing `elem` results) $
      throw
        ( InternalErrorWithDescription
            "A concurrent client-store write failed while processing commit"
        )

    for_ action.paHistoryClientAdd $ uncurry (addHistoryClient gid)

    for_ action.paHistoryClientRemove $ \(hid, _) -> removeHistoryClient gid hid

    -- set cipher suite
    when ciphersuiteUpdate $ case convOrSub.id of
      Conv cid -> setConversationCipherSuite cid ciphersuite
      SubConv cid sub -> setSubConversationCipherSuite cid sub ciphersuite
    -- increment epoch number
    for_ lConvOrSub incrementEpochNoRead

    pure events

addMembers ::
  ( HasProposalActionEffects r,
    Member FederationSubsystem r,
    Member TeamSubsystem r
  ) =>
  Qualified UserId ->
  Maybe ConnId ->
  Local ConvOrSubConv ->
  NonEmpty (Qualified UserId) ->
  Sem r [LocalConversationUpdate]
addMembers qusr con lConvOrSub users = case tUnqualified lConvOrSub of
  Conv mlsConv -> do
    let lconv = qualifyAs lConvOrSub (mcConv mlsConv)
    -- FUTUREWORK: update key package ref mapping to reflect conversation membership
    foldMap
      ( handleNoChanges
          . handleMLSProposalFailures @ProposalErrors
          . fmap pure
          . updateLocalConversationUncheckedJoin lconv qusr con
          . (\uids -> ConversationJoin uids roleNameWireMember def)
      )
      . nonEmpty
      . filter (flip Set.notMember (existingMembers lconv))
      . toList
      $ users
  SubConv _ _ -> pure []

removeMembers ::
  ( HasProposalActionEffects r,
    Member TeamSubsystem r
  ) =>
  Qualified UserId ->
  Maybe ConnId ->
  Local ConvOrSubConv ->
  NonEmpty (Qualified UserId) ->
  Sem r [LocalConversationUpdate]
removeMembers qusr con lConvOrSub users = case tUnqualified lConvOrSub of
  Conv mlsConv -> do
    let lconv = qualifyAs lConvOrSub (mcConv mlsConv)
    foldMap
      ( handleNoChanges
          . handleMLSProposalFailures @ProposalErrors
          . fmap pure
          . updateLocalConversationUncheckedRemoveMembers lconv qusr con
          . flip ConversationRemoveMembers EdReasonRemoved
      )
      . nonEmpty
      . filter (flip Set.member (existingMembers lconv))
      . toList
      $ users
  SubConv _ _ -> pure []

handleNoChanges :: (Monoid a) => Sem (Error NoChanges ': r) a -> Sem r a
handleNoChanges = fmap fold . runError

existingLocalMembers :: Local StoredConversation -> Set (Qualified UserId)
existingLocalMembers lconv =
  (Set.fromList . map (fmap (.id_) . tUntagged)) (traverse (.localMembers) lconv)

existingRemoteMembers :: Local StoredConversation -> Set (Qualified UserId)
existingRemoteMembers lconv =
  Set.fromList . map (tUntagged . (.id_)) . (.remoteMembers) . tUnqualified $
    lconv

existingMembers :: Local StoredConversation -> Set (Qualified UserId)
existingMembers lconv = existingLocalMembers lconv <> existingRemoteMembers lconv

checkReferences ::
  (Member (Error ConversationSubsystemError) r) =>
  [StoredProposal] -> Commit -> Sem r ()
checkReferences allPendingProposals commit = do
  let referencedProposals = Set.fromList $ mapMaybe (\x -> preview _Ref x) commit.proposals
  let (includedProposals, missingProposals) =
        partition
          (\prop -> Set.member prop.ref referencedProposals)
          allPendingProposals
  -- If there are missing proposals, check if they refer to clients that are
  -- deleted by other proposals. This ensures that even in the edge case where
  -- the backend has issued duplicated remove proposals, commits are not
  -- rejected unnecessarily.
  unless (null missingProposals) $ do
    let getDeletedIndex prop = case (prop.origin, prop.proposal.value) of
          (Just ProposalOriginBackend, RemoveProposal i) -> Just i
          _ -> Nothing
    let deletedIndices = Set.fromList $ foldMap (toList . getDeletedIndex) includedProposals
    for_ missingProposals $ \prop -> do
      case getDeletedIndex prop of
        Just i | Set.member i deletedIndices -> pure ()
        _ -> throw ConversationSubsystemErrorMLSCommitMissingReferences
