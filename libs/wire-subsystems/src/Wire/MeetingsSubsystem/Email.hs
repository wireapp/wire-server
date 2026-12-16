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

-- | Recipient computation and dispatch for meeting emails (WPB-25932,
-- WPB-30563). Every email kind reaches the invited (external) addresses and
-- the registered local conversation members with a verified email; remote
-- (federated) members are not mailed. Also hosts the shared meeting helpers
-- used by get/list/join (join-link and meeting rendering) and the team
-- meetings-feature gate.
module Wire.MeetingsSubsystem.Email
  ( MeetingEmailDispatch (..),
    codeURIBase,
    conversationMemberIds,
    dispatchMeetingEmails,
    emailsMinus,
    mkApiMeeting,
    nubEmails,
    prepareMeetingEmails,
    sendMeetingEmailsFor,
    sendInviteListChanges,
    sendMeetingMembersAddedEmailAsync,
    sendMeetingMembersRemovedEmailAsync,
    storedMeetingToMeeting,
    teamMeetingsEnabled,
  )
where

import Control.Exception (throwIO)
import Data.ByteString.Conversion (toByteString')
import Data.Domain (Domain)
import Data.Id
import Data.List.Extra qualified as List
import Data.Misc (HttpsUrl)
import Data.Qualified (Qualified (..), qUnqualified)
import Data.Set qualified as Set
import Data.Text qualified as T
import Imports
import Polysemy
import Polysemy.Async (Async)
import Polysemy.Async qualified as P
import Polysemy.Error hiding (fromException)
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as TinyLog
import System.Logger qualified as Log
import Wire.API.Error.Galley (MeetingError (..))
import Wire.API.Locale (Locale)
import Wire.API.Meeting qualified as API
import Wire.API.Routes.Internal.Brig (MeetingEmailKind (..), SendMeetingEmails (..))
import Wire.API.Team.Feature (FeatureStatus (..), LockableFeature (..), MeetingsConfig, MeetingsPremiumConfig, emailsSending)
import Wire.API.User (EmailAddress, User (..), UserType (..), fromName, userEmail)
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.BrigAPIAccess qualified as BrigAPIAccess
import Wire.CodeStore
import Wire.CodeStore qualified as CodeStore
import Wire.CodeStore.Code (Code (..))
import Wire.FeaturesConfigSubsystem (FeaturesConfigSubsystem, getFeatureForTeam)
import Wire.MeetingsStore qualified as Store
import Wire.ParseException (ParseException)
import Wire.RpcException
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.StoredConversation (LocalMember (..), StoredConversation (..), localBotsAndUsers)
import Wire.UserKeyStore (emailKeyUniq, mkEmailKey)

-- | Resolve the join-link base for a domain. 'Nothing' means the deployment
-- has no join-link URI configured for the user's domain (multi-ingress mode
-- with the domain missing from the map): API callers fail with
-- 'LinkUnavailable' instead of pointing at an unconfigured endpoint.
codeURIBase :: (Member CodeStore r) => Domain -> Sem r (Maybe HttpsUrl)
codeURIBase = CodeStore.getConversationCodeURI . Just

-- | Local users of a conversation who may receive meeting emails: bots and
-- services are excluded ('localBotsAndUsers'); the meeting creator is
-- excluded by 'prepareMeetingEmails'.
conversationMemberIds :: StoredConversation -> [UserId]
conversationMemberIds conv = map (.id_) users
  where
    (_, users) = localBotsAndUsers conv.localMembers

-- | Whether the @meetings@ feature is enabled for a team. No team (personal
-- user) means enabled.
teamMeetingsEnabled :: (Member FeaturesConfigSubsystem r) => Maybe TeamId -> Sem r Bool
teamMeetingsEnabled = \case
  Nothing -> pure True
  Just teamId -> do
    meetingFeature <- getFeatureForTeam @_ @MeetingsConfig teamId
    pure $ meetingFeature.status == FeatureStatusEnabled

-- | Whether the owning team has @meetingsPremium.emails_sending@ enabled.
-- No team (personal user) means disabled.
teamEmailsSendingEnabled :: (Member FeaturesConfigSubsystem r) => Maybe TeamId -> Sem r Bool
teamEmailsSendingEnabled = \case
  Nothing -> pure False
  Just teamId -> do
    feature <- getFeatureForTeam @_ @MeetingsPremiumConfig teamId
    pure $ feature.status == FeatureStatusEnabled && emailsSending feature.config

-- | Run a brig lookup best-effort: typed errors and IO exceptions (brig
-- non-2xx, transport failures) are warn-logged (with the given description)
-- and collapsed to 'Nothing'. Cancellation (request timeout, shutdown) is
-- rethrown. Same composition as 'pushBestEffort' in
-- "Wire.NotificationSubsystem.Interpreter".
brigLookupBestEffort ::
  ( Member (Final IO) r,
    Member TinyLog r
  ) =>
  -- | Failure description, logged after @meeting email skipped: @.
  ByteString ->
  -- | Meeting the lookup is for (logged).
  MeetingId ->
  Sem (Error SomeException : r) a ->
  -- | Extracts the result; 'Nothing' yields 'Nothing'.
  (a -> Maybe b) ->
  Sem r (Maybe b)
brigLookupBestEffort what mid action fromResult =
  errorToIOFinal @SomeException (fromExceptionSem @SomeException action) >>= \case
    Left e
      | Just (SomeAsyncException _) <- fromException e -> embedFinal (throwIO e)
      | otherwise -> warn (T.pack (displayException e)) >> pure Nothing
    Right r -> pure (fromResult r)
  where
    warn err =
      TinyLog.warn $
        Log.msg ("meeting email skipped: " <> what)
          . Log.field "meetingId" (toByteString' mid)
          . Log.field "error" err

-- | Host identity and locale for meeting emails, taken from the creator's
-- brig profile. 'Nothing' (after a warning) when the creator is unknown or
-- has no verified email address: the templates render "${host_name}
-- (${host_email})", so they cannot be rendered meaningfully.
meetingHostProfile ::
  (Member BrigAPIAccess r, Member TinyLog r) =>
  Store.StoredMeeting ->
  Sem r (Maybe (Text, EmailAddress, Locale))
meetingHostProfile meeting = do
  users <- BrigAPIAccess.getUsers [meeting.creator]
  case listToMaybe users of
    Just user
      | Just email <- userEmail user ->
          pure (Just (fromName user.userDisplayName, email, user.userLocale))
    _ -> do
      TinyLog.warn $
        Log.msg ("meeting email skipped: creator unknown or has no verified email address" :: ByteString)
          . Log.field "meetingId" (toByteString' meeting.id)
      pure Nothing

-- | 'meetingHostProfile' that cannot fail: see 'brigLookupBestEffort'.
meetingHostProfileBestEffort ::
  ( Member BrigAPIAccess r,
    Member (Final IO) r,
    Member TinyLog r
  ) =>
  Store.StoredMeeting ->
  Sem r (Maybe (Text, EmailAddress, Locale))
meetingHostProfileBestEffort meeting =
  brigLookupBestEffort "host profile lookup failed" meeting.id (meetingHostProfile meeting) id

-- | Display name of a user, for attributing an invitation to the member who
-- added its recipient. 'Nothing' when brig does not know the user or the
-- lookup fails (warn-logged): callers fall back to the creator's name.
userDisplayNameBestEffort ::
  ( Member BrigAPIAccess r,
    Member (Final IO) r,
    Member TinyLog r
  ) =>
  Store.StoredMeeting ->
  UserId ->
  Sem r (Maybe Text)
userDisplayNameBestEffort sm uid =
  brigLookupBestEffort "inviter profile lookup failed" sm.id (BrigAPIAccess.getUsers [uid]) $
    fmap (fromName . userDisplayName) . listToMaybe

-- | Verified email addresses of the registered users among the given users:
-- regular (non-app, non-bot) activated accounts ('getUsers' omits pending
-- invitations and deleted users) whose email is verified; suspended users are
-- mailed too. Users brig does not know are dropped. Best-effort: a lookup
-- failure is warn-logged and yields Nothing. No RPC for an empty list.
memberEmailAddresses ::
  ( Member BrigAPIAccess r,
    Member (Final IO) r,
    Member TinyLog r
  ) =>
  Store.StoredMeeting ->
  [UserId] ->
  Sem r (Maybe [EmailAddress])
memberEmailAddresses _ [] = pure (Just [])
memberEmailAddresses sm uids =
  brigLookupBestEffort "member profile lookup failed" sm.id (BrigAPIAccess.getUsers uids) $
    \users -> Just [e | u <- users, userType u == UserTypeRegular, Just e <- [userEmail u]]

-- | Addresses are compared the way brig matches them to accounts
-- ('mkEmailKey': local and domain parts lowercased), so an address typed
-- with a different case is not a different recipient.
emailIdentity :: EmailAddress -> Text
emailIdentity = emailKeyUniq . mkEmailKey

-- | Remove duplicate addresses (by 'emailIdentity'), keeping the first one.
nubEmails :: [EmailAddress] -> [EmailAddress]
nubEmails = List.nubOrdOn emailIdentity

-- | The addresses of the first list not in the second (by 'emailIdentity').
-- Order, duplicates and spelling of the first list are kept.
emailsMinus :: [EmailAddress] -> [EmailAddress] -> [EmailAddress]
emailsMinus xs ys = filter (not . inEmails ys) xs

inEmails :: [EmailAddress] -> EmailAddress -> Bool
inEmails ys = let s = Set.fromList (map emailIdentity ys) in (`Set.member` s) . emailIdentity

-- | Pure meeting-record construction given the already-produced join link
-- and the live code's password flag.
mkApiMeeting :: Domain -> HttpsUrl -> Bool -> Store.StoredMeeting -> API.Meeting
mkApiMeeting domain link hasPw sm =
  API.Meeting
    { API.id = Qualified sm.id domain,
      API.title = sm.title,
      API.creator = Qualified sm.creator domain,
      API.startTime = sm.startTime,
      API.endTime = sm.endTime,
      API.tzid = sm.tzid,
      API.mtype = sm.meetingType,
      API.externallyManagedBy = sm.externallyManagedBy,
      API.recurrence = sm.recurrence,
      API.conversationId = Qualified sm.conversationId domain,
      API.invitedEmails = sm.invitedEmails,
      API.createdAt = sm.createdAt,
      API.updatedAt = sm.updatedAt,
      API.link = link,
      API.hasPassword = hasPw
    }

-- | Prepare the host identity/locale and the rendered 'API.Meeting' for
-- meeting emails, along with the deduplicated recipients: the invited
-- addresses, then the registered conversation members (regular users with a
-- verified email); the creator is never one. Fully best-effort: 'Nothing'
-- when meeting emails are unconfigured (see 'MeetingSystemConfig.emailsEnabled'),
-- the meeting is immediate, there are no recipients, meeting emails are
-- unlicensed, the host-profile lookup fails, or the join-link lookup fails
-- (logged and swallowed) — email preparation must never change the outcome of
-- the meeting operation that triggered it.
prepareMeetingEmails ::
  ( Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r
  ) =>
  -- | Whether @settings.meetings.emailsEnabled@ is set.
  Bool ->
  -- | Owning team of the meeting's conversation ('Nothing' for personal users).
  Maybe TeamId ->
  Domain ->
  Store.StoredMeeting ->
  -- | Invited addresses (external recipients).
  [EmailAddress] ->
  -- | Users of the meeting conversation ('conversationMemberIds') or the users
  -- just added to it; the creator is never a recipient.
  [UserId] ->
  -- | Host/locale/rendered meeting plus the deduplicated recipient list
  -- (invited addresses first, then member addresses).
  Sem r (Maybe ((Text, EmailAddress, Locale, API.Meeting), [EmailAddress]))
prepareMeetingEmails emailsEnabled ownerTeamId domain sm invited memberIds
  | not emailsEnabled = pure Nothing
  -- RFC 2026-10-15 (Google Calendar-managed meetings), Goal: externally-managed
  -- meetings are not sending emails through Wire.
  | isJust sm.externallyManagedBy = pure Nothing
  -- Immediate meetings send nothing (JIRA decision on WPB-25932/27178/27179).
  | sm.meetingType /= API.Scheduled = pure Nothing
  -- No recipients: skip the license check, brig RPCs and code-store lookup.
  | null invited && null candidates = pure Nothing
  -- License gate: unlicensed deployments send no meeting emails even when
  -- settings.meetings.emailsEnabled is set (WPB-25932).
  | otherwise =
      teamEmailsSendingEnabled ownerTeamId >>= \case
        False -> pure Nothing
        True -> do
          memberAddrs <- fromMaybe [] <$> memberEmailAddresses sm candidates
          let recipients = nubEmails (invited <> memberAddrs)
          if null recipients
            then pure Nothing
            else do
              mHost <- meetingHostProfileBestEffort sm
              case mHost of
                Nothing -> pure Nothing
                Just (hostName, hostEmail, loc) -> do
                  res <- runError @MeetingError (storedMeetingToMeeting domain sm)
                  case res of
                    Left err -> do
                      TinyLog.warn $
                        Log.msg ("meeting email skipped: link lookup failed" :: ByteString)
                          . Log.field "meetingId" (toByteString' sm.id)
                          . Log.field "error" (show err)
                      pure Nothing
                    Right apiMeeting -> pure (Just ((hostName, hostEmail, loc, apiMeeting), recipients))
  where
    candidates = filter (/= sm.creator) memberIds

-- | Which meeting email to dispatch.
data MeetingEmailDispatch
  = DispatchInvitation
  | -- | Update email: the summary lines for the other changes (time zone,
    -- recurrence, join link) and, when the title or the times changed, the
    -- meeting as it was before.
    DispatchUpdate !Text !(Maybe API.PreviousMeeting)
  | DispatchCancel

dispatchPayload :: MeetingEmailDispatch -> (MeetingEmailKind, Maybe Text, Maybe API.PreviousMeeting)
dispatchPayload = \case
  DispatchInvitation -> (MeetingEmailInvitation, Nothing, Nothing)
  DispatchUpdate summary previous -> (MeetingEmailUpdate, Just summary, previous)
  DispatchCancel -> (MeetingEmailCancel, Nothing, Nothing)

-- | Dispatch the meeting emails as ONE batch RPC to brig, synchronously.
sendMeetingEmailsPayload ::
  (Member BrigAPIAccess r) =>
  -- | (hostName, hostEmail, locale, apiMeeting) as produced by 'prepareMeetingEmails'.
  (Text, EmailAddress, Locale, API.Meeting) ->
  -- | Recipients, deduplicated by 'prepareMeetingEmails'.
  [EmailAddress] ->
  -- | Who added the recipients (@inviter_name@ in the invitation template):
  -- 'Nothing' means the creator (brig falls back to the host name).
  Maybe Text ->
  MeetingEmailDispatch ->
  Sem r ()
sendMeetingEmailsPayload (hostName, hostEmail, loc, mtg) recipients mInviter dispatch =
  let (kind, changeSummary, previousMeeting) = dispatchPayload dispatch
   in BrigAPIAccess.sendMeetingEmails
        SendMeetingEmails
          { kind = kind,
            changeSummary = changeSummary,
            previousMeeting = previousMeeting,
            meeting = mtg,
            hostName = hostName,
            hostEmail = hostEmail,
            inviterName = mInviter,
            locale = Just loc,
            recipients = recipients
          }

-- | Body of a detached meeting-email child. Typed RPC errors ('RpcException',
-- 'ParseException') and transport IO exceptions (brig entirely down, thrown
-- as IO exceptions by "Wire.Rpc") are warn-logged and nothing escapes
-- unhandled — email dispatch never changes the outcome of the meeting
-- operation that triggered it. Cancellation (request timeout, shutdown) is
-- rethrown like in 'brigLookupBestEffort'.
meetingEmailChild ::
  ( Member TinyLog r,
    Member (Final IO) r
  ) =>
  MeetingId ->
  MeetingEmailKind ->
  Sem (Error RpcException : Error ParseException : Error SomeException : r) () ->
  Sem r ()
meetingEmailChild mid kind action = do
  outcome <-
    errorToIOFinal @SomeException
      (fromExceptionSem @SomeException (runError @ParseException (runError @RpcException action)))
  case outcome of
    Right (Right (Right ())) -> pure ()
    Left e
      | Just (SomeAsyncException _) <- fromException e -> embedFinal (throwIO e)
      | otherwise -> warnFailed (show e)
    _ -> warnFailed (either show (either show (either show show)) outcome)
  where
    warnFailed err =
      TinyLog.warn $
        Log.msg ("meeting email dispatch failed" :: ByteString)
          . Log.field "meetingId" (toByteString' mid)
          . Log.field "kind" (show kind)
          . Log.field "error" err

-- | Dispatch the meeting emails as ONE batch RPC to brig (fire-and-forget):
-- brig renders and transports in a detached 'Async' child, see
-- 'meetingEmailChild'.
dispatchMeetingEmails ::
  ( Member BrigAPIAccess r,
    Member Async r,
    Member TinyLog r,
    Member (Final IO) r
  ) =>
  (Text, EmailAddress, Locale, API.Meeting) ->
  [EmailAddress] ->
  -- | Who added the recipients; 'Nothing' means the creator.
  Maybe Text ->
  MeetingEmailDispatch ->
  Sem r ()
dispatchMeetingEmails (hostName, hostEmail, loc, mtg) recipients mInviter dispatch =
  let (kind, _, _) = dispatchPayload dispatch
   in void . P.async $
        meetingEmailChild (qUnqualified mtg.id) kind $
          sendMeetingEmailsPayload (hostName, hostEmail, loc, mtg) recipients mInviter dispatch

-- | 'prepareMeetingEmails' followed immediately by 'dispatchMeetingEmails':
-- the common pairing for lifecycle paths that send emails right away.
-- Delete splits the two steps (render early, dispatch after the deletion
-- has succeeded) and uses the two functions directly.
sendMeetingEmailsFor ::
  ( Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r
  ) =>
  -- | Whether @settings.meetings.emailsEnabled@ is set.
  Bool ->
  -- | Owning team of the meeting's conversation ('Nothing' for personal users).
  Maybe TeamId ->
  Domain ->
  Store.StoredMeeting ->
  -- | Invited addresses (external recipients).
  [EmailAddress] ->
  -- | Users of the meeting conversation; the creator is never a recipient.
  [UserId] ->
  -- | Caller-provided locale override.
  Maybe Locale ->
  -- | Which email to send (invitation / update with summary / cancellation).
  MeetingEmailDispatch ->
  Sem r ()
sendMeetingEmailsFor emailsEnabled ownerTeamId domain sm invited memberIds callerLocale dispatch =
  prepareMeetingEmails emailsEnabled ownerTeamId domain sm invited memberIds
    >>= mapM_ \((hn, he, creatorLoc, mtg), recipients) ->
      dispatchMeetingEmails (hn, he, fromMaybe creatorLoc callerLocale, mtg) recipients Nothing dispatch

-- | Notify only addresses whose effective participation changed.
sendInviteListChanges ::
  ( Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r
  ) =>
  -- | Whether @settings.meetings.emailsEnabled@ is set.
  Bool ->
  -- | Owning team of the meeting's conversation ('Nothing' for personal users).
  Maybe TeamId ->
  Domain ->
  Store.StoredMeeting ->
  -- | Explicitly invited addresses after the edit.
  [EmailAddress] ->
  [UserId] ->
  Maybe Locale ->
  Sem r ()
sendInviteListChanges emailsEnabled ownerTeamId domain sm after memberIds locale =
  when (emailsEnabled && beforeKeys /= afterKeys) $ do
    members <- memberEmailAddresses sm memberIds
    for_ members $ \memberAddrs -> do
      let memberKeys = keys memberAddrs
          changed addresses excluded = List.nubOrdOn key [a | a <- addresses, Set.notMember (key a) excluded]
          added = changed after (Set.union beforeKeys memberKeys)
          removed = changed sm.invitedEmails (Set.union afterKeys memberKeys)
      unless (null added) $ sendMeetingEmailsFor emailsEnabled ownerTeamId domain sm added [] locale DispatchInvitation
      unless (null removed) $ sendMeetingEmailsFor emailsEnabled ownerTeamId domain sm removed [] Nothing DispatchCancel
  where
    key = emailKeyUniq . mkEmailKey
    keys = Set.fromList . map key
    beforeKeys = keys sm.invitedEmails
    afterKeys = keys after

-- | Run a per-meeting email action for each alive meeting of a
-- conversation. Everything, the team-feature gate and the meeting lookup
-- included, runs in a detached 'Async' child: this is on the MLS commit
-- path, and nothing email related may add to the latency the committer's
-- client waits on.
--
-- Callers gate on meeting emails being enabled; this is additionally gated
-- on the owning team's meetings feature.
forAliveMeetingsAsync ::
  ( Member Store.MeetingsStore r,
    Member (Final IO) r,
    Member Async r,
    Member TinyLog r,
    Member FeaturesConfigSubsystem r,
    Member Now r
  ) =>
  MeetingEmailKind ->
  -- | Conversation whose alive meetings each run the action.
  Qualified ConvId ->
  -- | Owning team of the conversation.
  Maybe TeamId ->
  (Store.StoredMeeting -> Sem (Error RpcException : Error ParseException : Error SomeException : r) ()) ->
  Sem r ()
forAliveMeetingsAsync kind qConvId mTeamId perMeeting =
  void . P.async . meetingEmailChild (Id (toUUID (qUnqualified qConvId))) kind $ do
    meetingsEnabled <- teamMeetingsEnabled mTeamId
    when meetingsEnabled $ do
      now <- Now.get
      traverse_ perMeeting =<< Store.listMeetingsByConversation (qUnqualified qConvId) now

-- | Invitation email to the registered users among the users a member just
-- added to the meeting conversation, attributed to that member (the creator
-- when the adder is the creator or brig does not know them). The adder is
-- only looked up once the gates of 'prepareMeetingEmails' have passed. See
-- 'forAliveMeetingsAsync'.
sendMeetingMembersAddedEmailAsync ::
  ( Member Store.MeetingsStore r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r,
    Member Now r
  ) =>
  -- | Domain of the conversation (and of its meetings).
  Domain ->
  Qualified ConvId ->
  Maybe TeamId ->
  -- | Users added to the conversation.
  [UserId] ->
  -- | The member who committed the add.
  UserId ->
  Sem r ()
sendMeetingMembersAddedEmailAsync domain qConvId mTeamId addedUsers adder =
  forAliveMeetingsAsync MeetingEmailInvitation qConvId mTeamId $ \meeting ->
    -- Meeting emails are enabled: the caller gated on it.
    prepareMeetingEmails True mTeamId domain meeting [] addedUsers
      >>= mapM_ \(ctx, recipients) -> do
        -- The creator's name is already the fallback, so no lookup is
        -- needed when the creator added the users.
        mInviter <-
          if adder == meeting.creator then pure Nothing else userDisplayNameBestEffort meeting adder
        sendMeetingEmailsPayload ctx recipients mInviter DispatchInvitation

-- | Cancellation email to the registered users a member just removed from
-- the meeting conversation. Not sent to the member who committed the
-- removal, to the creator (still the host), nor to an address still on the
-- meeting's invited list (that invitation stands). A user whose self-removal is committed by
-- another member is not the committer, so they do get the cancellation.
-- See 'forAliveMeetingsAsync'.
sendMeetingMembersRemovedEmailAsync ::
  ( Member Store.MeetingsStore r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r,
    Member Now r
  ) =>
  -- | Domain of the conversation (and of its meetings).
  Domain ->
  Qualified ConvId ->
  Maybe TeamId ->
  -- | Users removed from the conversation.
  [UserId] ->
  -- | The member who committed the removal.
  UserId ->
  Sem r ()
sendMeetingMembersRemovedEmailAsync domain qConvId mTeamId removedUsers remover =
  forAliveMeetingsAsync MeetingEmailCancel qConvId mTeamId $ \meeting -> do
    -- A failed member lookup skips the emails.
    mAddrs <- memberEmailAddresses meeting (filter (\u -> u /= remover && u /= meeting.creator) removedUsers)
    for_ mAddrs $ \addrs ->
      -- Meeting emails are enabled: the caller gated on it. The removed
      -- users' addresses are passed as explicit recipients (not as member
      -- ids) so that the still-invited ones can be dropped first.
      prepareMeetingEmails True mTeamId domain meeting (addrs `emailsMinus` meeting.invitedEmails) []
        >>= mapM_ \(ctx, recipients) -> sendMeetingEmailsPayload ctx recipients Nothing DispatchCancel

-- | Convert a 'Store.StoredMeeting' to an 'API.Meeting'; performs exactly
-- one code-store lookup. Fails with 'LinkUnavailable' when the meeting has
-- no live join code or the domain has no configured join-link URI: the
-- @link@ field is mandatory on the V19 shape.
storedMeetingToMeeting ::
  ( Member (Error MeetingError) r,
    Member CodeStore r
  ) =>
  Domain ->
  Store.StoredMeeting ->
  Sem r API.Meeting
storedMeetingToMeeting domain sm = do
  mCode <- CodeStore.getMeetingCode sm.id
  mBase <- codeURIBase domain
  case (mCode, mBase) of
    (Just (code, mPw), Just base) ->
      pure (mkApiMeeting domain (API.mkMeetingLink base domain code.codeKey code.codeValue) (isJust mPw) sm)
    _ -> throw LinkUnavailable
