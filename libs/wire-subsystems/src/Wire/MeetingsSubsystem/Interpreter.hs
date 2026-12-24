-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.MeetingsSubsystem.Interpreter
  ( MeetingSystemConfig (..),
    interpretMeetingsSubsystem,
    cleanupOldMeetingsImpl,
    meetingCodeTimeout,
    startTimeTolerance,
  )
where

import Control.Monad.Trans.Maybe (MaybeT (MaybeT, runMaybeT), hoistMaybe)
import Data.ByteArray (constEq)
import Data.ByteString.Conversion (toByteString')
import Data.Code (Key, Timeout (..), Value)
import Data.Default (def)
import Data.Domain (Domain)
import Data.Id
import Data.List.Extra qualified as List
import Data.Map qualified as Map
import Data.Misc (IpAddr, PlainTextPassword8)
import Data.Qualified (Local, Qualified (..), inputQualifyLocal, qualifyAs, tDomain, tUnqualified)
import Data.Range (Range, unsafeRange)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime)
import Imports
import Polysemy
import Polysemy.Async (Async)
import Polysemy.Error
import Polysemy.Input (Input, input)
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as TinyLog
import System.Logger qualified as Log
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Role (roleNameWireAdmin)
import Wire.API.Error.Galley (InvalidTimesReason (..), MeetingError (..))
import Wire.API.Event.Meeting qualified as MeetingEvent
import Wire.API.Locale (Locale)
import Wire.API.Meeting qualified as API
import Wire.API.Password (Password)
import Wire.API.Routes.MultiTablePaging qualified as MultiTablePaging
import Wire.API.Team.Feature (FeatureStatus (..), LockableFeature (..), MeetingsPremiumConfig, calendarsIntegration, invitationLinks)
import Wire.API.User (BaseProtocolTag (BaseProtocolMLSTag), EmailAddress)
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.CodeStore (CodeStore)
import Wire.CodeStore qualified as CodeStore
import Wire.CodeStore.Code (Code (..), CodeReferent (..))
import Wire.ConversationSubsystem (ConversationSubsystem)
import Wire.ConversationSubsystem qualified as ConversationSubsystem
import Wire.FeaturesConfigSubsystem (FeaturesConfigSubsystem, getFeatureForTeam)
import Wire.HashPassword (HashPassword, hashPassword8, verifyPassword)
import Wire.MeetingNotifier (MeetingNotifier, notifyMeetingEvent)
import Wire.MeetingsStore qualified as Store
import Wire.MeetingsSubsystem
import Wire.MeetingsSubsystem.Email (MeetingEmailDispatch (..))
import Wire.MeetingsSubsystem.Email qualified as Email
import Wire.RateLimit (RateLimit, RateLimitKey (RateLimitIp, RateLimitUser))
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.Sem.Random qualified as Random
import Wire.StoredConversation
import Wire.TeamSubsystem (TeamSubsystem)
import Wire.TeamSubsystem qualified as TeamSubsystem

-- | Tolerance applied when validating that a meeting's start time is not in
-- the past. The check always uses the server's clock ('Now.get') as the
-- reference; the client's clock is never trusted. The tolerance only absorbs
-- minor clock skew between client and server and the network/processing delay
-- between the client sending the request and the server observing it (matches
-- the 60s precedent used by SAML2).
startTimeTolerance :: NominalDiffTime
startTimeTolerance = 60

-- | Whether a meeting is still alive at the given cutoff. A meeting is alive
-- when its 'Store.effectiveEndTime' is at or after the cutoff, or 'Nothing'
-- (open-ended recurrence, which never expires).
isAlive :: UTCTime -> Store.StoredMeeting -> Bool
isAlive cutoff = maybe True (>= cutoff) . Store.effectiveEndTime

-- | Write-path gate on the caller's team. Reads and link joins are instead
-- gated on the meeting's owning team (see 'ownerMeetingsEnabled'), so the
-- caller's own team status does not matter there.
checkMeetingsEnabled ::
  ( Member FeaturesConfigSubsystem r,
    Member (Error MeetingError) r
  ) =>
  Maybe TeamId ->
  Sem r ()
checkMeetingsEnabled maybeTeamId =
  unlessM (Email.teamMeetingsEnabled maybeTeamId) $
    throw MeetingsFeatureDisabled

-- | Whether the meeting's owning team (the team of its conversation) has the
-- @meetings@ feature enabled. Get and link code-check/join hide meetings of a
-- team with the feature disabled from everyone; listing applies the same rule
-- via 'keepOwnerEnabled'. A meeting without a team (e.g. created before its
-- creator joined a team) is not gated. Fails closed when the conversation is
-- missing (e.g. deleted by a team admin): such a meeting can be neither
-- joined nor rendered with its conversation, and listing omits it too.
--
-- This only gates the meetings API: existing members keep access to the
-- underlying conversation.
ownerMeetingsEnabled ::
  ( Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r
  ) =>
  Store.StoredMeeting ->
  Sem r Bool
ownerMeetingsEnabled meeting =
  ConversationSubsystem.internalGetConversation meeting.conversationId >>= \case
    -- Same fail-closed rule as 'keepOwnerEnabled' for a missing conversation.
    Nothing -> pure False
    Just conv -> not . null <$> keepOwnerEnabled [conv] [meeting]

-- | Whether the given @meetingsPremium@ capability is enabled for a team.
-- Personal users and teamless meetings ('Nothing') are always denied.
teamMeetingsPremiumEnabled ::
  (Member FeaturesConfigSubsystem r) =>
  (MeetingsPremiumConfig -> Bool) ->
  Maybe TeamId ->
  Sem r Bool
teamMeetingsPremiumEnabled cap = \case
  Nothing -> pure False
  Just teamId -> do
    feat <- getFeatureForTeam @_ @MeetingsPremiumConfig teamId
    pure (feat.status == FeatureStatusEnabled && cap feat.config)

-- | Keep the meetings whose owning team has the @meetings@ feature enabled,
-- given their (already fetched) conversations. A meeting without a team is
-- kept. A meeting whose conversation is not among @convs@ (missing) is
-- dropped, failing closed like 'ownerMeetingsEnabled'. The feature is looked
-- up once per distinct team.
keepOwnerEnabled ::
  (Member FeaturesConfigSubsystem r) =>
  [StoredConversation] ->
  [Store.StoredMeeting] ->
  Sem r [Store.StoredMeeting]
keepOwnerEnabled convs meetings = do
  let convTeams = Map.fromList [(c.id_, c.metadata.cnvmTeam) | c <- convs]
      convTeamOf m = Map.lookup m.conversationId convTeams
  enabledTeams <-
    fmap Map.fromList . for (List.nubOrd (mapMaybe (join . convTeamOf) meetings)) $ \tid ->
      (tid,) <$> Email.teamMeetingsEnabled (Just tid)
  let isVisible m = case convTeamOf m of
        Nothing -> False
        Just Nothing -> True
        Just (Just tid) -> Map.lookup tid enabledTeams == Just True
  pure $ filter isVisible meetings

-- | Meeting join codes never expire while the meeting lives, and
-- open-ended recurrences never expire at all, so use the largest TTL
-- expressible in the code store's int32-seconds schema (~68 years)
-- instead of a renewal mechanism. Known trade-off: if the meeting-row
-- insert fails after the code was created, the orphaned code row is
-- unreachable forever (its key derives from the unpersisted id) and
-- will live out this TTL. The one-off join-code backfill migration
-- (postgres-migrations/20261019090000-meeting-join-code-backfill.sql) also
-- relies on this TTL: an expired row would be conflated with a live one and
-- never repaired.
meetingCodeTimeout :: Timeout
meetingCodeTimeout = Timeout (fromIntegral (maxBound @Int32))

-- | System-wide meeting configuration: the legacy time zone used for V16
-- meetings, how long meetings stay alive after their effective end time, and
-- how far into the past an update may move a meeting's times. Invariant
-- (checked by callers at startup where configurable): @pastEditPeriod <=
-- validityPeriod@, so an edited meeting stays within the validity window.
data MeetingSystemConfig = MeetingSystemConfig
  { legacyTimeZone :: !API.TimeZone,
    validityPeriod :: !NominalDiffTime,
    pastEditPeriod :: !NominalDiffTime,
    -- | Whether @settings.meetings.emailsEnabled@ is set (galley).
    -- False disables all meeting-email preparation: no brig profile RPC,
    -- no code-store lookup, no email sends.
    emailsEnabled :: !Bool,
    -- | OAuth clients acting as the calendar integration
    -- (@settings.meetings.calendarOAuthClients@, galley).
    calendarOAuthClients :: !(Set OAuthClientId)
  }

interpretMeetingsSubsystem ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member Now r,
    Member TinyLog r,
    Member (Error MeetingError) r,
    Member (Input (Local ())) r,
    Member CodeStore r,
    Member Random.Random r,
    Member HashPassword r,
    Member RateLimit r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  -- | System-wide meeting configuration.
  MeetingSystemConfig ->
  InterpreterFor MeetingsSubsystem r
interpretMeetingsSubsystem cfg = interpret $ \case
  CreateMeeting zUser connId mOAuthClient newMeeting ->
    createMeetingImpl zUser connId (calendarCaller cfg mOAuthClient) newMeeting cfg.emailsEnabled
  UpdateMeeting zUser connId mOAuthClient meetingId update ->
    updateMeetingImpl zUser connId (calendarCaller cfg mOAuthClient) meetingId update cfg.validityPeriod cfg.pastEditPeriod cfg.emailsEnabled
  DeleteMeeting zUser connId mOAuthClient meetingId ->
    deleteMeetingImpl zUser connId (calendarCaller cfg mOAuthClient) meetingId cfg.validityPeriod cfg.emailsEnabled
  RefreshMeetingLink zUser connId mOAuthClient meetingId req ->
    refreshMeetingLinkImpl zUser connId (calendarCaller cfg mOAuthClient) meetingId req cfg.validityPeriod cfg.emailsEnabled
  GetMeeting zUser meetingId ->
    getMeetingImpl zUser meetingId cfg.validityPeriod
  CodeCheckMeetingLink origIp domain key presentedValue mPassword ->
    codeCheckMeetingLinkImpl origIp domain key presentedValue mPassword cfg.validityPeriod
  JoinMeeting zUser connId domain key presentedValue mPassword ->
    joinMeetingImpl zUser connId domain key presentedValue mPassword cfg.validityPeriod
  ListMeetings zUser ->
    listMeetingsImpl zUser cfg.validityPeriod
  CreateMeetingV16 zUser connId newMeeting ->
    API.toLegacyWithConv <$> createMeetingImpl zUser (Just connId) NotCalendarIntegration (API.fromLegacyNewMeeting cfg.legacyTimeZone newMeeting) cfg.emailsEnabled
  UpdateMeetingV16 zUser connId meetingId update ->
    updateMeetingV16Impl zUser connId meetingId update cfg.validityPeriod cfg.pastEditPeriod cfg.emailsEnabled
  GetMeetingV16 zUser meetingId ->
    fmap API.toLegacy <$> getMeetingImpl zUser meetingId cfg.validityPeriod
  ListMeetingsV16 zUser ->
    map API.toLegacy <$> listMeetingsImpl zUser cfg.validityPeriod
  CreateMeetingV18 zUser connId nm ->
    API.toLegacyWithConvV18 <$> createMeetingImpl zUser (Just connId) NotCalendarIntegration (API.fromLegacyNewMeetingV18 nm) cfg.emailsEnabled
  UpdateMeetingV18 zUser connId meetingId update ->
    updateMeetingV18Impl zUser connId meetingId update cfg.validityPeriod cfg.pastEditPeriod cfg.emailsEnabled
  GetMeetingV18 zUser meetingId ->
    fmap API.toLegacyV18 <$> getMeetingImpl zUser meetingId cfg.validityPeriod
  ListMeetingsV18 zUser ->
    map API.toLegacyV18 <$> listMeetingsImpl zUser cfg.validityPeriod
  AddInvitedEmails zUser mConn mOAuthClient meetingId emails mLocale ->
    addInvitedEmailsImpl zUser mConn (calendarCaller cfg mOAuthClient) meetingId emails mLocale cfg.validityPeriod cfg.emailsEnabled
  RemoveInvitedEmails zUser mConn mOAuthClient meetingId emails ->
    removeInvitedEmailsImpl zUser mConn (calendarCaller cfg mOAuthClient) meetingId emails cfg.validityPeriod cfg.emailsEnabled
  ReplaceInvitedEmails zUser mConn mOAuthClient meetingId emails mLocale ->
    replaceInvitedEmailsImpl zUser mConn (calendarCaller cfg mOAuthClient) meetingId emails mLocale cfg.validityPeriod cfg.emailsEnabled
  CleanupOldMeetings cutoffTime batchSize ->
    cleanupOldMeetingsImpl cutoffTime batchSize

-- | Whether the caller is the calendar integration.
data CalendarCaller = IsCalendarIntegration | NotCalendarIntegration
  deriving stock (Eq, Show)

-- | The caller is the calendar integration iff it presents an OAuth access
-- token issued to one of the configured calendar OAuth clients. The client
-- id comes from the token's @client_id@ claim, which nginz verifies and
-- forwards as @Z-OAuth-Client@ (stripping any caller-supplied value), so an
-- OAuth app cannot claim another app's identity. Direct in-cluster callers
-- could set arbitrary headers (existing internal trust model).
calendarCaller :: MeetingSystemConfig -> CallerOAuthClient -> CalendarCaller
calendarCaller cfg = \case
  Just c | Set.member c cfg.calendarOAuthClients -> IsCalendarIntegration
  _ -> NotCalendarIntegration

-- | Externally-managed meetings are created and mutated only by the
-- calendar integration ('calendarCaller'); the calendar integration in turn
-- only touches externally-managed meetings.
ensureCalendarMutation ::
  (Member (Error MeetingError) r) =>
  -- | The caller's connection ('Nothing' for OAuth bearer callers).
  Maybe ConnId ->
  CalendarCaller ->
  -- | The meeting's lifecycle owner ('Nothing' = wire-managed).
  Maybe API.ExternalManager ->
  Sem r ()
ensureCalendarMutation mConn caller mExt = case mExt of
  Nothing ->
    when (caller == IsCalendarIntegration) $
      throw InvalidCalendarFields
  Just _ -> ensureCalendarCaller mConn caller

-- | An externally-managed meeting may only be touched by the calendar
-- integration: Wire clients (with a connection) get 'ManagedByCalendar',
-- any other caller 'InvalidCalendarFields'.
ensureCalendarCaller ::
  (Member (Error MeetingError) r) =>
  -- | The caller's connection ('Nothing' for OAuth bearer callers).
  Maybe ConnId ->
  CalendarCaller ->
  Sem r ()
ensureCalendarCaller mConn caller = do
  when (isJust mConn) $ throw ManagedByCalendar
  unless (caller == IsCalendarIntegration) $ throw InvalidCalendarFields

-- | Creation-time validation of the externally_managed_by / caller /
-- calendar-field pairing plus the calendar-integration feature gate.
-- Externally-managed creates need the calendar integration as caller
-- ('calendarCaller'), both calendar fields and @meetingsPremium@ with
-- @calendars_integration@ enabled for the creator's team; wire-managed creates must not carry
-- any of them. @externally_managed_by@ is free text: any non-null value means
-- externally-managed (RFC 2026-10-15 types it text; @google_calendar@ /
-- @outlook@ are client conventions), so it is deliberately NOT
-- value-validated.
validateCalendarCreation ::
  ( Member FeaturesConfigSubsystem r,
    Member (Error MeetingError) r
  ) =>
  -- | The creator's team ('Nothing' for personal users).
  Maybe TeamId ->
  -- | The caller's connection ('Nothing' for OAuth bearer callers).
  Maybe ConnId ->
  CalendarCaller ->
  API.NewMeeting ->
  Sem r ()
validateCalendarCreation maybeTeamId mConn caller nm = case nm.externallyManagedBy of
  Nothing ->
    when (caller == IsCalendarIntegration || isJust nm.externallyCalendarEventId || isJust nm.externallyCalendarId) $
      throw InvalidCalendarFields
  Just _ -> do
    ensureCalendarCaller mConn caller
    when (isNothing nm.externallyCalendarEventId || isNothing nm.externallyCalendarId) $
      throw InvalidCalendarFields
    enabled <- teamMeetingsPremiumEnabled calendarsIntegration maybeTeamId
    unless enabled $ throw MeetingNotLicensed

createMeetingImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member Now r,
    Member (Error MeetingError) r,
    Member CodeStore r,
    Member Random.Random r,
    Member HashPassword r,
    Member RateLimit r,
    Member TinyLog r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  API.NewMeeting ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r API.MeetingWithConversation
createMeetingImpl zUser mConn caller newMeeting emailsEnabled = do
  -- Look up user's team once and reuse for both checks
  conversationTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled conversationTeamId
  validateCalendarCreation conversationTeamId mConn caller newMeeting
  -- Validate that the meeting ends after it starts (end_time is the source of
  -- truth; positivity was previously checked on the derived duration).
  when (newMeeting.endTime <= newMeeting.startTime) $
    throw (InvalidTimes EndBeforeStart)
  -- Validate that startTime is not in the past (within tolerance)
  now <- Now.get
  when (newMeeting.startTime < addUTCTime (negate startTimeTolerance) now) $
    throw (InvalidTimes StartTimeTooFarInPast)
  mid <- Random.newId

  -- Determine trial status: personal users (no team) create trial meetings.
  -- The meetingsPremium feature flag does not affect trial status; team
  -- meetings are always non-trial (see WPB-26771).
  let trial = isNothing conversationTeamId

  -- Hash the create-time password before any side effects: rate limiting on
  -- hashing must not leave an orphan conversation behind (mirrors
  -- 'refreshMeetingLinkImpl').
  mHashedPw <- for newMeeting.password $ hashPassword8 (RateLimitUser (tUnqualified zUser))

  -- Create conversation with the meeting creator as the only member (admin role)
  let newConv =
        NewConv
          { newConvUsers = [],
            newConvQualifiedUsers = [],
            newConvName = Just newMeeting.title,
            -- InviteAccess is required so MLS commits can add participants via
            -- performConversationJoin (ensureAccess conv InviteAccess).
            -- CodeAccess allows joining the meeting conversation by code.
            newConvAccess = Set.fromList [InviteAccess, CodeAccess],
            newConvAccessRoles = Just (Set.insert GuestAccessRole defRole),
            newConvTeam = ConvTeamInfo <$> conversationTeamId,
            newConvMessageTimer = Nothing,
            newConvReceiptMode = Nothing,
            newConvUsersRole = roleNameWireAdmin,
            newConvProtocol = BaseProtocolMLSTag,
            newConvGroupConvType = MeetingConversation,
            -- Meeting conversations never get Cells (Wire Drive), see WPB-30640.
            newConvCells = False,
            newConvChannelAddPermission = Nothing,
            newConvSkipCreator = False,
            newConvParent = Nothing,
            newConvHistory = def
          }

  -- Create the join code BEFORE the conversation and meeting rows: the
  -- meetings_join_code_fkey foreign key (WPB-29362) rejects a meeting row
  -- without its code row, and a failed code creation leaves nothing behind.
  -- A failure in the steps below can strand an unreferenced code row;
  -- acceptable — it is never served, since no meeting row references it.
  --
  -- The URI base is checked first: deployments without a configured
  -- join-link URI fail with 'LinkUnavailable' before any side effect.
  -- Code-store modes that cannot hold meeting codes (Cassandra-only) fail the
  -- request the same way instead of producing a meeting without a link.
  base <- Email.codeURIBase (tDomain zUser)
  when (isNothing base) $ throw LinkUnavailable
  mJoinCode <- CodeStore.createMeetingCode mid meetingCodeTimeout mHashedPw
  unless (isJust mJoinCode) $ throw LinkUnavailable

  -- Create and store the conversation via ConversationSubsystem
  storedConv <- ConversationSubsystem.internalCreateGroupConversation zUser Nothing newConv

  -- Store meeting (trial status provided by caller)
  storedMeeting <-
    Store.createMeeting
      mid
      newMeeting.title
      (tUnqualified zUser)
      newMeeting.startTime
      newMeeting.endTime
      newMeeting.tzid
      newMeeting.mtype
      newMeeting.recurrence
      storedConv.id_
      newMeeting.invitedEmails
      trial
      newMeeting.externallyManagedBy
      newMeeting.externallyCalendarEventId
      newMeeting.externallyCalendarId

  let qMeetingId = Qualified storedMeeting.id (tDomain zUser)
  notifyMeetingEvent zUser mConn storedConv.localMembers (Qualified storedConv.id_ (tDomain zUser)) conversationTeamId MeetingEvent.Create qMeetingId

  Email.sendMeetingEmailsFor emailsEnabled conversationTeamId (tDomain zUser) storedMeeting storedMeeting.invitedEmails (Email.conversationMemberIds storedConv) Nothing DispatchInvitation

  storedMeetingToMeetingWithConversation (tDomain zUser) zUser storedConv storedMeeting

updateMeetingImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member TinyLog r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  Qualified MeetingId ->
  API.UpdateMeeting ->
  NominalDiffTime ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r (Maybe API.MeetingWithConversation)
updateMeetingImpl zUser mConn caller meetingId update validityPeriod pastEditPeriod emailsEnabled = do
  maybeTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled maybeTeamId
  when (update == API.UpdateMeeting Nothing Nothing Nothing Nothing Nothing) $
    throw EmptyUpdate

  runMaybeT $ do
    meeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
    now <- lift Now.get
    let cutoff = addUTCTime (negate validityPeriod) now
    guard $ isAlive cutoff meeting
    guard $ qDomain meetingId == tDomain zUser
    guard $ meeting.creator == tUnqualified zUser
    -- Checks below the liveness/domain/creator guards keep the pre-existing
    -- uniform 404 for non-creators (no existence oracle). The conversation id
    -- never changes on update.
    conv <- getVisibleMeetingConversation meetingId meeting
    lift $ ensureCalendarMutation mConn caller meeting.externallyManagedBy
    -- Creation enforces endTime > startTime (createMeetingImpl); re-establish
    -- the invariant on the *effective* times after this update, since either
    -- bound may change independently.
    when (fromMaybe meeting.startTime update.startTime >= fromMaybe meeting.endTime update.endTime) $
      lift $
        throw (InvalidTimes EndBeforeStart)
    -- New time values may be moved into the past so that past/ongoing
    -- meetings can be corrected to what actually happened, but no further
    -- than `pastEditPeriod` (WPB-28080). Only provided values are checked;
    -- unchanged stored times are not re-validated.
    let pastEditCutoff = addUTCTime (negate pastEditPeriod) now
    for_ update.startTime $ \t -> when (t < pastEditCutoff) $ lift $ throw (InvalidTimes TimesBeyondPastEditWindow)
    for_ update.endTime $ \t -> when (t < pastEditCutoff) $ lift $ throw (InvalidTimes TimesBeyondPastEditWindow)

    -- Resolve the link capability (URI config + live code) before committing
    -- any side effect, so a 'LinkUnavailable' at render time cannot follow
    -- the row update and the notification.
    base <- lift $ Email.codeURIBase (tDomain zUser)
    mCode <- lift $ CodeStore.getMeetingCode (qUnqualified meetingId)
    when (isNothing base || isNothing mCode) $ lift $ throw LinkUnavailable
    -- The render step below re-reads the code: deliberate, it catches a
    -- concurrent rotation between this check and link rendering.

    updatedMeeting <-
      MaybeT $
        Store.updateMeeting
          (qUnqualified meetingId)
          update.title
          update.startTime
          update.endTime
          update.tzid
          update.recurrence
    lift $ notifyMeetingEvent zUser mConn conv.localMembers (Qualified conv.id_ (tDomain zUser)) maybeTeamId MeetingEvent.Update meetingId
    -- Title and time changes are shown as updated/previous values by brig;
    -- the summary lists the other changes. An update that repeats current
    -- values sends nothing.
    let timesChanged =
          meeting.startTime /= updatedMeeting.startTime || meeting.endTime /= updatedMeeting.endTime
        titleChanged = meeting.title /= updatedMeeting.title
        changes =
          ["Time zone changed" | meeting.tzid /= updatedMeeting.tzid]
            <> ["Recurrence changed" | meeting.recurrence /= updatedMeeting.recurrence]
        previous =
          API.PreviousMeeting
            { API.previousTitle = meeting.title,
              API.previousStartTime = meeting.startTime,
              API.previousEndTime = meeting.endTime,
              API.previousTzid = meeting.tzid
            }
    when (timesChanged || titleChanged || not (null changes)) $
      lift $
        Email.sendMeetingEmailsFor emailsEnabled conv.metadata.cnvmTeam (tDomain zUser) updatedMeeting updatedMeeting.invitedEmails (Email.conversationMemberIds conv) Nothing $
          Email.DispatchUpdate
            (T.intercalate "\n" changes)
            (if timesChanged || titleChanged then Just previous else Nothing)
    lift $ storedMeetingToMeetingWithConversation (tDomain zUser) zUser conv updatedMeeting

-- | V16 update path. The request is delegated to the shared update
-- implementation and the result is re-shaped to the legacy form.
updateMeetingV16Impl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member TinyLog r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  Local UserId ->
  ConnId ->
  Qualified MeetingId ->
  API.UpdateMeeting ->
  NominalDiffTime ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r (Maybe API.MeetingWithConversationV16)
updateMeetingV16Impl zUser connId meetingId update validityPeriod pastEditPeriod emailsEnabled =
  fmap API.toLegacyWithConv
    <$> updateMeetingImpl zUser (Just connId) NotCalendarIntegration meetingId update validityPeriod pastEditPeriod emailsEnabled

-- | V18 update path. The request is delegated to the shared update
-- implementation and the result is re-shaped to the legacy form.
updateMeetingV18Impl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member TinyLog r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  Local UserId ->
  ConnId ->
  Qualified MeetingId ->
  API.UpdateMeeting ->
  NominalDiffTime ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r (Maybe API.MeetingWithConversationV18)
updateMeetingV18Impl zUser connId meetingId update validityPeriod pastEditPeriod emailsEnabled =
  fmap API.toLegacyWithConvV18
    <$> updateMeetingImpl zUser (Just connId) NotCalendarIntegration meetingId update validityPeriod pastEditPeriod emailsEnabled

deleteMeetingImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member TinyLog r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  Qualified MeetingId ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r Bool
deleteMeetingImpl zUser mConn caller meetingId validityPeriod emailsEnabled = do
  maybeTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled maybeTeamId
  result <-
    runMaybeT $ do
      meeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
      now <- lift Now.get
      let cutoff = addUTCTime (negate validityPeriod) now
      guard $ isAlive cutoff meeting
      guard $ qDomain meetingId == tDomain zUser
      guard $ meeting.creator == tUnqualified zUser
      lift $ ensureCalendarMutation mConn caller meeting.externallyManagedBy
      let convId = meeting.conversationId
          lConvId = qualifyAs zUser convId
      conv <- MaybeT $ getMeetingConversationOrFail meetingId convId
      let isMeetingConv = conv.metadata.cnvmGroupConvType == Just MeetingConversation
      -- Preflight: run all fallible conversation-deletion checks before
      -- publishing meeting.delete, so members do not receive a deletion event
      -- when one of these checks fails (WPB-29046). Scoped to meeting
      -- conversations, matching the deletion below.
      when isMeetingConv $ do
        lift $ ConversationSubsystem.checkDeleteLocalConversation zUser lConvId
        -- Cancellation emails are external side effects that cannot be
        -- unsent: they are rendered here, while the join code is still live
        -- (the join_url must show the working link), but dispatched only
        -- after the conversation deletion has succeeded — a deletion that
        -- fails its final authorization check must not send cancellations.
        mCancelEmails <- lift $ Email.prepareMeetingEmails emailsEnabled conv.metadata.cnvmTeam (tDomain zUser) meeting meeting.invitedEmails (Email.conversationMemberIds conv)
        -- The meeting.delete event must reach clients before the conversation is
        -- deleted, which emits conversation.delete-meeting (WPB-29046). If
        -- authorization is revoked concurrently between the preflight above and
        -- the deletion below, members receive a deletion event for a meeting
        -- that survives; accepted residual race — server state stays consistent
        -- because deleteLocalConversation re-runs all checks.
        lift $ notifyMeetingEvent zUser mConn conv.localMembers (Qualified conv.id_ (tDomain zUser)) maybeTeamId MeetingEvent.Delete meetingId
        lift $
          void $
            ConversationSubsystem.deleteLocalConversation zUser mConn lConvId
        for_ mCancelEmails $ \(ctx, cancelRecipients) ->
          lift $ Email.dispatchMeetingEmails ctx cancelRecipients Nothing DispatchCancel
      -- Meeting row before code row: meetings_join_code_fkey (WPB-29362).
      lift $ Store.deleteMeeting (qUnqualified meetingId)
      lift $ CodeStore.deleteMeetingCode (qUnqualified meetingId)
  pure $ isJust result

-- | Refresh a meeting's join link (WPB-28216). Permissions and event
-- emission mirror 'updateMeetingImpl': the meetings feature must be enabled,
-- the caller must be the creator of a live local meeting, and a
-- @meeting.update@ event is emitted on success. Returns 'Nothing' (surfaced
-- as 404) when any guard fails. The old join code is replaced atomically
-- (single upsert in the code store), the meeting conversation's guest link
-- is revoked, and the optional password is hashed and stored on the code,
-- replacing any previously set password; when no password is given the link
-- is passwordless. If the code store cannot hold meeting codes, or no
-- join-link URI is configured, the request fails with 'LinkUnavailable'.
refreshMeetingLinkImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member MeetingNotifier r,
    Member TinyLog r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member HashPassword r,
    Member RateLimit r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  Qualified MeetingId ->
  API.RefreshMeetingLinkRequest ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r (Maybe API.MeetingWithConversation)
refreshMeetingLinkImpl zUser mConn caller meetingId req validityPeriod emailsEnabled = do
  maybeTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled maybeTeamId
  base <- Email.codeURIBase (tDomain zUser)
  -- Fail before rotating: replacing the code (and revoking the conversation
  -- guest code) without a configured URI would destroy the old link without
  -- producing a new one.
  when (isNothing base) $ throw LinkUnavailable
  runMaybeT $ do
    meeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
    now <- lift Now.get
    let cutoff = addUTCTime (negate validityPeriod) now
    guard $ isAlive cutoff meeting
    guard $ qDomain meetingId == tDomain zUser
    guard $ meeting.creator == tUnqualified zUser
    conv <- getVisibleMeetingConversation meetingId meeting
    lift $ ensureCalendarMutation mConn caller meeting.externallyManagedBy
    mHashedPw <- lift $ for req.password $ hashPassword8 (RateLimitUser (tUnqualified zUser))
    -- Rotation + guest-code revocation are one CodeStore op (see
    -- 'CodeStore.RotateMeetingCode' for why they must not be split). The fresh
    -- code value is the new link's rotating capability: URLs carrying the
    -- old value stop resolving.
    mCode <-
      lift $ CodeStore.rotateMeetingCode (qUnqualified meetingId) meeting.conversationId meetingCodeTimeout mHashedPw
    newLink <- case (mCode, base) of
      (Just code, Just b) -> pure (API.mkMeetingLink b (tDomain zUser) code.codeKey code.codeValue)
      _ -> lift $ throw LinkUnavailable
    -- The meeting.update event already notifies conversation members, so no
    -- separate conversation event is sent.
    lift $ notifyMeetingEvent zUser mConn conv.localMembers (Qualified conv.id_ (tDomain zUser)) maybeTeamId MeetingEvent.Update meetingId
    -- Invitees are told the join link changed; 'Email.storedMeetingToMeeting' inside
    -- 'Email.prepareMeetingEmails' reads the code store after the rotation above, so
    -- the rendered link is the fresh one.
    lift $
      Email.sendMeetingEmailsFor emailsEnabled conv.metadata.cnvmTeam (tDomain zUser) meeting meeting.invitedEmails (Email.conversationMemberIds conv) Nothing $
        Email.DispatchUpdate "Join link changed" Nothing
    pure $
      API.MeetingWithConversation
        { API.meeting = Email.mkApiMeeting (tDomain zUser) newLink (isJust mHashedPw) meeting,
          API.conversation = conversationView zUser (Just zUser) conv
        }

-- | Check the code's (hashed) password against the presented attempt.
-- 'Nothing' hashed password: unprotected code, any attempt (or none)
-- passes. 'Just' hashed: a matching attempt is required. Rate-limited by
-- the given key: per-user for the authenticated join, per-IP for the
-- unauthenticated code-check (mirroring @POST /conversations/code-check@).
verifyCodePassword ::
  ( Member HashPassword r,
    Member RateLimit r
  ) =>
  RateLimitKey ->
  (Maybe Password, Maybe PlainTextPassword8) ->
  Sem r Bool
verifyCodePassword rlKey = \case
  (Nothing, _) -> pure True
  (Just _, Nothing) -> pure False
  (Just hashed, Just pt) -> verifyPassword rlKey pt hashed

-- | Resolve a live meeting from a join link's code key and presented code
-- value; shared by the unauthenticated check ('codeCheckMeetingLinkImpl') and
-- the join ('joinMeetingImpl'). The caller owns the local-domain guard: a
-- @domain@ from the link path that differs from the local domain yields
-- 'Nothing' (surfaced as 404), as do unknown keys, stale code values,
-- expired meetings, keys addressing a conversation code, code-store modes
-- without meeting-code support, and meetings whose owning team has the
-- @meetings@ feature disabled. Returns the code's optional (hashed)
-- password, the stored meeting, and its owning conversation's team.
resolveLiveMeetingByKey ::
  ( Member Store.MeetingsStore r,
    Member CodeStore r,
    Member Now r,
    Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r
  ) =>
  -- | The local domain.
  Domain ->
  -- | The domain from the link path.
  Domain ->
  Key ->
  Value ->
  NominalDiffTime ->
  Sem r (Maybe (Maybe Password, Store.StoredMeeting, Maybe TeamId))
resolveLiveMeetingByKey localDomain domain key presentedValue validityPeriod
  | domain /= localDomain = pure Nothing
  | otherwise = runMaybeT $ do
      (code, mHashedPw) <- MaybeT $ CodeStore.getMeetingCodeByKey key
      mid <- hoistMaybe $ case code.codeReferent of
        CodeReferentMeeting mid -> Just mid
        _ -> Nothing
      cutoff <- lift $ addUTCTime (negate validityPeriod) <$> Now.get
      meeting <- MaybeT $ Store.getMeeting mid
      guard $ isAlive cutoff meeting
      -- The presented value is the rotating capability: a value from a
      -- link superseded by a refresh no longer matches and yields 404.
      guard $ toByteString' code.codeValue `constEq` toByteString' presentedValue
      conv <- MaybeT $ ConversationSubsystem.internalGetConversation meeting.conversationId
      guard =<< lift (Email.teamMeetingsEnabled conv.metadata.cnvmTeam)
      pure (mHashedPw, meeting, conv.metadata.cnvmTeam)

-- | Fetch a meeting the user created or whose conversation they are a member
-- of. Hidden when the meeting's owning team has meetings disabled, see
-- 'ownerMeetingsEnabled'.
getMeetingImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member Now r,
    Member CodeStore r,
    Member (Error MeetingError) r
  ) =>
  Local UserId ->
  Qualified MeetingId ->
  NominalDiffTime ->
  Sem r (Maybe API.Meeting)
getMeetingImpl zUser meetingId validityPeriod = runMaybeT $ do
  storedMeeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
  now <- lift Now.get
  let cutoff = addUTCTime (negate validityPeriod) now
  guard $ isAlive cutoff storedMeeting
  guard $ qDomain meetingId == tDomain zUser
  -- Check authorization: user must be creator OR member of the associated conversation
  unless (storedMeeting.creator == tUnqualified zUser) $
    void $
      MaybeT $
        ConversationSubsystem.internalGetLocalMember storedMeeting.conversationId (tUnqualified zUser)
  guard =<< lift (ownerMeetingsEnabled storedMeeting)
  lift $ Email.storedMeetingToMeeting (tDomain zUser) storedMeeting

-- | Unauthenticated check of a meeting join link (WPB-28989). Unlike
-- 'getMeetingImpl' no creator/membership check is made: anyone holding the
-- link may look the meeting up, exactly like resolving a conversation code.
-- Like it, meetings whose owning team has meetings disabled are not found. A
-- password-protected code requires the matching 'password' query param
-- ('CodeCheckInvalidPassword'); a passwordless code checks with or without a
-- password. Rate-limited per client IP since there is no authenticated user.
codeCheckMeetingLinkImpl ::
  ( Member Store.MeetingsStore r,
    Member CodeStore r,
    Member Now r,
    Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member HashPassword r,
    Member RateLimit r,
    Member (Input (Local ())) r,
    Member (Error MeetingError) r
  ) =>
  IpAddr ->
  Domain ->
  Key ->
  Value ->
  Maybe PlainTextPassword8 ->
  NominalDiffTime ->
  Sem r CodeCheckMeetingLinkResult
codeCheckMeetingLinkImpl origIp domain key presentedValue mPassword validityPeriod = do
  localDomain <- tDomain <$> input
  resolveLiveMeetingByKey localDomain domain key presentedValue validityPeriod >>= \case
    Nothing -> pure CodeCheckNotFound
    Just (mHashedPw, meeting, ownerTeamId) -> do
      enabled <- teamMeetingsPremiumEnabled invitationLinks ownerTeamId
      unless enabled $ throw MeetingNotLicensed
      ok <- verifyCodePassword (RateLimitIp origIp) (mHashedPw, mPassword)
      if ok
        then
          pure $
            CodeCheckOk
              API.MeetingCodeCheck
                { title = meeting.title,
                  startTime = meeting.startTime,
                  endTime = meeting.endTime,
                  tzid = meeting.tzid,
                  recurrence = meeting.recurrence
                }
        else pure CodeCheckInvalidPassword

-- | Join a meeting through its join link (WPB-28989), like
-- @POST /conversations/join@: resolve the link's code and join the meeting's
-- conversation via 'CodeAccess'. Re-joining by an existing member is an
-- idempotent no-op ('NoChanges' -> 'Unchanged'). When the code carries a
-- (hashed) password, the request must supply the matching plaintext password
-- or 'JoinMeetingInvalidPassword' is returned; a password supplied for an
-- unprotected link is ignored, mirroring the conversation join-by-code
-- semantics. No @checkMeetingsEnabled@ gate: the joiner's team feature state
-- is irrelevant, matching conversation join-by-code; but a meeting whose
-- owning team has meetings disabled is not found. Lookup failures are
-- returned as 'JoinMeetingNotFound' rather than thrown because a throw from
-- interpreter space is invisible to callers' local error handlers; only the
-- strict link-production failure ('LinkUnavailable') and the per-team
-- @meetingsPremium.invitation_links@ gate (which throws 'MeetingNotLicensed',
-- as declared on the route) are thrown.
joinMeetingImpl ::
  ( Member Store.MeetingsStore r,
    Member CodeStore r,
    Member Now r,
    Member HashPassword r,
    Member RateLimit r,
    Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r,
    Member (Error MeetingError) r
  ) =>
  Local UserId ->
  ConnId ->
  Domain ->
  Key ->
  Value ->
  Maybe PlainTextPassword8 ->
  NominalDiffTime ->
  Sem r JoinMeetingResult
joinMeetingImpl zUser connId domain key presentedValue mPassword validityPeriod = do
  resolveLiveMeetingByKey (tDomain zUser) domain key presentedValue validityPeriod >>= \case
    Nothing -> pure JoinMeetingNotFound
    Just (mHashedPw, meeting, ownerTeamId) -> do
      enabled <- teamMeetingsPremiumEnabled invitationLinks ownerTeamId
      unless enabled $ throw MeetingNotLicensed
      ok <- verifyCodePassword (RateLimitUser (tUnqualified zUser)) (mHashedPw, mPassword)
      if ok
        then do
          -- Fail before mutating: without a configured join-link URI the
          -- joined view cannot be rendered, and the joiner must not be left
          -- in the conversation with a 500.
          base <- Email.codeURIBase (tDomain zUser)
          when (isNothing base) $ throw LinkUnavailable
          joinMeetingOk meeting
        else pure JoinMeetingInvalidPassword
  where
    joinMeetingOk meeting = do
      void $ ConversationSubsystem.joinMeetingConversation zUser connId meeting.conversationId
      -- Re-fetch so the returned view includes the joiner as a member.
      mConv <-
        getMeetingConversationOrFail
          (Qualified meeting.id (tDomain zUser))
          meeting.conversationId
      case mConv of
        Just conv -> JoinMeetingOk <$> storedMeetingToMeetingWithConversation (tDomain zUser) zUser conv meeting
        -- Data-integrity anomaly (missing conversation after a
        -- successful join); surface it as 404 rather than a 500.
        Nothing -> pure JoinMeetingNotFound

-- | Look up the 'StoredConversation' associated with a meeting. When the
-- conversation cannot be found (a data-integrity anomaly), a warning is logged
-- before failing: otherwise the missing conversation is indistinguishable from
-- a missing meeting for callers.
getMeetingConversationOrFail ::
  ( Member ConversationSubsystem r,
    Member TinyLog r
  ) =>
  Qualified MeetingId ->
  ConvId ->
  Sem r (Maybe StoredConversation)
getMeetingConversationOrFail meetingId convId = do
  mConv <- ConversationSubsystem.internalGetConversation convId
  case mConv of
    Just conv -> pure (Just conv)
    Nothing -> do
      TinyLog.warn $
        Log.msg ("conversation not found for meeting" :: ByteString)
          . Log.field "conversationId" (toByteString' convId)
          . Log.field "meetingId" (toByteString' (qUnqualified meetingId))
      pure Nothing

-- | Resolve the conversation of a meeting the creator mutates, applying the
-- same visibility rule as get/list/join ('ownerMeetingsEnabled'): fails
-- (404) when the conversation is missing (logged by
-- 'getMeetingConversationOrFail') or the meeting's owning team has meetings
-- disabled. Call it right after the liveness/domain/creator guards, before
-- any validation
-- (calendar ownership, times), write, event or email, so a hidden meeting is
-- a 404 rather than a validation error. Used by update, link refresh and
-- adding/replacing invited emails.
--
-- Deliberately not used by removing invited emails (it only drops
-- addresses) nor by delete, so the creator stays able to tear down a meeting
-- hidden by its owning team. Delete still notifies conversation members
-- (meeting.delete) and sends cancellation emails to invitees, which is the
-- wanted outcome for a cancelled meeting. The owning-team part only matters
-- when the creator's current team differs from the meeting conversation's
-- team: otherwise 'checkMeetingsEnabled' on the caller's team rejects first.
getVisibleMeetingConversation ::
  ( Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member TinyLog r
  ) =>
  Qualified MeetingId ->
  Store.StoredMeeting ->
  MaybeT (Sem r) StoredConversation
getVisibleMeetingConversation meetingId meeting = do
  conv <- MaybeT $ getMeetingConversationOrFail meetingId meeting.conversationId
  guard =<< lift (Email.teamMeetingsEnabled conv.metadata.cnvmTeam)
  pure conv

-- | One 'CodeStore.getMeetingCodes' query for the whole batch instead of
-- one 'getMeetingCode' per meeting. Strict like 'storedMeetingToMeeting':
-- any meeting without a live code (or any missing join-link URI) fails the
-- whole list with 'LinkUnavailable'.
storedMeetingsToMeetings ::
  ( Member (Error MeetingError) r,
    Member CodeStore r
  ) =>
  Domain ->
  [Store.StoredMeeting] ->
  Sem r [API.Meeting]
storedMeetingsToMeetings domain sms = case sms of
  -- Listing zero meetings must succeed even when no join-link URI is
  -- configured: there is nothing to render.
  [] -> pure []
  _ -> do
    codes <- CodeStore.getMeetingCodes (map (.id) sms)
    mBase <- Email.codeURIBase domain
    case mBase of
      Nothing -> throw LinkUnavailable
      Just base ->
        forM sms $ \sm ->
          case Map.lookup sm.id codes of
            Just (code, mPw) ->
              pure
                ( Email.mkApiMeeting
                    domain
                    (API.mkMeetingLink base domain code.codeKey code.codeValue)
                    (isJust mPw)
                    sm
                )
            Nothing -> throw LinkUnavailable

-- | Like 'storedMeetingToMeeting', but additionally carries the full
-- 'API.Conversation' associated with the meeting.
--
-- The local user's domain ('tDomain lUser') is used to qualify the meeting,
-- its creator and its conversation: meetings are not federated, and every
-- meeting operation guards @qDomain meetingId == tDomain zUser@. The
-- conversation itself is always created locally.
storedMeetingToMeetingWithConversation ::
  ( Member (Error MeetingError) r,
    Member CodeStore r
  ) =>
  Domain ->
  Local UserId ->
  StoredConversation ->
  Store.StoredMeeting ->
  Sem r API.MeetingWithConversation
storedMeetingToMeetingWithConversation domain lUser conv sm = do
  meeting <- Email.storedMeetingToMeeting domain sm
  pure $
    API.MeetingWithConversation
      { API.meeting = meeting,
        API.conversation = conversationView lUser (Just lUser) conv
      }

-- | List the meetings the user created or whose conversation they are a
-- member of, except those whose owning team has meetings disabled or whose
-- conversation is missing (see 'ownerMeetingsEnabled').
listMeetingsImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member Now r,
    Member CodeStore r,
    Member (Error MeetingError) r
  ) =>
  Local UserId ->
  NominalDiffTime ->
  Sem r [API.Meeting]
listMeetingsImpl zUser validityPeriod = do
  now <- Now.get
  let cutoff = addUTCTime (negate validityPeriod) now
  -- List all meetings created by the user
  createdMeetings <- Store.listMeetingsByUser (tUnqualified zUser) cutoff
  createdConvs <- ConversationSubsystem.getConversations (map (.conversationId) createdMeetings)
  enabledCreatedMeetings <- keepOwnerEnabled createdConvs createdMeetings
  -- Loop over local conversations accessible by the user, then filter to only keep meetings.
  memberMeetings <- getAllMemberMeetings zUser cutoff
  -- Combine and deduplicate
  allMeetings <-
    (<> memberMeetings)
      <$> storedMeetingsToMeetings (tDomain zUser) enabledCreatedMeetings
  pure $ Map.elems $ Map.fromList [(m.id, m) | m <- allMeetings]

getAllMemberMeetings ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member CodeStore r,
    Member (Error MeetingError) r
  ) =>
  Local UserId ->
  UTCTime ->
  Sem r [API.Meeting]
getAllMemberMeetings zUser cutoff = do
  -- We process conversations in pages
  processPage Nothing
  where
    processPage ::
      ( Member Store.MeetingsStore r,
        Member ConversationSubsystem r,
        Member FeaturesConfigSubsystem r,
        Member CodeStore r,
        Member (Error MeetingError) r
      ) =>
      Maybe ConversationPagingState -> Sem r [API.Meeting]
    processPage pagingState = do
      let range = unsafeRange 1000 :: Range 1 1000 Int32
      page <- ConversationSubsystem.getConversationIds zUser range pagingState
      case page of
        MultiTablePaging.MultiTablePage uConvIds hasMore _ ->
          if null uConvIds
            then pure []
            else do
              -- Meetings and their conversations are local: ignore remote
              -- conversation ids, which could otherwise collide with a local
              -- meeting conversation's unqualified id.
              let localConvIds = filter ((== tDomain zUser) . qDomain) uConvIds
              convs <- ConversationSubsystem.getConversations (map qUnqualified localConvIds)
              let meetingConvs = filter isMeetingConv convs
                  meetingConvIds = Set.fromList $ map (.id_) meetingConvs
              -- Identify which Qualified ConvIds correspond to meeting conversations
              -- We use the original Qualified IDs to query the meeting store
              let targetQConvIds = filter (\qId -> qUnqualified qId `Set.member` meetingConvIds) localConvIds
              -- Fetch meetings for these conversations
              pageMeetings <- forM targetQConvIds $ \qConvId -> do
                Store.listMeetingsByConversation (qUnqualified qConvId) cutoff
              enabledMeetings <- keepOwnerEnabled meetingConvs (concat pageMeetings)
              currentMeetings <- storedMeetingsToMeetings (tDomain zUser) enabledMeetings
              -- Check if there are more pages
              if hasMore
                then do
                  -- Recurse with paging state from the page
                  let nextPageState = Just page.mtpPagingState
                  rest <- processPage nextPageState
                  pure (currentMeetings <> rest)
                else pure currentMeetings
    isMeetingConv :: StoredConversation -> Bool
    isMeetingConv conv = conv.metadata.cnvmGroupConvType == Just MeetingConversation

addInvitedEmailsImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member TinyLog r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  Qualified MeetingId ->
  [EmailAddress] ->
  -- | Optional caller locale; 'Nothing' falls back to the creator's locale.
  Maybe Locale ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r Bool
addInvitedEmailsImpl zUser mConn caller meetingId emails mLocale validityPeriod emailsEnabled = do
  maybeTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled maybeTeamId
  result <-
    runMaybeT $ do
      storedMeeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
      now <- lift Now.get
      let cutoff = addUTCTime (negate validityPeriod) now
      guard $ isAlive cutoff storedMeeting
      guard $ storedMeeting.creator == tUnqualified zUser
      guard $ qDomain meetingId == tDomain zUser
      conv <- getVisibleMeetingConversation meetingId storedMeeting
      lift $ ensureCalendarMutation mConn caller storedMeeting.externallyManagedBy
      -- Only addresses not already invited (in any case) are stored, so the
      -- stored list never holds two spellings of one address.
      let newlyAdded = Email.nubEmails emails `Email.emailsMinus` storedMeeting.invitedEmails
      lift $ Store.addInvitedEmails (qUnqualified meetingId) newlyAdded
      lift $ Email.sendInviteListChanges emailsEnabled conv.metadata.cnvmTeam (tDomain zUser) storedMeeting (storedMeeting.invitedEmails <> newlyAdded) (Email.conversationMemberIds conv) mLocale

  pure $ isJust result

removeInvitedEmailsImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member TinyLog r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  Qualified MeetingId ->
  [EmailAddress] ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r Bool
removeInvitedEmailsImpl zUser mConn caller meetingId emails validityPeriod emailsEnabled = do
  maybeTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled maybeTeamId
  result <-
    runMaybeT $ do
      storedMeeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
      now <- lift Now.get
      let cutoff = addUTCTime (negate validityPeriod) now
      guard $ isAlive cutoff storedMeeting
      guard $ storedMeeting.creator == tUnqualified zUser
      guard $ qDomain meetingId == tDomain zUser
      lift $ ensureCalendarMutation mConn caller storedMeeting.externallyManagedBy
      lift $ Store.removeInvitedEmails (qUnqualified meetingId) emails
      -- Addresses that were invited until now get the cancellation email,
      -- unless they belong to a user still in the meeting conversation.
      let removed = List.intersect storedMeeting.invitedEmails emails
      when (emailsEnabled && not (null removed)) $ lift $ do
        mConv <- ConversationSubsystem.internalGetConversation storedMeeting.conversationId
        let remaining = filter (`notElem` emails) storedMeeting.invitedEmails
            ownerTeamId :: Maybe TeamId
            ownerTeamId = cnvmTeam . (.metadata) =<< mConv
        Email.sendInviteListChanges emailsEnabled ownerTeamId (tDomain zUser) storedMeeting remaining (maybe [] Email.conversationMemberIds mConv) Nothing

  pure $ isJust result

replaceInvitedEmailsImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member TeamSubsystem r,
    Member FeaturesConfigSubsystem r,
    Member (Error MeetingError) r,
    Member Now r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member (Final IO) r,
    Member Async r,
    Member TinyLog r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  CalendarCaller ->
  Qualified MeetingId ->
  [EmailAddress] ->
  -- | Optional caller locale; 'Nothing' falls back to the creator's locale.
  Maybe Locale ->
  NominalDiffTime ->
  -- | Whether meeting emails are configured ('MeetingSystemConfig.emailsEnabled').
  Bool ->
  Sem r Bool
replaceInvitedEmailsImpl zUser mConn caller meetingId emails mLocale validityPeriod emailsEnabled = do
  maybeTeamId <- TeamSubsystem.internalGetOneUserTeam (tUnqualified zUser)
  checkMeetingsEnabled maybeTeamId
  result <-
    runMaybeT $ do
      storedMeeting <- MaybeT $ Store.getMeeting (qUnqualified meetingId)
      now <- lift Now.get
      let cutoff = addUTCTime (negate validityPeriod) now
      guard $ isAlive cutoff storedMeeting
      guard $ storedMeeting.creator == tUnqualified zUser
      guard $ qDomain meetingId == tDomain zUser
      conv <- getVisibleMeetingConversation meetingId storedMeeting
      lift $ ensureCalendarMutation mConn caller storedMeeting.externallyManagedBy
      lift $ Store.replaceInvitedEmails (qUnqualified meetingId) emails
      lift $ Email.sendInviteListChanges emailsEnabled conv.metadata.cnvmTeam (tDomain zUser) storedMeeting emails (Email.conversationMemberIds conv) mLocale
  pure $ isJust result

cleanupOldMeetingsImpl ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member (Input (Local ())) r,
    Member CodeStore r
  ) =>
  UTCTime ->
  Int ->
  Sem r Int64
cleanupOldMeetingsImpl cutoffTime batchSize = do
  oldMeetings <- Store.getOldMeetings cutoffTime batchSize
  if null oldMeetings
    then pure 0
    else do
      for_ oldMeetings forceDeleteMeeting
      pure $ fromIntegral $ length oldMeetings

forceDeleteMeeting ::
  ( Member Store.MeetingsStore r,
    Member ConversationSubsystem r,
    Member (Input (Local ())) r,
    Member CodeStore r
  ) =>
  Store.StoredMeeting ->
  Sem r ()
forceDeleteMeeting meeting = do
  maybeConv <- ConversationSubsystem.internalGetConversation meeting.conversationId
  case maybeConv of
    Just conv
      | conv.metadata.cnvmGroupConvType == Just MeetingConversation,
        conv.id_ == meeting.conversationId ->
          ConversationSubsystem.internalDeleteLocalConversation =<< inputQualifyLocal meeting.conversationId
    _ -> pure ()
  -- Meeting row before code row, as in 'deleteMeetingImpl' (WPB-29362).
  Store.deleteMeeting meeting.id
  CodeStore.deleteMeetingCode meeting.id
