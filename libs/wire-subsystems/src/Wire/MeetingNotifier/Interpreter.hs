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

-- | Interpreter for 'MeetingNotifier': pushes for meeting conversations and
-- (when meeting emails are enabled) invitation emails on member-add.
module Wire.MeetingNotifier.Interpreter
  ( interpretMeetingNotifier,
  )
where

import Data.ByteString.Conversion (toByteString')
import Data.Id
import Data.Qualified (Local, Qualified (..), qUnqualified, tDomain, tUnqualified)
import Imports
import Polysemy
import Polysemy.Async (Async)
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as TinyLog
import System.Logger qualified as Log
import Wire.API.Event.Meeting qualified as MeetingEvent
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.CodeStore (CodeStore)
import Wire.FeaturesConfigSubsystem (FeaturesConfigSubsystem)
import Wire.Licensing.Effect (Licensing)
import Wire.MeetingNotifier
import Wire.MeetingsStore qualified as Store
import Wire.MeetingsSubsystem.Email qualified as Email
import Wire.MeetingsSubsystem.Notification
import Wire.NotificationSubsystem
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.StoredConversation (LocalMember)

-- | Interpret 'MeetingNotifier': member-add pushes the event and emails an
-- invitation to the registered users added (when meeting emails are enabled
-- and the conversation's team has the meetings feature enabled).
interpretMeetingNotifier ::
  ( Member Store.MeetingsStore r,
    Member NotificationSubsystem r,
    Member Now r,
    Member TinyLog r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member Licensing r,
    Member FeaturesConfigSubsystem r,
    Member Async r,
    Member (Final IO) r
  ) =>
  -- | Whether @settings.meetings.emailsEnabled@ is set
  -- ('MeetingSystemConfig.emailsEnabled'); gates the invitation emails sent
  -- on member-add and the cancellation emails sent on member-remove.
  Bool ->
  InterpreterFor MeetingNotifier r
interpretMeetingNotifier emailsEnabled = interpret $ \case
  NotifyMeetingMembersAdded qUser qConvId mTeamId users -> do
    notifyMeetingMembersAddedImpl qUser qConvId mTeamId users
    when emailsEnabled $ emailMeetingMembersAddedImpl qUser qConvId mTeamId users
  NotifyMeetingMembersRemoved qUser qConvId mTeamId users -> do
    notifyMeetingMembersRemovedImpl qUser qConvId mTeamId users
    when emailsEnabled $
      Email.sendMeetingMembersRemovedEmailAsync (qDomain qConvId) qConvId mTeamId users (qUnqualified qUser)
  NotifyMeetingEvent lUser conn members qConvId mTeamId meetingType qMeetingId ->
    notifyMeetingEventImpl lUser conn members qConvId mTeamId meetingType qMeetingId

-- | Deliver @meeting.member-add@ notifications fire-and-forget via 'pushNotificationAsync'. Resolve each alive meeting for the conversation and notify only the users added by the successful membership commit, logging a warning when no alive meeting is found.
notifyMeetingMembersAddedImpl ::
  ( Member Store.MeetingsStore r,
    Member NotificationSubsystem r,
    Member Now r,
    Member TinyLog r
  ) =>
  Qualified UserId ->
  Qualified ConvId ->
  Maybe TeamId ->
  [UserId] ->
  Sem r ()
notifyMeetingMembersAddedImpl qUser qConvId mTeamId users = do
  now <- Now.get
  meetings <- Store.listMeetingsByConversation (qUnqualified qConvId) now
  when (null meetings) $
    TinyLog.warn $
      Log.msg ("alive meeting not found for meeting member-add event" :: ByteString)
        . Log.field "conversationId" (toByteString' (qUnqualified qConvId))
  -- Recipients are exactly the added users: the commit creator is already a
  -- member, so it is structurally absent from `users` and member-add is never
  -- echoed back to them. conn is Nothing: every client connection of each
  -- added user should be notified.
  for_ meetings $ \meeting ->
    pushNotificationAsync $
      mkMeetingEventPush
        now
        qUser
        Nothing
        (map userRecipient users)
        qConvId
        mTeamId
        MeetingEvent.MemberAdd
        (Qualified meeting.id (qDomain qConvId))

-- | Invitation emails for a member-add, one per alive meeting of the
-- conversation. Only reached when meeting emails are enabled; every lookup
-- happens in the detached child, see
-- 'Email.sendMeetingMembersAddedEmailAsync'.
emailMeetingMembersAddedImpl ::
  ( Member Store.MeetingsStore r,
    Member CodeStore r,
    Member BrigAPIAccess r,
    Member Licensing r,
    Member FeaturesConfigSubsystem r,
    Member Async r,
    Member (Final IO) r,
    Member TinyLog r,
    Member Now r
  ) =>
  Qualified UserId ->
  Qualified ConvId ->
  Maybe TeamId ->
  [UserId] ->
  Sem r ()
emailMeetingMembersAddedImpl qUser qConvId mTeamId users =
  -- The committer is never a recipient: a self-add is a join, not an
  -- invitation (a pure external commit can list the committer among the
  -- added users).
  Email.sendMeetingMembersAddedEmailAsync
    (qDomain qConvId)
    qConvId
    mTeamId
    (filter (/= qUnqualified qUser) users)
    (qUnqualified qUser)

-- | Deliver @meeting.delete@ notifications fire-and-forget via 'pushNotificationAsync'. Resolve each alive meeting for the conversation and notify only the users removed by the successful membership commit, logging a warning when no alive meeting is found.
notifyMeetingMembersRemovedImpl ::
  ( Member Store.MeetingsStore r,
    Member NotificationSubsystem r,
    Member Now r,
    Member TinyLog r
  ) =>
  Qualified UserId ->
  Qualified ConvId ->
  Maybe TeamId ->
  [UserId] ->
  Sem r ()
notifyMeetingMembersRemovedImpl qUser qConvId mTeamId users = do
  now <- Now.get
  meetings <- Store.listMeetingsByConversation (qUnqualified qConvId) now
  when (null meetings) $
    TinyLog.warn $
      Log.msg ("alive meeting not found for meeting member-remove event" :: ByteString)
        . Log.field "conversationId" (toByteString' (qUnqualified qConvId))
  -- Recipients are exactly the removed users, so their clients drop the
  -- meeting view. conn is Nothing: every client connection of each removed
  -- user should be notified.
  for_ meetings $ \meeting ->
    pushNotificationAsync $
      mkMeetingEventPush
        now
        qUser
        Nothing
        (map userRecipient users)
        qConvId
        mTeamId
        MeetingEvent.Delete
        (Qualified meeting.id (qDomain qConvId))

-- | Deliver a create/update/delete lifecycle event synchronously via 'pushNotifications'.
notifyMeetingEventImpl ::
  ( Member NotificationSubsystem r,
    Member Now r
  ) =>
  Local UserId ->
  Maybe ConnId ->
  [LocalMember] ->
  Qualified ConvId ->
  Maybe TeamId ->
  MeetingEvent.EventType ->
  Qualified MeetingId ->
  Sem r ()
notifyMeetingEventImpl lUser conn members qConvId mTeamId meetingType qMeetingId = do
  now <- Now.get
  pushNotifications
    [ mkMeetingEventPush
        now
        (Qualified (tUnqualified lUser) (tDomain lUser))
        conn
        (map localMemberToRecipient members)
        qConvId
        mTeamId
        meetingType
        qMeetingId
    ]
