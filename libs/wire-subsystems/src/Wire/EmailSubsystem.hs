{-# LANGUAGE TemplateHaskell #-}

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

module Wire.EmailSubsystem where

import Data.Code qualified as Code
import Data.Id
import Data.X509.Extended (CertDescription)
import Imports
import Polysemy
import SAML2.WebSSO
import URI.ByteString (URI)
import Wire.API.Locale
import Wire.API.Meeting (Meeting, PreviousMeeting)
import Wire.API.User
import Wire.API.User.Activation (ActivationCode, ActivationKey)
import Wire.API.User.Client (Client (..))

data EmailSubsystem m a where
  SendPasswordResetMail :: EmailAddress -> PasswordResetPair -> Maybe Locale -> EmailSubsystem m ()
  SendVerificationMail :: EmailAddress -> ActivationKey -> ActivationCode -> Maybe Locale -> EmailSubsystem m ()
  SendCreateScimTokenVerificationMail :: EmailAddress -> Code.Value -> Maybe Locale -> EmailSubsystem m ()
  SendLoginVerificationMail :: EmailAddress -> Code.Value -> Maybe Locale -> EmailSubsystem m ()
  SendActivationMail :: EmailAddress -> Name -> ActivationKey -> ActivationCode -> Maybe Locale -> EmailSubsystem m ()
  SendEmailAddressUpdateMail :: EmailAddress -> Name -> ActivationKey -> ActivationCode -> Maybe Locale -> EmailSubsystem m ()
  SendNewClientEmail :: EmailAddress -> Name -> Client -> Locale -> EmailSubsystem m ()
  SendAccountDeletionEmail :: EmailAddress -> Name -> Code.Key -> Code.Value -> Locale -> EmailSubsystem m ()
  SendTeamActivationMail :: EmailAddress -> Name -> ActivationKey -> ActivationCode -> Maybe Locale -> Text -> EmailSubsystem m ()
  SendTeamDeletionVerificationMail :: EmailAddress -> Code.Value -> Maybe Locale -> EmailSubsystem m ()
  -- | send invitation to an unknown email address.
  SendTeamInvitationMail :: EmailAddress -> TeamId -> EmailAddress -> InvitationCode -> Maybe Locale -> EmailSubsystem m Text
  -- | send invitation to an email address associated with a personal user account.
  SendTeamInvitationMailPersonalUser :: EmailAddress -> TeamId -> EmailAddress -> InvitationCode -> Maybe Locale -> EmailSubsystem m Text
  SendMemberWelcomeEmail :: EmailAddress -> TeamId -> Text -> Maybe Locale -> EmailSubsystem m ()
  SendNewTeamOwnerWelcomeEmail :: EmailAddress -> TeamId -> Text -> Maybe Locale -> Name -> EmailSubsystem m ()
  SendSAMLIdPChanged ::
    EmailAddress ->
    TeamId ->
    Maybe UserId ->
    [CertDescription] ->
    [CertDescription] ->
    IdPId ->
    Maybe Issuer ->
    Maybe URI ->
    Maybe Issuer ->
    Maybe URI ->
    Maybe Locale ->
    EmailSubsystem m ()
  -- | Send a meeting invitation email to one recipient: an invited email
  -- address (added by the meeting creator) or a registered conversation
  -- member (added by the named member). The template names the adder: the
  -- creator's address when it is the creator, only the member's name
  -- otherwise (their address is not disclosed).
  SendMeetingInvitationEmail :: EmailAddress -> Maybe Text -> Text -> EmailAddress -> Meeting -> Maybe Locale -> EmailSubsystem m ()
  -- | Send a meeting update email to one recipient (invited address or
  -- member); the previous meeting is present when the title or the times
  -- changed.
  SendMeetingUpdateEmail :: EmailAddress -> Text -> EmailAddress -> Meeting -> Text -> Maybe PreviousMeeting -> Maybe Locale -> EmailSubsystem m ()
  -- | Send a meeting cancellation email to one recipient (invited address or member).
  SendMeetingCancelEmail :: EmailAddress -> Text -> EmailAddress -> Meeting -> Maybe Locale -> EmailSubsystem m ()

makeSem ''EmailSubsystem
