{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}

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

module Wire.EmailSubsystem.Interpreter where

import Data.Code qualified as Code
import Data.Id
import Data.Json.Util
import Data.List qualified as List
import Data.Map as Map
import Data.Misc (httpsUrlToText)
import Data.Range (fromRange)
import Data.Text qualified as T
import Data.Text qualified as Text
import Data.Text.Ascii qualified as Ascii
import Data.Text.Encoding qualified as T
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy qualified as TL
import Data.Text.Template
import Data.Time (UTCTime, defaultTimeLocale, formatTime, timeZoneName, utcToZonedTime)
import Data.Time.Zones (timeZoneForUTCTime)
import Data.UUID (toText)
import Data.X509.Extended
import Imports
import Network.Mail.Mime
import Polysemy
import Polysemy.Error (errorToIOFinal, fromExceptionSem)
import Polysemy.Error qualified
import Polysemy.Output (Output)
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as Log
import SAML2.WebSSO
import System.Logger (field, msg, val)
import URI.ByteString (URI, serializeURIRef')
import Wire.API.Locale
import Wire.API.Meeting (Meeting (..), PreviousMeeting (..), TimeZone, timeZoneTZ)
import Wire.API.User
import Wire.API.User.Activation
import Wire.API.User.Client (Client (..))
import Wire.API.User.Password
import Wire.EmailSending (EmailSending, sendMail)
import Wire.EmailSubsystem
import Wire.EmailSubsystem.Ics
import Wire.EmailSubsystem.Template
import Wire.EmailSubsystem.Templates.Meeting
import Wire.EmailSubsystem.Templates.Team
import Wire.EmailSubsystem.Templates.User

emailSubsystemInterpreter ::
  (Member EmailSending r, Member TinyLog r, Member (Final IO) r) =>
  EmailTemplates ->
  Branding ->
  -- | Reply-To for meeting emails.
  Maybe EmailAddress ->
  InterpreterFor EmailSubsystem r
emailSubsystemInterpreter EmailTemplates {userTemplates = userTpls, teamTemplates = teamTpls, meetingTemplates = meetingTpls} branding meetingReplyTo = interpret \case
  SendPasswordResetMail email (key, code) mLocale -> sendPasswordResetMailImpl userTpls branding email key code mLocale
  SendVerificationMail email key code mLocale -> sendVerificationMailImpl userTpls branding email key code mLocale
  SendTeamDeletionVerificationMail email code mLocale -> sendTeamDeletionVerificationMailImpl userTpls branding email code mLocale
  SendCreateScimTokenVerificationMail email code mLocale -> sendCreateScimTokenVerificationMailImpl userTpls branding email code mLocale
  SendLoginVerificationMail email code mLocale -> sendLoginVerificationMailImpl userTpls branding email code mLocale
  SendActivationMail email name key code mLocale -> sendActivationMailImpl userTpls branding email name key code mLocale
  SendEmailAddressUpdateMail email name key code mLocale -> sendEmailAddressUpdateMailImpl userTpls branding email name key code mLocale
  SendTeamActivationMail email name key code mLocale teamName -> sendTeamActivationMailImpl userTpls branding email name key code mLocale teamName
  SendNewClientEmail email name client locale -> sendNewClientEmailImpl userTpls branding email name client locale
  SendAccountDeletionEmail email name key code locale -> sendAccountDeletionEmailImpl userTpls branding email name key code locale
  SendTeamInvitationMail email tid from code loc -> sendTeamInvitationMailImpl teamTpls branding email tid from code loc
  SendTeamInvitationMailPersonalUser email tid from code loc -> sendTeamInvitationMailPersonalUserImpl teamTpls branding email tid from code loc
  SendMemberWelcomeEmail email tid teamName loc -> sendMemberWelcomeEmailImpl teamTpls branding email tid teamName loc
  SendNewTeamOwnerWelcomeEmail email tid teamName loc name -> sendNewTeamOwnerWelcomeEmailImpl teamTpls branding email tid teamName loc name
  SendSAMLIdPChanged email tid mbUid addedCerts removedCerts idPId oldIssuer oldEndpoint newIssuer newEndpoint mLocale ->
    sendSAMLIdPChangedImpl teamTpls branding email tid mbUid addedCerts removedCerts idPId oldIssuer oldEndpoint newIssuer newEndpoint mLocale
  SendMeetingInvitationEmail email inviterName hostName hostEmail meeting mLocale ->
    sendMeetingInvitationMailImpl meetingTpls branding meetingReplyTo email inviterName hostName hostEmail meeting mLocale
  SendMeetingUpdateEmail email hostName hostEmail meeting changeSummary previous mLocale ->
    sendMeetingUpdateMailImpl meetingTpls branding meetingReplyTo email hostName hostEmail meeting changeSummary previous mLocale
  SendMeetingCancelEmail email hostName hostEmail meeting mLocale ->
    sendMeetingCancelMailImpl meetingTpls branding meetingReplyTo email hostName hostEmail meeting mLocale

-------------------------------------------------------------------------------
-- Verification Email for
-- - Login
-- - Creation of ScimToken
-- - Team Deletion

sendTeamDeletionVerificationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Code.Value ->
  Maybe Locale ->
  Sem r ()
sendTeamDeletionVerificationMailImpl userTemplates branding email code mLocale = do
  let tpl = verificationTeamDeletionEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "team deletion verification email" $ renderSecondFactorVerificationEmail email code tpl branding
  sendMail mail

sendCreateScimTokenVerificationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Code.Value ->
  Maybe Locale ->
  Sem r ()
sendCreateScimTokenVerificationMailImpl userTemplates branding email code mLocale = do
  let tpl = verificationScimTokenEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "scim token verification email" $ renderSecondFactorVerificationEmail email code tpl branding
  sendMail mail

sendLoginVerificationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Code.Value ->
  Maybe Locale ->
  Sem r ()
sendLoginVerificationMailImpl userTemplates branding email code mLocale = do
  let tpl = verificationLoginEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "login verification email" $ renderSecondFactorVerificationEmail email code tpl branding
  sendMail mail

renderSecondFactorVerificationEmail ::
  (Member (Output Text) r) =>
  EmailAddress ->
  Code.Value ->
  SecondFactorVerificationEmailTemplate ->
  Branding ->
  Sem r Mail
renderSecondFactorVerificationEmail email codeValue SecondFactorVerificationEmailTemplate {..} branding = do
  let replace =
        branding
          & Map.insert "email" (fromEmail email)
          & Map.insert "code" code
  txt <- renderTextWithBrandingSem sndFactorVerificationEmailBodyText replace
  html <- renderHtmlWithBrandingSem sndFactorVerificationEmailBodyHtml replace
  subj <- renderTextWithBrandingSem sndFactorVerificationEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "SecondFactorVerification"),
            ("X-Zeta-Code", code)
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just sndFactorVerificationEmailSenderName) (fromEmail sndFactorVerificationEmailSender)
    to = Address Nothing (fromEmail email)
    code = Ascii.toText (fromRange codeValue.asciiValue)

-------------------------------------------------------------------------------
-- Activation Email

sendActivationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Name ->
  ActivationKey ->
  ActivationCode ->
  Maybe Locale ->
  Sem r ()
sendActivationMailImpl userTemplates branding email name akey acode mLocale = do
  let tpl = activationEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "activation email" $ renderActivationMail email name akey acode tpl branding
  sendMail mail

sendEmailAddressUpdateMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Name ->
  ActivationKey ->
  ActivationCode ->
  Maybe Locale ->
  Sem r ()
sendEmailAddressUpdateMailImpl userTemplates branding email name akey acode mLocale = do
  let tpl = activationEmailUpdate . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "email address update email" $ renderActivationMail email name akey acode tpl branding
  sendMail mail

renderActivationMail :: (Member (Output Text) r) => EmailAddress -> Name -> ActivationKey -> ActivationCode -> ActivationEmailTemplate -> Map Text Text -> Sem r Mail
renderActivationMail email name akey@(ActivationKey key) acode@(ActivationCode code) ActivationEmailTemplate {..} branding = do
  url <- renderActivationUrl activationEmailUrl akey acode branding
  let replace =
        branding
          & Map.insert "url" url
          & Map.insert "email" (fromEmail email)
          & Map.insert "name" (fromName name)
  txt <- renderTextWithBrandingSem activationEmailBodyText replace
  html <- renderHtmlWithBrandingSem activationEmailBodyHtml replace
  subj <- renderTextWithBrandingSem activationEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        -- To make automated processing possible, the activation code is also added to
        -- headers. {#RefActivationEmailHeaders}
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "Activation"),
            ("X-Zeta-Key", Ascii.toText key),
            ("X-Zeta-Code", Ascii.toText code)
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just activationEmailSenderName) (fromEmail activationEmailSender)
    to = mkMimeAddress name email

renderActivationUrl :: (Member (Output Text) r) => Template -> ActivationKey -> ActivationCode -> Map Text Text -> Sem r Text
renderActivationUrl t (ActivationKey k) (ActivationCode c) branding = do
  let replace =
        branding
          & Map.insert "key" (Ascii.toText k)
          & Map.insert "code" (Ascii.toText c)
  toStrict <$> renderTextWithBrandingSem t replace

-------------------------------------------------------------------------------
-- Team Activation Email

sendTeamActivationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Name ->
  ActivationKey ->
  ActivationCode ->
  Maybe Locale ->
  Text ->
  Sem r ()
sendTeamActivationMailImpl userTemplates branding email name akey acode mLocale teamName = do
  let tpl = teamActivationEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "team activation email" $ renderTeamActivationMail email name teamName akey acode tpl branding
  sendMail mail

renderTeamActivationMail :: (Member (Output Text) r) => EmailAddress -> Name -> Text -> ActivationKey -> ActivationCode -> TeamActivationEmailTemplate -> Map Text Text -> Sem r Mail
renderTeamActivationMail email name teamName akey@(ActivationKey key) acode@(ActivationCode code) TeamActivationEmailTemplate {..} branding = do
  url <- renderActivationUrl teamActivationEmailUrl akey acode branding
  let replace =
        branding
          & Map.insert "url" url
          & Map.insert "email" (fromEmail email)
          & Map.insert "name" (fromName name)
          & Map.insert "team" teamName
  txt <- renderTextWithBrandingSem teamActivationEmailBodyText replace
  html <- renderHtmlWithBrandingSem teamActivationEmailBodyHtml replace
  subj <- renderTextWithBrandingSem teamActivationEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "Activation"),
            ("X-Zeta-Key", Ascii.toText key),
            ("X-Zeta-Code", Ascii.toText code)
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just teamActivationEmailSenderName) (fromEmail teamActivationEmailSender)
    to = mkMimeAddress name email

-------------------------------------------------------------------------------
-- Verification Email

sendVerificationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  ActivationKey ->
  ActivationCode ->
  Maybe Locale ->
  Sem r ()
sendVerificationMailImpl userTemplates branding email akey acode mLocale = do
  let tpl = verificationEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "verification email" $ renderVerificationMail email akey acode tpl branding
  sendMail mail

renderVerificationMail :: (Member (Output Text) r) => EmailAddress -> ActivationKey -> ActivationCode -> VerificationEmailTemplate -> Map Text Text -> Sem r Mail
renderVerificationMail email akey acode VerificationEmailTemplate {..} branding = do
  let replace =
        branding
          & Map.insert "code" (Ascii.toText code)
          & Map.insert "email" (fromEmail email)
  txt <- renderTextWithBrandingSem verificationEmailBodyText replace
  html <- renderHtmlWithBrandingSem verificationEmailBodyHtml replace
  subj <- renderTextWithBrandingSem verificationEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        -- To make automated processing possible, the activation code is also added to
        -- headers. {#RefActivationEmailHeaders}
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "Verification"),
            ("X-Zeta-Code", Ascii.toText code)
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    (ActivationKey _, ActivationCode code) = (akey, acode)
    from = Address (Just verificationEmailSenderName) (fromEmail verificationEmailSender)
    to = Address Nothing (fromEmail email)

-------------------------------------------------------------------------------
-- Password Reset Email

sendPasswordResetMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  PasswordResetKey ->
  PasswordResetCode ->
  Maybe Locale ->
  Sem r ()
sendPasswordResetMailImpl userTemplates branding email pkey pcode mLocale = do
  let tpl = passwordResetEmail . snd $ forLocale mLocale userTemplates
  mail <- logEmailRenderErrors "password reset email" $ renderPwResetMail email pkey pcode tpl branding
  sendMail mail

renderPwResetMail :: (Member (Output Text) r) => EmailAddress -> PasswordResetKey -> PasswordResetCode -> PasswordResetEmailTemplate -> Map Text Text -> Sem r Mail
renderPwResetMail email pkey pcode PasswordResetEmailTemplate {..} branding = do
  url <- renderPwResetUrl passwordResetEmailUrl pkey pcode
  let replace = branding & Map.insert "url" url
  txt <- renderTextWithBrandingSem passwordResetEmailBodyText replace
  html <- renderHtmlWithBrandingSem passwordResetEmailBodyHtml replace
  subj <- renderTextWithBrandingSem passwordResetEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "PasswordReset"),
            ("X-Zeta-Key", Ascii.toText key),
            ("X-Zeta-Code", Ascii.toText code)
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    (PasswordResetKey key, PasswordResetCode code) = (pkey, pcode)
    from = Address (Just passwordResetEmailSenderName) (fromEmail passwordResetEmailSender)
    to = Address Nothing (fromEmail email)

    renderPwResetUrl t (PasswordResetKey k) (PasswordResetCode c) = do
      let replace =
            branding
              & Map.insert "key" (Ascii.toText k)
              & Map.insert "code" (Ascii.toText c)
      toStrict <$> renderTextWithBrandingSem t replace

-------------------------------------------------------------------------------
-- New Client Email

sendNewClientEmailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Name ->
  Client ->
  Locale ->
  Sem r ()
sendNewClientEmailImpl userTemplates branding email name client locale = do
  let tpl = newClientEmail . snd $ forLocale (Just locale) userTemplates
  mail <- logEmailRenderErrors "new client email" $ renderNewClientEmail email name locale client tpl branding
  sendMail mail

renderNewClientEmail :: (Member (Output Text) r) => EmailAddress -> Name -> Locale -> Client -> NewClientEmailTemplate -> Map Text Text -> Sem r Mail
renderNewClientEmail email name locale Client {..} NewClientEmailTemplate {..} branding = do
  let replace =
        branding
          & Map.insert "name" (fromName name)
          & Map.insert "label" (fromMaybe defRequestId clientLabel)
          & Map.insert "model" (fromMaybe defRequestId clientModel)
          & Map.insert "date" formattedDate
  txt <- renderTextWithBrandingSem newClientEmailBodyText replace
  html <- renderHtmlWithBrandingSem newClientEmailBodyHtml replace
  subj <- renderTextWithBrandingSem newClientEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "NewDevice")
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just newClientEmailSenderName) (fromEmail newClientEmailSender)
    to = mkMimeAddress name email
    formattedDate =
      formatDateTime
        "%A %e %B %Y, %H:%M - %Z"
        (timeLocale locale)
        (fromUTCTimeMillis clientTime)

-------------------------------------------------------------------------------
-- Deletion Email

sendAccountDeletionEmailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised UserTemplates ->
  Branding ->
  EmailAddress ->
  Name ->
  Code.Key ->
  Code.Value ->
  Locale ->
  Sem r ()
sendAccountDeletionEmailImpl userTemplates branding email name key code locale = do
  let tpl = deletionEmail . snd $ forLocale (Just locale) userTemplates
  mail <- logEmailRenderErrors "account deletion email" $ renderDeletionEmail email name key code tpl branding
  sendMail mail

renderDeletionEmail :: (Member (Output Text) r) => EmailAddress -> Name -> Code.Key -> Code.Value -> DeletionEmailTemplate -> Map Text Text -> Sem r Mail
renderDeletionEmail email name cKey cValue DeletionEmailTemplate {..} branding = do
  url <- renderDeletionUrl deletionEmailUrl cKey cValue branding
  let replace =
        branding
          & Map.insert "url" url
          & Map.insert "email" (fromEmail email)
          & Map.insert "name" (fromName name)
  txt <- renderTextWithBrandingSem deletionEmailBodyText replace
  html <- renderHtmlWithBrandingSem deletionEmailBodyHtml replace
  subj <- renderTextWithBrandingSem deletionEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "Delete"),
            ("X-Zeta-Key", key),
            ("X-Zeta-Code", code)
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just deletionEmailSenderName) (fromEmail deletionEmailSender)
    to = mkMimeAddress name email
    key = Ascii.toText (fromRange (Code.asciiKey cKey))
    code = Ascii.toText (fromRange (Code.asciiValue cValue))

renderDeletionUrl :: (Member (Output Text) r) => Template -> Code.Key -> Code.Value -> Map Text Text -> Sem r Text
renderDeletionUrl t cKey cValue branding = do
  let replace =
        branding
          & Map.insert "key" (Ascii.toText (fromRange (Code.asciiKey cKey)))
          & Map.insert "code" (Ascii.toText (fromRange (Code.asciiValue cValue)))
  toStrict <$> renderTextWithBrandingSem t replace

-------------------------------------------------------------------------------
-- Invitation Email

sendTeamInvitationMailImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised TeamTemplates ->
  Branding ->
  EmailAddress ->
  TeamId ->
  EmailAddress ->
  InvitationCode ->
  Maybe Locale ->
  Sem r Text
sendTeamInvitationMailImpl teamTemplates branding to tid from code loc = do
  let tpl = invitationEmail . snd $ forLocale loc teamTemplates
      mail = InvitationEmail to tid code from
  (renderedMail, renderedInvitationUrl) <- logEmailRenderErrors "invitation" $ renderInvitationEmail mail tpl branding
  sendMail renderedMail
  pure renderedInvitationUrl

sendTeamInvitationMailPersonalUserImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised TeamTemplates ->
  Branding ->
  EmailAddress ->
  TeamId ->
  EmailAddress ->
  InvitationCode ->
  Maybe Locale ->
  Sem r Text
sendTeamInvitationMailPersonalUserImpl teamTemplates branding to tid from code loc = do
  let tpl = existingUserInvitationEmail . snd $ forLocale loc teamTemplates
      mail = InvitationEmail to tid code from
  (renderedMail, renderedInvitationUrl) <- logEmailRenderErrors "personal user invitation" $ renderInvitationEmail mail tpl branding
  sendMail renderedMail
  pure renderedInvitationUrl

data InvitationEmail = InvitationEmail
  { invTo :: !EmailAddress,
    invTeamId :: !TeamId,
    invInvCode :: !InvitationCode,
    invInviter :: !EmailAddress
  }

renderInvitationEmail :: (Member (Output Text) r) => InvitationEmail -> InvitationEmailTemplate -> Map Text Text -> Sem r (Mail, Text)
renderInvitationEmail InvitationEmail {..} InvitationEmailTemplate {..} branding = do
  invitationUrl <- renderInvitationUrl invitationEmailUrl invTeamId invInvCode
  let replace = branding & Map.insert "inviter" (fromEmail invInviter) & Map.insert "url" invitationUrl
  txt <- renderTextWithBrandingSem invitationEmailBodyText replace
  html <- renderHtmlWithBrandingSem invitationEmailBodyHtml replace
  subj <- renderTextWithBrandingSem invitationEmailSubject replace
  pure
    ( (emptyMail from)
        { mailTo = [to],
          mailHeaders =
            [ ("Subject", toStrict subj),
              ("X-Zeta-Purpose", "TeamInvitation"),
              ("X-Zeta-Code", Ascii.toText code)
            ],
          mailParts = [[plainPart txt, htmlPart html]]
        },
      invitationUrl
    )
  where
    (InvitationCode code) = invInvCode
    from = Address (Just invitationEmailSenderName) (fromEmail invitationEmailSender)
    to = Address Nothing (fromEmail invTo)

renderInvitationUrl :: (Member (Output Text) r) => Template -> TeamId -> InvitationCode -> Sem r Text
renderInvitationUrl t tid (InvitationCode c) =
  toStrict <$> renderTextWithBrandingSem t (Map.fromList [("team", idToText tid), ("code", Ascii.toText c)])

-------------------------------------------------------------------------------
-- Member Welcome Email

sendMemberWelcomeEmailImpl :: (Member EmailSending r, Member TinyLog r) => Localised TeamTemplates -> Branding -> EmailAddress -> TeamId -> Text -> Maybe Locale -> Sem r ()
sendMemberWelcomeEmailImpl teamTemplates branding to tid teamName loc = do
  let tpl = memberWelcomeEmail . snd $ forLocale loc teamTemplates
  mail <- logEmailRenderErrors "member welcome email" $ renderMemberWelcomeMail to tid teamName tpl branding
  sendMail mail

renderMemberWelcomeMail :: (Member (Output Text) r) => EmailAddress -> TeamId -> Text -> MemberWelcomeEmailTemplate -> Map Text Text -> Sem r Mail
renderMemberWelcomeMail emailTo tid teamName MemberWelcomeEmailTemplate {..} branding = do
  let replace =
        branding
          & Map.insert "url" memberWelcomeEmailUrl
          & Map.insert "email" (fromEmail emailTo)
          & Map.insert "team_id" (idToText tid)
          & Map.insert "team_name" teamName
  txt <- renderTextWithBrandingSem memberWelcomeEmailBodyText replace
  html <- renderHtmlWithBrandingSem memberWelcomeEmailBodyHtml replace
  subj <- renderTextWithBrandingSem memberWelcomeEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "Welcome")
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just memberWelcomeEmailSenderName) (fromEmail memberWelcomeEmailSender)
    to = Address Nothing (fromEmail emailTo)

-------------------------------------------------------------------------------
-- New Team Owner Welcome Email

sendNewTeamOwnerWelcomeEmailImpl :: (Member EmailSending r, Member TinyLog r) => Localised TeamTemplates -> Branding -> EmailAddress -> TeamId -> Text -> Maybe Locale -> Name -> Sem r ()
sendNewTeamOwnerWelcomeEmailImpl teamTemplates branding to tid teamName loc profileName = do
  let tpl = newTeamOwnerWelcomeEmail . snd $ forLocale loc teamTemplates
  mail <- logEmailRenderErrors "new team owner welcome email" $ renderNewTeamOwnerWelcomeEmail to tid teamName profileName tpl branding
  sendMail mail

renderNewTeamOwnerWelcomeEmail :: (Member (Output Text) r) => EmailAddress -> TeamId -> Text -> Name -> NewTeamOwnerWelcomeEmailTemplate -> Map Text Text -> Sem r Mail
renderNewTeamOwnerWelcomeEmail emailTo tid teamName profileName NewTeamOwnerWelcomeEmailTemplate {..} branding = do
  let replace =
        branding
          & Map.insert "url" newTeamOwnerWelcomeEmailUrl
          & Map.insert "email" (fromEmail emailTo)
          & Map.insert "team_id" (idToText tid)
          & Map.insert "team_name" teamName
          & Map.insert "name" profileName.fromName
  txt <- renderTextWithBrandingSem newTeamOwnerWelcomeEmailBodyText replace
  html <- renderHtmlWithBrandingSem newTeamOwnerWelcomeEmailBodyHtml replace
  subj <- renderTextWithBrandingSem newTeamOwnerWelcomeEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "Welcome")
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just newTeamOwnerWelcomeEmailSenderName) (fromEmail newTeamOwnerWelcomeEmailSender)
    to = Address Nothing (fromEmail emailTo)

-------------------------------------------------------------------------------
-- IdP change email for team admins and owners

sendSAMLIdPChangedImpl ::
  (Member EmailSending r, Member TinyLog r) =>
  Localised TeamTemplates ->
  Branding ->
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
  Sem r ()
sendSAMLIdPChangedImpl teamTemplates branding to tid mbUid addedCerts removedCerts idPId oldIssuer oldEndpoint newIssuer newEndpoint mLocale = do
  let tpl = idpConfigChangeEmail . snd $ forLocale mLocale teamTemplates
  mail <-
    logEmailRenderErrors "idp config change email" $
      renderIdPConfigChangeEmail to tpl branding addedCerts removedCerts tid mbUid idPId oldIssuer oldEndpoint newIssuer newEndpoint
  sendMail mail

renderIdPConfigChangeEmail ::
  (Member (Output Text) r) =>
  EmailAddress ->
  IdPConfigChangeEmailTemplate ->
  Branding ->
  [CertDescription] ->
  [CertDescription] ->
  TeamId ->
  Maybe UserId ->
  IdPId ->
  Maybe Issuer ->
  Maybe URI ->
  Maybe Issuer ->
  Maybe URI ->
  Sem r Mail
renderIdPConfigChangeEmail email IdPConfigChangeEmailTemplate {..} branding addedCerts removedCerts tid uid idPId oldIssuer oldEndpoint newIssuer newEndpoint = do
  idpDetailsAddedTextRendered :: Text <-
    (TL.toStrict . TL.unlines)
      <$> mapM (renderTextWithBrandingSem idpDetailsAddedText . idpDetailsToMap) addedCerts
  idpDetailsAddedHtmlRendered :: Text <-
    (TL.toStrict . TL.unlines)
      <$> mapM (renderHtmlWithBrandingSem idpDetailsAddedHtml . idpDetailsToMap) addedCerts
  idpDetailsRemovedTextRendered :: Text <-
    (TL.toStrict . TL.unlines)
      <$> mapM (renderTextWithBrandingSem idpDetailsRemovedText . idpDetailsToMap) removedCerts
  idpDetailsRemovedHtmlRendered :: Text <-
    (TL.toStrict . TL.unlines)
      <$> mapM (renderHtmlWithBrandingSem idpDetailsRemovedHtml . idpDetailsToMap) removedCerts

  let replace =
        branding
          & Map.insert "team_id" ((toText . toUUID) tid)
          & Map.insert "user_id" (maybe "None" (toText . toUUID) uid)
          & Map.insert "old_idp_issuer" (maybe "None" (T.decodeUtf8 . serializeURIRef' . _fromIssuer) oldIssuer)
          & Map.insert "old_idp_endpoint" (maybe "None" (T.decodeUtf8 . serializeURIRef') oldEndpoint)
          & Map.insert "new_idp_issuer" (maybe "None" (T.decodeUtf8 . serializeURIRef' . _fromIssuer) newIssuer)
          & Map.insert "new_idp_endpoint" (maybe "None" (T.decodeUtf8 . serializeURIRef') newEndpoint)
          & Map.insert "idp_id" ((toText . fromIdPId) idPId)
      certificateDetailsHtml =
        (T.unlines . Imports.filter (not . T.null)) [idpDetailsAddedHtmlRendered, idpDetailsRemovedHtmlRendered]
      replaceHtml =
        replace
          & Map.insert "certificates_details" "CERTIFICATE_DETAILS"
      replaceText =
        replace
          & Map.insert "certificates_details" ((T.unlines . Imports.filter (not . T.null)) [idpDetailsAddedTextRendered, idpDetailsRemovedTextRendered])

  txt <- renderTextWithBrandingSem bodyText replaceText
  -- For HTML mails ${certificates_details} needs to be replaced in two steps:
  -- First we want to get rid of the variable. Second, we want to insert the
  -- certificates' HTML snippets directly to avoid quoting.
  html <-
    renderHtmlWithBrandingSem bodyHtml replaceHtml
      <&> TL.replace "CERTIFICATE_DETAILS" (TL.fromStrict certificateDetailsHtml)
  subj <- renderTextWithBrandingSem subject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          [ ("Subject", toStrict subj),
            ("X-Zeta-Purpose", "IdPConfigChange")
          ],
        mailParts = [[plainPart txt, htmlPart html]]
      }
  where
    from = Address (Just senderName) (fromEmail sender)
    to = Address Nothing (fromEmail email)

    idpDetailsToMap :: CertDescription -> Map Text Text
    idpDetailsToMap d =
      empty @Text @Text
        & Map.insert "algorithm" (T.pack d.fingerprintAlgorithm)
        & Map.insert "fingerprint" (T.pack d.fingerprint)
        & Map.insert "subject" (T.pack d.subject)
        & Map.insert "issuer" (T.pack d.issuer)

-------------------------------------------------------------------------------
-- Meeting Emails

-- | Meeting email delivery is best-effort: a transport failure for one
-- recipient must neither fail the remaining recipients of the batch nor
-- escape the @POST /i/meetings/emails@ handler as an unhandled IO
-- exception. Warn-log and swallow.
sendMeetingMailBestEffort ::
  ( Member TinyLog r,
    Member (Final IO) r
  ) =>
  -- | Email kind for the log line (same label as 'logEmailRenderErrors').
  Text ->
  EmailAddress ->
  Sem (Polysemy.Error.Error SomeException : r) () ->
  Sem r ()
sendMeetingMailBestEffort kind recipient action =
  errorToIOFinal @SomeException (fromExceptionSem @SomeException action) >>= \case
    Left e ->
      Log.warn $
        msg (val "Meeting email delivery failed")
          . field "email_kind" (val (T.encodeUtf8 kind))
          . field "recipient" (val (T.encodeUtf8 (fromEmail recipient)))
          . field "error" (val (T.encodeUtf8 (T.pack (displayException e))))
    Right () -> pure ()

sendMeetingInvitationMailImpl ::
  (Member EmailSending r, Member TinyLog r, Member (Final IO) r) =>
  Localised MeetingTemplates ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  EmailAddress ->
  -- | Display name of the user who added the recipient; 'Nothing' means the
  -- creator.
  Maybe Text ->
  Text ->
  EmailAddress ->
  Meeting ->
  Maybe Locale ->
  Sem r ()
sendMeetingInvitationMailImpl meetingTemplates branding replyTo email inviterName hostName hostEmail meeting mLocale = do
  let kind = "meeting invitation email"
      tpls = snd $ forLocale mLocale meetingTemplates
  mail <- logEmailRenderErrors kind $ renderMeetingInvitationEmail email hostName hostEmail meeting tpls.meetingInvitationEmail tpls.meetingHostClause branding replyTo inviterName
  sendMeetingMailBestEffort kind email (sendMail mail)

sendMeetingUpdateMailImpl ::
  (Member EmailSending r, Member TinyLog r, Member (Final IO) r) =>
  Localised MeetingTemplates ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  EmailAddress ->
  Text ->
  EmailAddress ->
  Meeting ->
  Text ->
  Maybe PreviousMeeting ->
  Maybe Locale ->
  Sem r ()
sendMeetingUpdateMailImpl meetingTemplates branding replyTo email hostName hostEmail meeting changeSummary previous mLocale = do
  let kind = "meeting update email"
      -- A locale whose update email predates the change blocks gets the
      -- default locale's, which shows the updated/previous values.
      localized = snd (forLocale mLocale meetingTemplates)
      ts =
        if localized.meetingUpdateHasBlocks
          then localized
          else snd (locDefault meetingTemplates)
  mail <- logEmailRenderErrors kind $ renderMeetingUpdateEmail email hostName hostEmail meeting changeSummary previous ts.meetingUpdateEmail ts.meetingUpdateBlocks branding replyTo
  sendMeetingMailBestEffort kind email (sendMail mail)

sendMeetingCancelMailImpl ::
  (Member EmailSending r, Member TinyLog r, Member (Final IO) r) =>
  Localised MeetingTemplates ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  EmailAddress ->
  Text ->
  EmailAddress ->
  Meeting ->
  Maybe Locale ->
  Sem r ()
sendMeetingCancelMailImpl meetingTemplates branding replyTo email hostName hostEmail meeting mLocale = do
  let kind = "meeting cancellation email"
      tpl = meetingCancelEmail . snd $ forLocale mLocale meetingTemplates
  mail <- logEmailRenderErrors kind $ renderMeetingCancelEmail email hostName hostEmail meeting tpl branding replyTo
  sendMeetingMailBestEffort kind email (sendMail mail)

-- | What differs between two emails about the same meeting.
data MeetingEmailContext = MeetingEmailContext
  { -- | Display name and verified address of the meeting creator.
    ctxHost :: !(Text, EmailAddress),
    -- | Display name of the member who added the recipients when it is not
    -- the creator; 'Nothing' means the creator.
    ctxInviter :: !(Maybe Text),
    -- | Lines describing changes other than title and times.
    ctxChangeSummary :: !Text,
    -- | The meeting before the update, when its title or times changed.
    ctxPrevious :: !(Maybe PreviousMeeting),
    -- | Rendered @${host_clause}@: the localised host clause when the inviter
    -- is not the host, empty otherwise.
    ctxHostClause :: !Text
  }

-- | Context of an email from the host with nothing else to tell.
baseMeetingEmailContext :: (Text, EmailAddress) -> MeetingEmailContext
baseMeetingEmailContext host =
  MeetingEmailContext
    { ctxHost = host,
      ctxInviter = Nothing,
      ctxChangeSummary = "",
      ctxPrevious = Nothing,
      ctxHostClause = ""
    }

-- | Replacement map shared by all meeting emails. Branding keys
-- (brand_*/support/legal/misuse/copyright) come from the branding map itself;
-- @join_url@ is rendered from the mandatory @link@ field. @ics_url@ is a @cid:@
-- reference to the @text/calendar@ part attached to the same mail.
meetingEmailReplace :: Meeting -> MeetingEmailContext -> Map Text Text
meetingEmailReplace meeting MeetingEmailContext {..} =
  brandingPlaceholders
    -- meeting_title and host_name flow into the Subject header: strip
    -- CR/LF so they cannot inject headers. The change summary keeps its line
    -- breaks (one change per line); it never reaches a header.
    & Map.insert "meeting_title" (noCrLf (fromRange meeting.title))
    & Map.insert "host_name" (noCrLf hostName)
    & Map.insert "host_email" (fromEmail hostEmail)
    & Map.insert "inviter_name" (noCrLf (fromMaybe hostName ctxInviter))
    & Map.insert "inviter_email_part" (maybe ("(" <> fromEmail hostEmail <> ") ") (const "") ctxInviter)
    -- A translated clause wrapped over several lines stays one line.
    & Map.insert "host_clause" (T.map (\c -> if c == '\r' || c == '\n' then ' ' else c) ctxHostClause)
    & Map.insert "change_summary" (T.filter (/= '\r') ctxChangeSummary)
    & Map.insert "join_url" (httpsUrlToText meeting.link)
    & Map.insert "ics_url" icsCidUrl
    & (`Map.union` foldMap previousPlaceholders ctxPrevious)
  where
    (hostName, hostEmail) = ctxHost
    noCrLf = T.filter (\c -> c /= '\r' && c /= '\n')
    (date, timeRange, zone) = meetingSlot meeting.tzid meeting.startTime meeting.endTime
    brandingPlaceholders =
      Map.fromList
        [ ("start_date", date),
          ("time_range", timeRange),
          ("start_time", T.pack (formatTime defaultTimeLocale "%-I:%M %p" (zoned meeting.tzid meeting.startTime))),
          ("end_time", T.pack (formatTime defaultTimeLocale "%-I:%M %p" (zoned meeting.tzid meeting.endTime))),
          ("timezone_short", zone)
        ]
    previousPlaceholders PreviousMeeting {..} =
      let (pDate, pTimeRange, pZone) = meetingSlot previousTzid previousStartTime previousEndTime
       in Map.fromList
            [ ("previous_start_date", pDate),
              ("previous_time_range", pTimeRange),
              ("previous_timezone_short", pZone),
              ("previous_title", noCrLf (fromRange previousTitle))
            ]

    zoned tzid t = utcToZonedTime (timeZoneForUTCTime (timeZoneTZ tzid) t) t

    -- \| (date, time range, zone abbreviation) of a meeting slot in its time
    -- zone, in the format of the email designs: @Tuesday, Sep. 12, 2025@,
    -- @10:20 – 11:00 PM@ (the start keeps its meridiem when it differs from
    -- the end's). English names are used for all locales (deterministic
    -- rendering); localizing formatted dates is a known limitation.
    meetingSlot :: TimeZone -> UTCTime -> UTCTime -> (Text, Text, Text)
    meetingSlot tzid start end =
      ( T.pack (formatTime defaultTimeLocale "%A, %b. %-d, %Y" zonedStart),
        T.pack (formatTime defaultTimeLocale "%-I:%M" zonedStart)
          <> startMeridiem
          <> " – "
          <> T.pack (formatTime defaultTimeLocale "%-I:%M %p" zonedEnd),
        T.pack (timeZoneName (timeZoneForUTCTime (timeZoneTZ tzid) start))
      )
      where
        zonedStart = zoned tzid start
        zonedEnd = zoned tzid end
        startMeridiem
          | formatTime defaultTimeLocale "%p" zonedStart == formatTime defaultTimeLocale "%p" zonedEnd = ""
          | otherwise = " " <> T.pack (formatTime defaultTimeLocale "%p" zonedStart)

renderMeetingEmail ::
  (Member (Output Text) r) =>
  -- | recipient
  EmailAddress ->
  Meeting ->
  MeetingEmailContext ->
  -- | X-Zeta-Purpose header value
  Text ->
  -- | ICS method for the attached calendar part
  IcsMethod ->
  MeetingEmailTemplate ->
  -- | Blocks for the @${update_blocks}@ placeholder ('Nothing' for the
  -- other email kinds).
  Maybe MeetingUpdateBlocks ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  Sem r Mail
renderMeetingEmail email meeting ctx purpose icsMethod MeetingEmailTemplate {..} mBlocks branding replyTo = do
  let replace = meetingEmailReplace meeting ctx `Map.union` branding
  (txtBlocks, htmlBlocks) <- renderUpdateBlocks meeting mBlocks ctx replace
  txt <- renderTextWithBrandingSem meetingEmailBodyText (Map.insert "update_blocks" (toStrict txtBlocks) replace)
  html <- renderHtmlWithBrandingSemRaw ["update_blocks"] meetingEmailBodyHtml (Map.insert "update_blocks" (toStrict htmlBlocks) replace)
  subj <- renderTextWithBrandingSem meetingEmailSubject replace
  pure
    (emptyMail from)
      { mailTo = [to],
        mailHeaders =
          maybe [] (\rt -> [("Reply-To", fromEmail rt)]) replyTo
            ++ [ ("Subject", toStrict subj),
                 ("X-Zeta-Purpose", purpose)
               ],
        mailParts = [[plainPart txt, htmlPart html], [uncurry (icsAttachment icsMethod meeting) ctx.ctxHost email]]
      }
  where
    from = Address (Just meetingEmailSenderName) (fromEmail meetingEmailSender)
    to = Address Nothing (fromEmail email)

-- | The @${update_blocks}@ placeholder: one block per kind of change.
renderUpdateBlocks ::
  (Member (Output Text) r) =>
  Meeting ->
  Maybe MeetingUpdateBlocks ->
  MeetingEmailContext ->
  Map Text Text ->
  Sem r (TL.Text, TL.Text)
renderUpdateBlocks _ Nothing _ _ = pure ("", "")
renderUpdateBlocks meeting (Just MeetingUpdateBlocks {..}) MeetingEmailContext {..} replace = do
  let titleChanged = maybe False (\p -> p.previousTitle /= meeting.title) ctxPrevious
      timesChanged =
        maybe
          False
          (\p -> p.previousStartTime /= meeting.startTime || p.previousEndTime /= meeting.endTime)
          ctxPrevious
      selected =
        [updateBlockTime | timesChanged]
          <> [updateBlockName | titleChanged]
          <> [updateBlockSummary | not (T.null (T.strip ctxChangeSummary))]
  txt <- mapM (\b -> renderTextWithBrandingSem (blockText b) replace) selected
  html <- mapM (\b -> renderHtmlWithBrandingSemWith escapeHtmlLines (blockHtml b) replace) selected
  -- The fragments carry no trailing newline; end the text blocks on a line
  -- of their own so they do not run into the template's next line.
  pure $
    if List.null selected
      then ("", "")
      else (TL.intercalate "\n\n" txt <> "\n\n", TL.concat html)

renderMeetingInvitationEmail ::
  (Member (Output Text) r) =>
  -- | recipient
  EmailAddress ->
  -- | host name
  Text ->
  -- | host email
  EmailAddress ->
  Meeting ->
  MeetingEmailTemplate ->
  -- | Host clause, rendered into @${host_clause}@ when the inviter is not the
  -- host.
  MeetingBlockTemplate ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  -- | Display name of the user who added the recipient; 'Nothing' means the
  -- creator.
  Maybe Text ->
  Sem r Mail
renderMeetingInvitationEmail email hostName hostEmail meeting tpl hostClauseTpl branding replyTo inviterName = do
  let ctx = (baseMeetingEmailContext (hostName, hostEmail)) {ctxInviter = inviterName}
  -- Rendered from the text variant only and inserted as a plain value: the
  -- HTML template escapes it like any other placeholder (markup in the
  -- fragment's HTML variant is not used). Only trailing whitespace is
  -- dropped, as a leading space can be part of the translated clause.
  hostClause <- case inviterName of
    Nothing -> pure ""
    Just _ -> T.dropWhileEnd isSpace . toStrict <$> renderTextWithBrandingSem hostClauseTpl.blockText (meetingEmailReplace meeting ctx `Map.union` branding)
  renderMeetingEmail email meeting ctx {ctxHostClause = hostClause} "MeetingInvitation" IcsRequest tpl Nothing branding replyTo

renderMeetingUpdateEmail ::
  (Member (Output Text) r) =>
  -- | recipient
  EmailAddress ->
  -- | host name
  Text ->
  -- | host email
  EmailAddress ->
  Meeting ->
  -- | human-readable change summary
  Text ->
  -- | The meeting before the update, when its title or times changed.
  Maybe PreviousMeeting ->
  MeetingEmailTemplate ->
  MeetingUpdateBlocks ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  Sem r Mail
renderMeetingUpdateEmail email hostName hostEmail meeting changeSummary previous tpl blocks branding replyTo =
  renderMeetingEmail email meeting (baseMeetingEmailContext (hostName, hostEmail)) {ctxChangeSummary = changeSummary, ctxPrevious = previous} "MeetingUpdate" IcsRequest tpl (Just blocks) branding replyTo

renderMeetingCancelEmail ::
  (Member (Output Text) r) =>
  -- | recipient
  EmailAddress ->
  -- | host name
  Text ->
  -- | host email
  EmailAddress ->
  Meeting ->
  MeetingEmailTemplate ->
  Branding ->
  -- | Optional Reply-To address.
  Maybe EmailAddress ->
  Sem r Mail
renderMeetingCancelEmail email hostName hostEmail meeting tpl branding replyTo =
  renderMeetingEmail email meeting (baseMeetingEmailContext (hostName, hostEmail)) "MeetingCancellation" IcsCancel tpl Nothing branding replyTo

-------------------------------------------------------------------------------
-- MIME Conversions

-- | Construct a MIME 'Address' from the given display 'Name' and 'Email'
-- address that does not exceed 320 bytes in length when rendered for use
-- in SMTP, which is a safe limit for most mail servers (including those of
-- Amazon SES). The display name is only included if it fits within that
-- limit, otherwise it is dropped.
mkMimeAddress :: Name -> EmailAddress -> Address
mkMimeAddress name email =
  let addr = Address (Just (fromName name)) (fromEmail email)
   in if Text.compareLength (renderAddress addr) 320 == GT
        then Address Nothing (fromEmail email)
        else addr
