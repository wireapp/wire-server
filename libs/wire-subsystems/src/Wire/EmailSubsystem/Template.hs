{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE StrictData #-}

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

module Wire.EmailSubsystem.Template where

import Control.Exception
import Data.Aeson (FromJSON)
import Data.ByteString qualified as BS
import Data.Map qualified as Map
import Data.Text (pack, unpack)
import Data.Text qualified as DT
import Data.Text.Encoding qualified as T
import Data.Text.Lazy qualified as Lazy
import Data.Text.Template
import HTMLEntities.Text qualified as HTML
import Imports hiding (readFile)
import Polysemy
import Polysemy.Output
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as Log
import System.IO.Error (isDoesNotExistError)
import System.Logger (field, msg, val)
import Wire.API.Locale
import Wire.API.User.EmailAddress (EmailAddress)
import Wire.EmailSubsystem.Templates.Meeting
import Wire.EmailSubsystem.Templates.Team
import Wire.EmailSubsystem.Templates.User

-- | Lookup a localised item from a 'Localised' structure.
forLocale ::
  -- | 'Just' the preferred locale or 'Nothing' for
  -- the default locale.
  Maybe Locale ->
  -- | The 'Localised' structure.
  Localised a ->
  -- | Pair of the effectively chosen locale and the
  -- associated value.
  (Locale, a)
forLocale pref t = case pref of
  Just l -> fromMaybe (locDefault t) (select l)
  Nothing -> locDefault t
  where
    select l =
      let l' = l {lCountry = Nothing}
          loc = Map.lookup l (locOther t)
          lan = Map.lookup l' (locOther t)
       in (l,) <$> loc <|> (l',) <$> lan

-- | See 'genTemplateBranding'.
type TemplateBranding = Text -> Text

-- | Flattened branding placeholders keyed by variable name, as consumed by
-- 'renderTextWithBrandingSem' / 'renderHtmlWithBrandingSem' and the
-- 'Wire.EmailSubsystem' interpreter.
type Branding = Map Text Text

-- | All template sets consumed by the 'Wire.EmailSubsystem' interpreter.
data EmailTemplates = EmailTemplates
  { userTemplates :: Localised UserTemplates,
    teamTemplates :: Localised TeamTemplates,
    meetingTemplates :: Localised MeetingTemplates
  }

-- | Localised templates.
data Localised a = Localised
  { locDefault :: (Locale, a),
    locOther :: (Map Locale a)
  }

-- | Uses a replace and a branding function, to replaces all placeholders from the
-- given template to produce a Text. To be used on plain text templates
renderTextWithBranding :: Template -> (Text -> Text) -> TemplateBranding -> Lazy.Text
renderTextWithBranding tpl replace branding = render tpl (replace . branding)

-- | Uses a replace and a branding function to replace all placeholders from the
-- given template to produce a Text. To be used on HTML templates
renderHtmlWithBranding :: Template -> (Text -> Text) -> TemplateBranding -> Lazy.Text
renderHtmlWithBranding tpl replace branding = render tpl (HTML.text . replace . branding)

renderHtmlWithBrandingSem :: (Member (Output Text) r) => Template -> Branding -> Sem r Lazy.Text
renderHtmlWithBrandingSem = renderWithBrandingSem (const HTML.text)

renderTextWithBrandingSem :: (Member (Output Text) r) => Template -> Branding -> Sem r Lazy.Text
renderTextWithBrandingSem = renderWithBrandingSem (\_ v -> v)

-- | Like 'renderHtmlWithBrandingSem', with a custom escaper for the
-- substituted values.
renderHtmlWithBrandingSemWith ::
  (Member (Output Text) r) => (Text -> Text) -> Template -> Branding -> Sem r Lazy.Text
renderHtmlWithBrandingSemWith = renderWithBrandingSem . const

-- | Like 'renderHtmlWithBrandingSem', but the listed placeholders are
-- inserted verbatim (already rendered HTML).
renderHtmlWithBrandingSemRaw ::
  (Member (Output Text) r) => [Text] -> Template -> Branding -> Sem r Lazy.Text
renderHtmlWithBrandingSemRaw rawKeys =
  renderWithBrandingSem \k v -> if k `elem` rawKeys then v else HTML.text v

-- | Escapes a value line by line for an HTML template, so that the line
-- breaks of multi-line values survive.
escapeHtmlLines :: Text -> Text
escapeHtmlLines = DT.intercalate "<br />" . map HTML.text . DT.splitOn "\n" . DT.filter (/= '\r')

-- If a template field is not declared, do not replace it and drop key to `Output` effect.  This way we catch all errors, not just the first, and the caller gets to decide what to do with the error.
renderWithBrandingSem :: (Member (Output Text) r) => (Text -> Text -> Text) -> Template -> Branding -> Sem r Lazy.Text
renderWithBrandingSem escape tpl replace = do
  let f x = case Map.lookup x replace of
        Just v -> pure v
        Nothing -> do
          output x
          pure x
  renderA tpl (\k -> escape k <$> f k)

logEmailRenderErrors :: (Member TinyLog r) => Text -> Sem (Output Text : r) a -> Sem r a
logEmailRenderErrors tplName =
  runOutputSem $
    ( \warn ->
        do
          Log.warn $
            msg (val "Email template rendering failure")
              . field "template_name" (val (T.encodeUtf8 tplName))
              . field "unreplaced_variable" (val (T.encodeUtf8 warn))
    )

readLocalesDir ::
  -- | Default locale.
  Locale ->
  -- | Base directory.
  FilePath ->
  -- | Template directory (user, provider, team)
  FilePath ->
  -- | Handler to load the templates for a locale.
  (FilePath -> IO a) ->
  IO (Localised a)
readLocalesDir defLocale base typ load = do
  def <- load (basePath defLocaleDir)
  Localised (defLocale, def) <$> do
    -- Ignore locales if no such directory exist for the locale
    ls <-
      filterM (doesDirectoryExist . basePath)
        . filter (/= defLocaleDir)
        =<< listDirectory base
    Map.fromList . zip (map readLocale ls) <$> mapM (load . basePath) ls
  where
    basePath :: FilePath -> FilePath
    basePath loc = base <> "/" <> loc <> "/" <> typ
    defLocaleDir :: FilePath
    defLocaleDir = unpack (locToText defLocale)
    readLocale :: FilePath -> Locale
    readLocale l =
      fromMaybe (error ("Invalid locale: " ++ show l)) $
        parseLocale (pack l)

readTemplateWithDefault ::
  FilePath ->
  Locale ->
  FilePath ->
  String ->
  FilePath ->
  IO Template
readTemplateWithDefault = readWithDefault readTemplate

readTemplate :: FilePath -> IO Template
readTemplate f = template <$> readText f

readFile :: FilePath -> IO Text
readFile f = T.decodeUtf8 <$> BS.readFile f

readTextWithDefault ::
  FilePath ->
  Locale ->
  FilePath ->
  String ->
  FilePath ->
  IO Text
readTextWithDefault = readWithDefault readText

readText :: FilePath -> IO Text
readText f =
  catchJust
    (\e -> if isDoesNotExistError e then Just () else Nothing)
    (readFile f)
    (\_ -> error $ "Missing file: '" ++ f)

readWithDefault ::
  (String -> IO a) ->
  FilePath ->
  Locale ->
  FilePath ->
  String ->
  FilePath ->
  IO a
readWithDefault readFn baseDir defLoc typ prefix name = do
  exists <- doesFileExist fileToLoad
  if exists
    then readFn fileToLoad
    else readFn fallback
  where
    fileToLoad = prefix <> "/" <> name
    fallback =
      baseDir
        <> "/"
        <> unpack (locToText defLoc)
        <> "/"
        <> typ
        <> "/"
        <> name

data TeamOpts = TeamOpts
  { -- | Team Invitation URL template
    tInvitationUrl :: !Text,
    -- | Existing User Invitation URL template
    tExistingUserInvitationUrl :: !Text,
    -- | Team Activation URL template
    tActivationUrl :: !Text,
    -- | Team Creator Welcome URL
    tCreatorWelcomeUrl :: !Text,
    -- | Team Member Welcome URL
    tMemberWelcomeUrl :: !Text
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

loadTeamTemplates :: TeamOpts -> FilePath -> Locale -> EmailAddress -> IO (Localised TeamTemplates)
loadTeamTemplates tOptions templatesDir defLocale sender = readLocalesDir defLocale templatesDir "team" $ \fp ->
  TeamTemplates
    <$> ( InvitationEmailTemplate tUrl
            <$> readTemplate' fp "email/invitation-subject.txt"
            <*> readTemplate' fp "email/invitation.txt"
            <*> readTemplate' fp "email/invitation.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( InvitationEmailTemplate tExistingUrl
            <$> readTemplate' fp "email/migration-subject.txt"
            <*> readTemplate' fp "email/migration.txt"
            <*> readTemplate' fp "email/migration.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( MemberWelcomeEmailTemplate (tMemberWelcomeUrl tOptions)
            <$> readTemplate' fp "email/new-member-welcome-subject.txt"
            <*> readTemplate' fp "email/new-member-welcome.txt"
            <*> readTemplate' fp "email/new-member-welcome.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( NewTeamOwnerWelcomeEmailTemplate (tCreatorWelcomeUrl tOptions)
            <$> readTemplate' fp "email/new-team-owner-welcome-subject.txt"
            <*> readTemplate' fp "email/new-team-owner-welcome.txt"
            <*> readTemplate' fp "email/new-team-owner-welcome.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( IdPConfigChangeEmailTemplate
            <$> readTemplate' fp "../partials/idp-certificate-added.html"
            <*> readTemplate' fp "../partials/idp-certificate-added.txt"
            <*> readTemplate' fp "../partials/idp-certificate-removed.html"
            <*> readTemplate' fp "../partials/idp-certificate-removed.txt"
            <*> readTemplate' fp "email/idp-config-change-subject.txt"
            <*> readTemplate' fp "email/idp-config-change.txt"
            <*> readTemplate' fp "email/idp-config-change.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
  where
    tUrl = template tOptions.tInvitationUrl
    tExistingUrl = template tOptions.tExistingUserInvitationUrl
    readTemplate' = readTemplateWithDefault templatesDir defLocale "team"
    readText' = readTextWithDefault templatesDir defLocale "team"

-- | Load the meeting templates of every locale.
--
-- Contract for template maintainers (wire-emails / Crowdin): a locale's
-- @meeting/email/update.txt@ must contain the literal @${update_blocks}@
-- placeholder to use the per-change update blocks. A locale whose update
-- template lacks it (e.g. a translation not regenerated yet) is not broken:
-- its update emails are rendered with the default locale instead (see
-- 'meetingUpdateHasBlocks').
loadMeetingTemplates :: FilePath -> Locale -> EmailAddress -> IO (Localised MeetingTemplates)
loadMeetingTemplates templatesDir defLocale sender = readLocalesDir defLocale templatesDir "meeting" $ \fp -> do
  hasBlocks <- DT.isInfixOf "${update_blocks}" <$> readText' fp "email/update.txt"
  MeetingTemplates
    <$> ( MeetingEmailTemplate
            <$> readTemplate' fp "email/invitation-subject.txt"
            <*> readTemplate' fp "email/invitation.txt"
            <*> readTemplate' fp "email/invitation.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( MeetingEmailTemplate
            <$> readTemplate' fp "email/update-subject.txt"
            <*> readTemplate' fp "email/update.txt"
            <*> readTemplate' fp "email/update.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( MeetingEmailTemplate
            <$> readTemplate' fp "email/cancel-subject.txt"
            <*> readTemplate' fp "email/cancel.txt"
            <*> readTemplate' fp "email/cancel.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( MeetingUpdateBlocks
            <$> block fp "../partials/meeting-update-time"
            <*> block fp "../partials/meeting-update-name"
            <*> block fp "../partials/meeting-update-summary"
        )
    <*> block fp "../partials/meeting-host-clause"
    <*> pure hasBlocks
  where
    readTemplate' = readTemplateWithDefault templatesDir defLocale "meeting"
    readText' = readTextWithDefault templatesDir defLocale "meeting"
    block fp name = MeetingBlockTemplate <$> readTemplate' fp (name <> ".html") <*> readTemplate' fp (name <> ".txt")

-- | URL templates needed to render the user email templates. These are plain
-- 'Text' 'Data.Text.Template.template' strings, mirroring the corresponding
-- Brig configuration fields; 'loadUserTemplates' turns them into 'Template's.
data UserTemplateOpts = UserTemplateOpts
  { -- | Activation URL template
    activationUrl :: !Text,
    -- | Team activation URL template
    teamActivationUrl :: !Text,
    -- | Password reset URL template
    passwordResetUrl :: !Text,
    -- | Deletion URL template
    deletionUrl :: !Text
  }
  deriving stock (Show, Generic)

loadUserTemplates :: UserTemplateOpts -> FilePath -> Locale -> EmailAddress -> IO (Localised UserTemplates)
loadUserTemplates opts templatesDir defLocale sender = readLocalesDir defLocale templatesDir "user" $ \fp ->
  UserTemplates
    <$> ( VerificationEmailTemplate activationUrl
            <$> readTemplate' fp "email/verification-subject.txt"
            <*> readTemplate' fp "email/verification.txt"
            <*> readTemplate' fp "email/verification.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( ActivationEmailTemplate activationUrl
            <$> readTemplate' fp "email/activation-subject.txt"
            <*> readTemplate' fp "email/activation.txt"
            <*> readTemplate' fp "email/activation.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( ActivationEmailTemplate activationUrl
            <$> readTemplate' fp "email/update-subject.txt"
            <*> readTemplate' fp "email/update.txt"
            <*> readTemplate' fp "email/update.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( TeamActivationEmailTemplate teamActivationUrl
            <$> readTemplate' fp "email/team-activation-subject.txt"
            <*> readTemplate' fp "email/team-activation.txt"
            <*> readTemplate' fp "email/team-activation.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( PasswordResetEmailTemplate passwordResetUrl
            <$> readTemplate' fp "email/password-reset-subject.txt"
            <*> readTemplate' fp "email/password-reset.txt"
            <*> readTemplate' fp "email/password-reset.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( DeletionEmailTemplate deletionUrl
            <$> readTemplate' fp "email/deletion-subject.txt"
            <*> readTemplate' fp "email/deletion.txt"
            <*> readTemplate' fp "email/deletion.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( NewClientEmailTemplate
            <$> readTemplate' fp "email/new-client-subject.txt"
            <*> readTemplate' fp "email/new-client.txt"
            <*> readTemplate' fp "email/new-client.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( SecondFactorVerificationEmailTemplate
            <$> readTemplate' fp "email/verification-login-subject.txt"
            <*> readTemplate' fp "email/verification-login.txt"
            <*> readTemplate' fp "email/verification-login.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( SecondFactorVerificationEmailTemplate
            <$> readTemplate' fp "email/verification-scim-token-subject.txt"
            <*> readTemplate' fp "email/verification-scim-token.txt"
            <*> readTemplate' fp "email/verification-scim-token.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
    <*> ( SecondFactorVerificationEmailTemplate
            <$> readTemplate' fp "email/verification-delete-team-subject.txt"
            <*> readTemplate' fp "email/verification-delete-team.txt"
            <*> readTemplate' fp "email/verification-delete-team.html"
            <*> pure sender
            <*> readText' fp "email/sender.txt"
        )
  where
    activationUrl = template opts.activationUrl
    teamActivationUrl = template opts.teamActivationUrl
    passwordResetUrl = template opts.passwordResetUrl
    deletionUrl = template opts.deletionUrl
    readTemplate' = readTemplateWithDefault templatesDir defLocale "user"
    readText' = readTextWithDefault templatesDir defLocale "user"
