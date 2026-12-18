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

module Brig.Team.API
  ( servantAPI,
    getInvitationByEmail,
    getInvitationCode,
    suspendTeam,
    unsuspendTeam,
    createInvitationViaScim,
  )
where

import Brig.API.Error
import Brig.API.Handler
import Brig.API.User (createUserInviteViaScim)
import Brig.API.User qualified as API
import Brig.API.Util (logEmail, logInvitationCode)
import Brig.App as App
import Brig.Effects.UserPendingActivationStore (UserPendingActivationStore)
import Brig.Effects.UserPendingActivationStore qualified as UserPendingActivationStore
import Brig.Options qualified as Opt
import Brig.Template
import Control.Lens (view, (^.))
import Control.Monad.Trans.Except
import Data.ByteString.Conversion (toByteString)
import Data.Id
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Misc (Duration (..), unsafeParseDuration)
import Data.Qualified
import Data.Range
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy qualified as LT
import Data.Time.Clock (addUTCTime)
import Imports hiding (head)
import Network.Wai.Utilities hiding (Error, code, message)
import Polysemy
import Polysemy.Error
import Polysemy.Input (Input, input)
import Polysemy.Output (ignoreOutput)
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as Log
import Servant hiding (Handler, JSON, addHeader)
import System.Logger.Message as Log
import URI.ByteString (Absolute, URIRef, laxURIParserOptions, parseURI)
import Util.Logging (logFunction, logTeam)
import Wire.API.Error
import Wire.API.Error.Brig
import Wire.API.Routes.Internal.Brig (FoundInvitationCode (FoundInvitationCode))
import Wire.API.Routes.Internal.Galley.TeamsIntra qualified as Team
import Wire.API.Routes.Named
import Wire.API.Routes.Public.Brig (TeamsAPI)
import Wire.API.Team
import Wire.API.Team.Collaborator
import Wire.API.Team.Invitation
import Wire.API.Team.Invitation qualified as Public
import Wire.API.Team.Member (teamMembers)
import Wire.API.Team.Member qualified as Teams
import Wire.API.Team.Permission (Perm (AddTeamMember))
import Wire.API.Team.Size
import Wire.API.User hiding (fromEmail)
import Wire.AuthenticationSubsystem
import Wire.BlockListStore
import Wire.ClientStore (ClientStore)
import Wire.EmailSubsystem.Interpreter (renderInvitationUrl)
import Wire.Error
import Wire.Events (Events)
import Wire.GalleyAPIAccess (GalleyAPIAccess, ShowOrHideInvitationUrl (..))
import Wire.GalleyAPIAccess qualified as GalleyAPIAccess
import Wire.IndexedUserStore (IndexedUserStore, getTeamSize)
import Wire.InvitationStore (InvitationStore (..), PaginatedResult (..), StoredInvitation (..))
import Wire.InvitationStore qualified as Store
import Wire.NotificationSubsystem (NotificationSubsystem)
import Wire.PropertySubsystem (PropertySubsystem)
import Wire.Sem.Concurrency
import Wire.SparAPIAccess (SparAPIAccess)
import Wire.SparAPIAccess qualified as SparAPIAccess
import Wire.TeamCollaboratorsSubsystem
import Wire.TeamInvitationSubsystem
import Wire.TeamInvitationSubsystem.Interpreter (toInvitation)
import Wire.TeamSubsystem (TeamSubsystem)
import Wire.TeamSubsystem qualified as TeamSubsystem
import Wire.UserGroupSubsystem (UserGroupSubsystem)
import Wire.UserKeyStore
import Wire.UserStore
import Wire.UserSubsystem
import Wire.UserSubsystem.Error
import Wire.UserSubsystem.HandleBlacklist (isBlacklistedHandle)

servantAPI ::
  forall p r.
  ( Member GalleyAPIAccess r,
    Member TeamInvitationSubsystem r,
    Member UserSubsystem r,
    Member Store.InvitationStore r,
    Member TinyLog r,
    Member (Input InvitationUrlTemplates) r,
    Member (Input (Local ())) r,
    Member (Error UserSubsystemError) r,
    Member IndexedUserStore r,
    Member TeamCollaboratorsSubsystem r,
    Member TeamSubsystem r,
    Member SparAPIAccess r,
    Member (Embed App.HttpClientIO) r,
    Member NotificationSubsystem r,
    Member ClientStore r,
    Member PropertySubsystem r,
    Member UserGroupSubsystem r,
    Member Events r,
    Member AuthenticationSubsystem r,
    Member UserStore r,
    Member UserKeyStore r,
    Member (UserPendingActivationStore p) r
  ) =>
  ServerT TeamsAPI (Handler r)
servantAPI =
  Named @"send-team-invitation@v6" (\luid tid invreq -> lift . liftSem $ inviteUser luid tid invreq)
    :<|> Named @"send-team-invitation" (\luid tid invreq -> lift . liftSem $ inviteUser luid tid invreq)
    :<|> Named @"get-team-invitations" (\u t inv s -> lift . liftSem $ listInvitations u t inv s)
    :<|> Named @"get-team-invitation" (\u t inv -> lift . liftSem $ getInvitation u t inv)
    :<|> Named @"delete-team-invitation" (\u t inv -> lift . liftSem $ deleteInvitation u t inv)
    :<|> Named @"get-team-invitation-info" (lift . liftSem . getInvitationByCode)
    :<|> Named @"head-team-invitations" (lift . liftSem . headInvitationByEmail)
    :<|> Named @"get-team-size" (\uid tid -> lift . liftSem $ teamSizePublic uid tid)
    :<|> Named @"accept-team-invitation" (\luid req -> lift $ liftSem $ acceptTeamInvitation luid req.password req.code)
    :<|> Named @"add-team-collaborator" (\zuid tid (NewTeamCollaborator uid perms) -> lift . liftSem $ createTeamCollaborator zuid uid tid perms)
    :<|> Named @"get-team-collaborators" (\zuid tid -> lift . liftSem $ getAllTeamCollaborators zuid tid)

teamSizePublic ::
  ( Member (Error UserSubsystemError) r,
    Member IndexedUserStore r,
    Member TeamSubsystem r
  ) =>
  UserId ->
  TeamId ->
  Sem r TeamSize
teamSizePublic uid tid = do
  -- limit this to team admins to reduce risk of involuntary DOS attacks
  ensurePermissions uid tid [AddTeamMember]
  getTeamSize tid

getInvitationCode ::
  ( Member Store.InvitationStore r,
    Member (Error UserSubsystemError) r
  ) =>
  TeamId ->
  InvitationId ->
  Sem r FoundInvitationCode
getInvitationCode t r = do
  inv <- Store.lookupInvitation t r
  maybe (throw UserSubsystemInvalidInvitationCode) (pure . FoundInvitationCode . (.code)) inv

data CreateInvitationInviter = CreateInvitationInviter
  { inviterUid :: UserId,
    inviterEmail :: EmailAddress
  }
  deriving (Eq, Show)

createInvitationViaScim ::
  ( Member BlockListStore r,
    Member UserKeyStore r,
    Member UserStore r,
    Member InvitationStore r,
    Member (UserPendingActivationStore p) r,
    Member TinyLog r,
    Member TeamInvitationSubsystem r,
    Member (Input (Local ())) r,
    Member UserSubsystem r
  ) =>
  TeamId ->
  NewUserScimInvitation ->
  Handler r User
createInvitationViaScim tid newUser@(NewUserScimInvitation _tid uid@(Id (Id -> invId)) _eid loc name email role handle) = do
  when (any isBlacklistedHandle handle) $ throwStd $ errorToWai @'InvalidHandle
  env <- ask
  let inviteeRole = role
      fromEmail = env.emailSender
      invreq =
        InvitationRequest
          { locale = loc,
            role = Nothing, -- (unused, it's in the type for 'createInvitationV5')
            inviteeName = Just name,
            inviteeEmail = email,
            allowExisting = True
          }

      context =
        logFunction "Brig.Team.API.createInvitationViaScim"
          . logTeam tid
          . logEmail email

  -- Create the account (and claim the handle) before the invitation mail goes out, so a
  -- lost handle race has no side effects.  If the invitation fails afterwards, the inactive
  -- account is removed by the pending-activation cleanup.
  --
  -- Reserve the email first, so a concurrent SCIM invitation with another externalId but the
  -- same email gets 409 without side effects.
  claimExpiresAt <- do
    ttl <- asks (.settings.teamInvitationTimeout)
    now <- liftIO =<< asks (.currentTime)
    -- A paused SCIM request may hold the claim without having written
    -- the invitation yet. Give it a few extra hours before cleanup
    -- can free the email for another request.
    let grace = realToFrac (unsafeParseDuration "72h").duration
        absolute = addUTCTime grace (addUTCTime (realToFrac ttl) now)
    pure absolute
  reserved <- lift . liftSem $ Store.reserveScimInvitation tid email invId claimExpiresAt
  unless reserved $ throwStd scimInvitationEmailTaken
  -- 'createUserInviteViaScim' only throws before an account exists (validation, lost handle
  -- claim), so the email can be released.
  user <-
    createUserInviteViaScim newUser `catchE` \e -> do
      lift . liftSem $ Store.cancelScimInvitation tid email invId
      throwE e
  localNothing <- lift . liftSem $ qualifyLocal' Nothing
  void $
    logInvitationRequest context $
      lift $
        liftSem $
          internalCreateInvitation tid (Just invId) inviteeRole localNothing fromEmail invreq
  -- Index the pending account only once its invitation exists, otherwise a concurrent
  -- manual invitation would classify it as expired and delete it.
  lift . liftSem $ Store.insertPendingScimUser tid email uid
  lift . liftSem $ Store.completeScimInvitation tid email invId
  pure user

logInvitationRequest :: (Member TinyLog r) => (Msg -> Msg) -> (Handler r) (Invitation, InvitationCode) -> Handler r (Invitation, InvitationCode)
logInvitationRequest context action =
  flip mapExceptT action \action' -> do
    eith <- action'
    case eith of
      Left err' -> do
        liftSem $
          Log.warn $
            context
              . Log.msg @Text
                ( "Failed to create invitation, label: "
                    <> (LT.toStrict . errorLabel) err'
                )
        pure (Left err')
      Right result@(_, code) -> liftSem do
        Log.info $ (context . logInvitationCode code) . Log.msg @Text "Successfully created invitation"
        pure (Right result)

deleteInvitation ::
  forall p r.
  ( Member InvitationStore r,
    Member (Error UserSubsystemError) r,
    Member TeamSubsystem r,
    Member SparAPIAccess r,
    Member TinyLog r,
    Member (Embed App.HttpClientIO) r,
    Member NotificationSubsystem r,
    Member ClientStore r,
    Member PropertySubsystem r,
    Member UserGroupSubsystem r,
    Member Events r,
    Member AuthenticationSubsystem r,
    Member UserSubsystem r,
    Member UserStore r,
    Member UserKeyStore r,
    Member (UserPendingActivationStore p) r,
    Member (Input (Local ())) r
  ) =>
  UserId ->
  TeamId ->
  InvitationId ->
  Sem r ()
deleteInvitation uid tid iid = do
  ensurePermissions uid tid [AddTeamMember]
  mInvitation <- Store.lookupInvitation tid iid
  let scimUid = invitationIdToUserId iid
  mUser <- getAccountNoFilter =<< qualifyLocal' scimUid
  for_ mUser $ \user ->
    for_ (userEmail user) $ \email -> do
      pendingScimUsers <- Store.lookupPendingScimUsers tid email
      let invitationMatches = maybe True (\inv -> inv.email == email) mInvitation
      when
        ( userId user == scimUid
            && user.userTeam == Just tid
            && user.userManagedBy == ManagedByScim
            && user.userStatus == PendingInvitation
            && invitationMatches
            && scimUid `elem` pendingScimUsers
        )
        $ do
          -- Remove Spar's external-id mapping before deleting the Brig account.
          -- Otherwise a SCIM retry still sees the old external ID as owned.
          SparAPIAccess.deleteScimUser tid scimUid
          UserPendingActivationStore.remove scimUid
          -- Use the same complete deletion logic as the asynchronous user
          -- deletion worker, but run it synchronously before the invitation is
          -- removed so a replacement SCIM invitation can be created safely.
          API.deleteAccount user
  Store.deleteInvitation tid iid

listInvitations ::
  forall r.
  ( Member GalleyAPIAccess r,
    Member TinyLog r,
    Member InvitationStore r,
    Member (Input InvitationUrlTemplates) r,
    Member (Input (Local ())) r,
    Member UserSubsystem r,
    Member (Error UserSubsystemError) r,
    Member TeamSubsystem r
  ) =>
  UserId ->
  TeamId ->
  Maybe InvitationId ->
  Maybe (Range 1 500 Int32) ->
  Sem r Public.InvitationList
listInvitations uid tid startingId mSize = do
  ensurePermissions uid tid [AddTeamMember]
  showInvitationUrl <- GalleyAPIAccess.getExposeInvitationURLsToTeamAdmin tid
  let toInvitations is = mapM (toInvitationHack showInvitationUrl) is
  Store.lookupInvitationsPaginated mSize tid startingId >>= \case
    PaginatedResultHasMore storedInvs -> do
      invs <- toInvitations storedInvs
      pure $ InvitationList invs True
    PaginatedResult storedInvs -> do
      invs <- toInvitations storedInvs
      pure $ InvitationList invs False
  where
    -- To create the correct team invitation URL, we need to detect whether the invited account already exists.
    -- Optimization: if url is not to be shown, do not check for existing personal user.
    toInvitationHack :: ShowOrHideInvitationUrl -> StoredInvitation -> Sem r Invitation
    toInvitationHack HideInvitationUrl si =
      toInvitation "" HideInvitationUrl si -- isPersonalUserMigration is always ignored here
    toInvitationHack ShowInvitationUrl si = do
      isPersonalUserMigration <- isPersonalUser (mkEmailKey si.email)
      template <-
        if isPersonalUserMigration
          then (.personalUser) <$> input @InvitationUrlTemplates
          else (.newUser) <$> input @InvitationUrlTemplates
      url <- ignoreOutput $ renderInvitationUrl template tid si.code
      toInvitation url ShowInvitationUrl si

mkInviteUrl ::
  forall r.
  ( Member TinyLog r,
    Member (Input InvitationUrlTemplates) r
  ) =>
  ShowOrHideInvitationUrl ->
  TeamId ->
  InvitationCode ->
  Sem r (Maybe (URIRef Absolute))
mkInviteUrl HideInvitationUrl _ _ = pure Nothing
mkInviteUrl ShowInvitationUrl team c = do
  template <- (.newUser) <$> input
  url <- ignoreOutput $ renderInvitationUrl template team c
  parseHttpsUrl url
  where
    parseHttpsUrl :: Text -> Sem r (Maybe (URIRef Absolute))
    parseHttpsUrl url =
      either (\e -> Nothing <$ logError url e) (pure . Just) $
        parseURI laxURIParserOptions (encodeUtf8 url)

    logError url e =
      Log.err $
        Log.msg @Text "Unable to create invitation url. Please check configuration."
          . Log.field "url" url
          . Log.field "error" (show e)

getInvitation ::
  ( Member GalleyAPIAccess r,
    Member InvitationStore r,
    Member TinyLog r,
    Member (Input InvitationUrlTemplates) r,
    Member (Error UserSubsystemError) r,
    Member TeamSubsystem r
  ) =>
  UserId ->
  TeamId ->
  InvitationId ->
  Sem r (Maybe Public.Invitation)
getInvitation uid tid iid = do
  ensurePermissions uid tid [AddTeamMember]
  invitationM <- Store.lookupInvitation tid iid
  case invitationM of
    Nothing -> pure Nothing
    Just invitation -> do
      showInvitationUrl <- GalleyAPIAccess.getExposeInvitationURLsToTeamAdmin tid
      maybeUrl <- mkInviteUrl showInvitationUrl tid invitation.code
      pure $ Just (Store.invitationFromStored maybeUrl invitation)

isPersonalUser :: (Member UserSubsystem r, Member (Input (Local ())) r) => EmailKey -> Sem r Bool
isPersonalUser uke = do
  mAccount <- getLocalUserAccountByUserKey =<< qualifyLocal' uke
  pure $ case mAccount of
    -- this can e.g. happen if the key is claimed but the account is not yet created
    Nothing -> False
    Just account -> account.userStatus == Active && isNothing account.userTeam

getInvitationByCode ::
  forall r.
  ( Member Store.InvitationStore r,
    Member (Error UserSubsystemError) r,
    Member UserSubsystem r,
    Member (Input (Local ())) r
  ) =>
  InvitationCode ->
  Sem r Public.InvitationUserView
getInvitationByCode c = do
  storedInv <-
    Store.lookupInvitationByCode c
      >>= note UserSubsystemInvalidInvitationCode
  let inv = Store.invitationFromStored Nothing storedInv
  mInviterEmail <-
    isPersonalUser (mkEmailKey inv.inviteeEmail) >>= \case
      False -> pure Nothing
      True -> maybe (pure Nothing) (qualifyLocal' >=> getUserEmail) inv.createdBy
  pure $ InvitationUserView {invitation = inv, inviterEmail = mInviterEmail}

headInvitationByEmail ::
  (Member InvitationStore r, Member TinyLog r) =>
  EmailAddress ->
  Sem r Public.HeadInvitationByEmailResult
headInvitationByEmail email =
  Store.lookupInvitationsByEmail email >>= \case
    [] -> pure Public.InvitationByEmailNotFound
    [_code] -> pure Public.InvitationByEmail
    (_ : _ : _) -> do
      Log.info $
        Log.msg (Log.val "team_invitation_email: multiple pending invites from different teams for the same email")
          . Log.field "email" (show email)
      pure Public.InvitationByEmailMoreThanOne

-- | FUTUREWORK: Refactor so that 'headInvitationByEmail' and
-- 'getInvitationByEmail' are almost the same thing.
getInvitationByEmail ::
  (Member Store.InvitationStore r) =>
  EmailAddress ->
  (Handler r) Public.Invitation
getInvitationByEmail email = do
  inv <- do
    invs <- lift . liftSem $ Store.lookupInvitationsByEmail email
    case invs of
      [] -> pure Nothing
      [inv] -> pure . Just $ inv
      (_ : _ : _) -> throwStd $ errorToWai @'ConflictingInvitations
  maybe (throwStd (notFound "Invitation not found")) (pure . Store.invitationFromStored Nothing) inv

suspendTeam ::
  ( Member (Concurrency 'Unsafe) r,
    Member GalleyAPIAccess r,
    Member UserSubsystem r,
    Member TeamSubsystem r,
    Member Events r,
    Member TinyLog r,
    Member InvitationStore r,
    Member AuthenticationSubsystem r,
    Member UserStore r
  ) =>
  TeamId ->
  (Handler r) NoContent
suspendTeam tid = do
  lift $ liftSem $ Log.info $ Log.msg (Log.val "Team suspended") ~~ Log.field "team" (toByteString tid)
  -- Update the status of all users from the given team
  changeTeamAccountStatuses tid Suspended
  lift . liftSem $ do
    Store.deleteAllTeamInvitations tid
    -- RPC to galley to change team status there
    GalleyAPIAccess.changeTeamStatus tid Team.Suspended Nothing
  pure NoContent

unsuspendTeam ::
  ( Member (Concurrency 'Unsafe) r,
    Member GalleyAPIAccess r,
    Member UserSubsystem r,
    Member TeamSubsystem r,
    Member Events r,
    Member AuthenticationSubsystem r,
    Member UserStore r
  ) =>
  TeamId ->
  (Handler r) NoContent
unsuspendTeam tid = do
  changeTeamAccountStatuses tid Active
  lift $ liftSem $ GalleyAPIAccess.changeTeamStatus tid Team.Active Nothing
  pure NoContent

-------------------------------------------------------------------------------
-- Internal

changeTeamAccountStatuses ::
  ( Member (Concurrency 'Unsafe) r,
    Member GalleyAPIAccess r,
    Member TeamSubsystem r,
    Member UserSubsystem r,
    Member Events r,
    Member AuthenticationSubsystem r,
    Member UserStore r
  ) =>
  TeamId ->
  AccountStatus ->
  (Handler r) ()
changeTeamAccountStatuses tid s = do
  team <- Team.tdTeam <$> lift (liftSem $ GalleyAPIAccess.getTeam tid)
  unless (team ^. teamBinding == Binding) $
    throwStd noBindingTeam
  uids <- toNonEmpty =<< lift (fmap (view Teams.userId) . view teamMembers <$> liftSem (TeamSubsystem.internalGetTeamMembersWithLimit tid Nothing))
  API.changeAccountStatus uids s !>> accountStatusError
  where
    toNonEmpty (x : xs) = pure $ x :| xs
    toNonEmpty [] = throwStd (notFound "Team not found or no members")
