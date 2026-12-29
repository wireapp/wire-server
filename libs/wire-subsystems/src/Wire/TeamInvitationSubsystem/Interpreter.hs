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

module Wire.TeamInvitationSubsystem.Interpreter where

import Control.Arrow ((&&&))
import Control.Error (MaybeT (..))
import Data.ByteString.Conversion (toByteString')
import Data.Domain
import Data.Id
import Data.Qualified
import Data.Set qualified as Set
import Data.Text.Ascii qualified as AsciiText
import Data.Text.Encoding qualified as Text
import Data.Time.Clock (UTCTime, addUTCTime)
import Imports
import Network.Wai.Utilities.Exception (displayExceptionNoBacktrace)
import Polysemy
import Polysemy.Error
import Polysemy.Input (Input, input, runInputConst)
import Polysemy.TinyLog
import System.Logger.Message as Log
import URI.ByteString
import Util.Logging
import Util.Timeout (Timeout (..))
import Wire.API.EnterpriseLogin
import Wire.API.Team.Invitation
import Wire.API.Team.Member as Teams
import Wire.API.Team.Permission
import Wire.API.Team.Role
import Wire.API.User
import Wire.Arbitrary
import Wire.EmailSubsystem
import Wire.EnterpriseLoginSubsystem
import Wire.GalleyAPIAccess hiding (AddTeamMember)
import Wire.GalleyAPIAccess qualified as GalleyAPIAccess
import Wire.InvitationStore (InvitationStore, StoredInvitation)
import Wire.InvitationStore qualified as Store
import Wire.Sem.Logger qualified as Log
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.Sem.Random (Random)
import Wire.Sem.Random qualified as Random
import Wire.StoredUser (StoredUser (email, managedBy, status, teamId))
import Wire.TeamInvitationSubsystem
import Wire.TeamInvitationSubsystem.Error
import Wire.TeamSubsystem
import Wire.UserKeyStore
import Wire.UserStore (UserStore)
import Wire.UserStore qualified as UserStore
import Wire.UserSubsystem (UserSubsystem, getAccountNoFilter, getLocalUserAccountByUserKey, getSelfProfile, isBlocked)

data TeamInvitationSubsystemConfig = TeamInvitationSubsystemConfig
  { maxTeamSize :: Word32,
    teamInvitationTimeout :: Timeout,
    blockedDomains :: HashSet Domain
  }
  deriving (Show, Generic)
  deriving (Arbitrary) via GenericUniform TeamInvitationSubsystemConfig

runTeamInvitationSubsystem ::
  ( Member (Error TeamInvitationSubsystemError) r,
    Member TinyLog r,
    Member GalleyAPIAccess r,
    Member UserSubsystem r,
    Member Random r,
    Member InvitationStore r,
    Member UserStore r,
    Member Now r,
    Member EmailSubsystem r,
    Member EnterpriseLoginSubsystem r,
    Member TeamSubsystem r,
    Member UserKeyStore r
  ) =>
  TeamInvitationSubsystemConfig ->
  (UserId -> UTCTime -> Sem r Bool -> Sem r Bool) ->
  InterpreterFor TeamInvitationSubsystem r
runTeamInvitationSubsystem cfg withPendingActivation = interpret $ \case
  InviteUser luid tid request -> runInputConst cfg $ inviteUserImpl luid tid request
  InternalCreateInvitation tid iid account handle role mbInviterUid inviterEmail invRequest -> do
    let createAccount expiresAt =
          raise $
            withPendingActivation
              (invitationIdToUserId iid)
              expiresAt
              ( maybe
                  (True <$ UserStore.createUser account Nothing)
                  (UserStore.createUserWithHandle account)
                  handle
              )
    runInputConst cfg $ createInvitation' tid (Just (iid, createAccount)) role mbInviterUid inviterEmail invRequest

data ScimInvitationState
  = ScimInvitationConflict
  | ScimInvitationExpired UserId
  | ScimInvitationStale UserId
  deriving (Eq, Show)

inviteUserImpl ::
  ( Member (Error TeamInvitationSubsystemError) r,
    Member GalleyAPIAccess r,
    Member UserSubsystem r,
    Member TinyLog r,
    Member Random r,
    Member InvitationStore r,
    Member (Input TeamInvitationSubsystemConfig) r,
    Member Now r,
    Member EmailSubsystem r,
    Member EnterpriseLoginSubsystem r,
    Member TeamSubsystem r,
    Member UserKeyStore r,
    Member UserStore r
  ) =>
  Local UserId ->
  TeamId ->
  InvitationRequest ->
  Sem r (Invitation, InvitationLocation)
inviteUserImpl luid tid request = do
  let inviteeRole = fromMaybe defaultRole request.role

  let inviteePerms = Teams.rolePermissions inviteeRole
  ensurePermissionToAddUser (tUnqualified luid) tid inviteePerms
  reconcileScimInvitation request.inviteeEmail

  inviterEmail <-
    note TeamInvitationNoEmail =<< runMaybeT do
      self <- MaybeT $ getSelfProfile luid
      MaybeT . pure . userEmail $ selfUser self

  let context =
        logFunction "Brig.Team.API.createInvitation"
          . logTeam tid
          . logEmail request.inviteeEmail

  (id &&& loc) . fst
    <$> logInvitationRequest
      context
      (createInvitation' tid Nothing inviteeRole (Just <$> luid) inviterEmail request)
  where
    loc :: Invitation -> InvitationLocation
    loc inv =
      InvitationLocation $ "/teams/" <> toByteString' tid <> "/invitations/" <> toByteString' inv.invitationId

    reconcileScimInvitation email = do
      pendingScimUsers <- Store.lookupPendingScimUsers tid email
      invitations <-
        if null pendingScimUsers
          then pure []
          else Store.lookupInvitationsByEmail email
      invitationStates <- traverse (classifyScimUser email invitations) pendingScimUsers

      for_ invitationStates $ \case
        ScimInvitationExpired uid -> cleanupExpiredScimUser email uid
        ScimInvitationStale uid -> Store.deletePendingScimUser tid email uid
        ScimInvitationConflict -> pure ()

      when (ScimInvitationConflict `elem` invitationStates) $
        throw TeamInvitationEmailTaken

    classifyScimUser requestedEmail invitations uid = do
      mStoredUser <- UserStore.getUser uid
      pure $ case mStoredUser of
        Nothing -> ScimInvitationStale uid
        Just storedUser
          | storedUser.teamId /= Just tid
              || storedUser.email /= Just requestedEmail
              || storedUser.managedBy /= Just ManagedByScim ->
              ScimInvitationStale uid
          | otherwise ->
              case storedUser.status of
                Just PendingInvitation ->
                  if (not (any (invitationIsLive uid) invitations))
                    then
                      -- Only a matching pending SCIM account can be cleaned
                      -- up when its invitation has expired.
                      ScimInvitationExpired uid
                    else
                      -- The SCIM invitation is still usable, so the existing
                      -- pending account must not be deleted or replaced.
                      ScimInvitationConflict
                _ ->
                  -- An active SCIM account must continue to block a manual
                  -- invitation, even if the index was not removed on activation.
                  ScimInvitationConflict

    invitationIsLive uid inv =
      inv.teamId == tid
        && invitationIdToUserId inv.invitationId == uid

    cleanupExpiredScimUser requestedEmail uid = do
      -- Delete the account synchronously so UserStore releases its handle before
      -- the manual invitation is created. Keep the index entry if deletion fails.
      mUser <- getAccountNoFilter (qualifyAs luid uid)
      case mUser of
        Nothing -> pure ()
        Just user -> do
          UserStore.deleteUser user
          deleteKeyForUser uid (mkEmailKey requestedEmail)
      Store.deletePendingScimUser tid requestedEmail uid

createInvitation' ::
  ( Member GalleyAPIAccess r,
    Member UserSubsystem r,
    Member InvitationStore r,
    Member TinyLog r,
    Member (Error TeamInvitationSubsystemError) r,
    Member Random r,
    Member (Input TeamInvitationSubsystemConfig) r,
    Member Now r,
    Member EmailSubsystem r,
    Member EnterpriseLoginSubsystem r,
    Member UserKeyStore r
  ) =>
  TeamId ->
  Maybe (InvitationId, UTCTime -> Sem r Bool) ->
  Role ->
  Local (Maybe UserId) ->
  EmailAddress ->
  InvitationRequest ->
  Sem r (Invitation, InvitationCode)
createInvitation' tid scimAccount inviteeRole mbInviterUid inviterEmail invRequest = do
  let email = invRequest.inviteeEmail
  let uke = qualifyAs mbInviterUid $ mkEmailKey email
  blacklistedEm <- isBlocked email
  when blacklistedEm $
    throw TeamInvitationBlacklistedEmail

  guardBlockedDomainEmail email

  mEmailOwner <- getLocalUserAccountByUserKey uke
  invitationFlow <- case mEmailOwner of
    Nothing -> pure InviteNewUser
    Just user
      | invRequest.allowExisting
          && user.userStatus == Active
          && isNothing user.userTeam ->
          pure InviteExistingUser
      | user.userStatus == Deleted -> do
          -- user key is present but the user is deleted
          -- repair inconsistency here, and allow invitation to proceed
          deleteKeyForUser (qUnqualified user.userQualifiedId) (tUnqualified uke)
          pure InviteNewUser
      | otherwise -> throw TeamInvitationEmailTaken
  guardEmailDomainRegistration invitationFlow tid email

  maxSize <- maxTeamSize <$> input
  pending <- Store.countInvitations tid
  when (fromIntegral pending >= maxSize) $
    throw TooManyTeamInvitations

  showInvitationUrl <- GalleyAPIAccess.getExposeInvitationURLsToTeamAdmin tid

  do
    iid <- maybe (Id <$> Random.uuid) (pure . fst) scimAccount
    now <- Now.get
    timeout <- teamInvitationTimeout <$> input
    code <- mkInvitationCode
    let expiresAt = addUTCTime (realToFrac timeout) now
        -- A paused SCIM request may hold the claim without having written the
        -- invitation yet. Give it 72 extra hours to resume before cleanup can
        -- free the email for another request.
        claimExpiresAt = addUTCTime (72 * 60 * 60) expiresAt
    for_ scimAccount $ \(_, createAccount) -> do
      reserved <- Store.reserveScimInvitation tid email iid claimExpiresAt
      unless reserved $ throw ScimInvitationEmailTaken
      -- Spread the cleanup of SCIM users provisioned in bulk over up
      -- to a day, so `pendingActivationCleanup` does not delete them
      -- in one burst (WPB-30768).  This only delays the cleanup; the
      -- invitation itself still expires at `expiresAt`.  If TTL is
      -- less than 20 (eg. in integration tests), the upper bound of
      -- for the jitter is less than 24h proportionally.
      jitterFraction <- (/ 1_000_000) . fromInteger <$> Random.nDigitNumber 6
      let cleanupJitter = jitterFraction * min (24 * 60 * 60) (0.05 * realToFrac timeout)
      created <- createAccount (addUTCTime cleanupJitter expiresAt)
      unless created $ do
        Store.cancelScimInvitation tid email iid
        throw ScimInvitationHandleTaken
    newInv <-
      let insertInv =
            Store.MkInsertInvitation
              { invitationId = iid,
                teamId = tid,
                role = inviteeRole,
                createdAt = now,
                createdBy = tUnqualified mbInviterUid,
                inviteeEmail = email,
                inviteeName = invRequest.inviteeName,
                code = code
              }
       in Store.insertInvitation insertInv timeout

    let sendOp = case invitationFlow of
          InviteExistingUser -> sendTeamInvitationMailPersonalUser
          InviteNewUser ->
            -- NB: this is not guarded by the `validateSAMLEmails` feature, so auto-activation
            -- is not supported here.
            sendTeamInvitationMail

    invitationUrl <- sendOp email tid inviterEmail code invRequest.locale
    inv <- toInvitation invitationUrl showInvitationUrl newInv
    pure (inv, code)
  where
    guardBlockedDomainEmail ::
      ( Member (Input TeamInvitationSubsystemConfig) r,
        Member (Error TeamInvitationSubsystemError) r
      ) =>
      EmailAddress ->
      Sem r ()
    guardBlockedDomainEmail email = do
      domain <- either (const (throw TeamInvitationInvalidEmail)) pure $ emailDomain email
      blocked <- blockedDomains <$> input
      when (domain `elem` blocked) $
        throw TeamInvitationBlockedDomain

mkInvitationCode :: (Member Random r) => Sem r InvitationCode
mkInvitationCode = InvitationCode . AsciiText.encodeBase64Url <$> Random.bytes 24

-- | brig used to not store the role, so for migration we allow this to be empty and fill in the
-- default here.
toInvitation ::
  forall r.
  (Member TinyLog r) =>
  Text ->
  ShowOrHideInvitationUrl ->
  StoredInvitation ->
  Sem r Invitation
toInvitation urlText showUrl storedInv = do
  url <-
    case showUrl of
      HideInvitationUrl -> pure Nothing
      ShowInvitationUrl -> parseHttpsUrl urlText
  pure $
    Invitation
      { team = storedInv.teamId,
        role = fromMaybe defaultRole storedInv.role,
        invitationId = storedInv.invitationId,
        createdAt = storedInv.createdAt,
        createdBy = storedInv.createdBy,
        inviteeEmail = storedInv.email,
        inviteeName = storedInv.name,
        inviteeUrl = url
      }
  where
    parseHttpsUrl :: Text -> Sem r (Maybe (URIRef Absolute))
    parseHttpsUrl url =
      either (\e -> Nothing <$ logError url e) (pure . Just) $
        parseURI laxURIParserOptions (Text.encodeUtf8 url)

    logError url e =
      Log.err $
        Log.msg @Text "Unable to create invitation url. Please check configuration."
          . Log.field "url" url
          . Log.field "error" (show e)

logInvitationRequest ::
  (Member TinyLog r, Member (Error TeamInvitationSubsystemError) r) =>
  (Msg -> Msg) ->
  Sem (Error TeamInvitationSubsystemError : r) (Invitation, InvitationCode) ->
  Sem r (Invitation, InvitationCode)
logInvitationRequest context action =
  runError action >>= \case
    Left e -> do
      Log.warn $
        msg @String ("Failed to create invitation: " <> displayExceptionNoBacktrace e)
          . context
      throw e
    Right res@(_, code) -> do
      Log.info $
        msg @ByteString "Successfully created invitation"
          . context
          . logInvitationCode code
      pure res

-- | Privilege escalation detection (make sure no `RoleMember` user creates a `RoleOwner`).
--
-- There is some code duplication with 'Wire.ConversationSubsystem.Teams.ensureNotElevated'.
ensurePermissionToAddUser ::
  ( Member (Error TeamInvitationSubsystemError) r,
    Member TeamSubsystem r
  ) =>
  UserId ->
  TeamId ->
  Permissions ->
  Sem r ()
ensurePermissionToAddUser u t inviteePerms = do
  minviter <- internalGetTeamMember u t
  unless (check minviter) $
    throw TeamInvitationInsufficientTeamPermissions
  where
    check :: Maybe TeamMember -> Bool
    check (Just inviter) =
      hasPermission inviter AddTeamMember
        && all (mayGrantPermission inviter) (Set.toList (inviteePerms.self))
    check Nothing = False

logInvitationCode :: InvitationCode -> (Msg -> Msg)
logInvitationCode code = field "invitation_code" (AsciiText.toText $ fromInvitationCode code)

guardEmailDomainRegistration ::
  forall r.
  ( Member EnterpriseLoginSubsystem r,
    Member (Error TeamInvitationSubsystemError) r
  ) =>
  InvitationFlow ->
  TeamId ->
  EmailAddress ->
  Sem r ()
guardEmailDomainRegistration invitationFlow tid email = do
  domain <- mapError (const TeamInvitationInvalidEmail) $ fromEither $ emailDomain email
  mReg <- getDomainRegistration domain
  for_ mReg $ \reg -> do
    -- Check if domain has certain restrictions
    case reg.domainRedirect of
      None -> pure ()
      Locked -> pure ()
      SSO _ -> pure ()
      Backend _ _ ->
        -- The 'teamInvite' attribute for this should be 'NotAllowed', so we
        -- don't have to check here.
        pure ()
      PreAuthorized -> pure ()
      NoRegistration -> case invitationFlow of
        InviteExistingUser -> throw TeamInvitationNotAllowedForEmail
        InviteNewUser -> pure () -- https://wearezeta.atlassian.net/wiki/spaces/ENGINEERIN/pages/1587118249/Use+case+initiate+invitation+flow?focusedCommentId=1672839248

    -- team-invitation is set to not-allowed or team:{team id} for any team ID that is not
    -- the team of the inviter
    case reg.teamInvite of
      Allowed -> pure ()
      NotAllowed -> throw TeamInvitationNotAllowedForEmail
      Team allowedTid ->
        if allowedTid == tid
          then pure ()
          else throw TeamInvitationNotAllowedForEmail

data InvitationFlow = InviteExistingUser | InviteNewUser
  deriving (Show, Eq, Generic)
  deriving (Arbitrary) via GenericUniform InvitationFlow
