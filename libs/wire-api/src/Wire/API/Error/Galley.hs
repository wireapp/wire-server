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
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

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

module Wire.API.Error.Galley
  ( GalleyError (..),
    OperationDenied,
    MLSProtocolError,
    mlsProtocolError,
    AuthenticationError (..),
    TeamFeatureError (..),
    MLSProposalFailure (..),
    NonFederatingBackends (..),
    UnreachableBackends (..),
    unreachableUsersToUnreachableBackends,
    UnreachableBackendsLegacy (..),
    GroupInfoDiagnostics (..),
    MLSOutOfSyncError (..),
    AdminlessConversation (..),
    MeetingError (..),
    InvalidTimesReason (..),
  )
where

import Control.Lens ((%~), (.~), (?~))
import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Aeson qualified as A
import Data.Containers.ListUtils
import Data.Domain
import Data.HashMap.Strict.InsOrd (singleton)
import Data.Id
import Data.Json.Util
import Data.OpenApi qualified as S
import Data.Proxy
import Data.Qualified
import Data.Schema
import Data.Singletons.TH (genSingletons)
import Data.Tagged
import GHC.TypeLits
import Imports
import Network.HTTP.Types.Status qualified as HTTP
import Network.Wai.Utilities.Error qualified as Wai
import Network.Wai.Utilities.JSONResponse
import Polysemy
import Polysemy.Error
import Prelude.Singletons (Show_)
import Servant.API.ContentTypes (JSON, contentType)
import Wire.API.Conversation.Role
import Wire.API.Error
import Wire.API.Error.Brig qualified as BrigError
import Wire.API.MLS.Credential
import Wire.API.MLS.Group
import Wire.API.MLS.SubConversation
import Wire.API.Routes.API
import Wire.API.Team.HardTruncationLimit
import Wire.API.Team.Permission
import Wire.API.Unreachable
import Wire.API.Util.Aeson (CustomEncoded (..))

data GalleyError
  = InvalidAction
  | InvalidTargetAccess
  | TeamNotFound
  | TeamMemberNotFound
  | NotATeamMember
  | NonBindingTeam
  | BroadcastLimitExceeded
  | UserBindingExists
  | NoAddToBinding
  | TooManyTeamMembers
  | TooManyTeamAdmins
  | RoleManagedByScim
  | -- FUTUREWORK: possibly make MissingPermission take a list of Perm
    MissingPermission (Maybe Perm)
  | ActionDenied Action
  | NotConnected
  | InvalidOperation
  | InvalidTarget
  | ConvNotFound
  | ConvAccessDenied
  | ConvInvalidProtocolTransition
  | HistoryNotSupported
  | -- MLS Errors
    MLSNotEnabled
  | MLSNonEmptyMemberList
  | MLSDuplicatePublicKey
  | MLSInvalidLeafNodeIndex
  | MLSUnsupportedMessage
  | MLSProposalNotFound
  | MLSUnsupportedProposal
  | MLSProtocolErrorTag
  | MLSClientMismatch
  | MLSStaleMessage
  | MLSCommitMissingReferences
  | MLSSelfRemovalNotAllowed
  | MLSGroupConversationMismatch
  | MLSClientSenderUserMismatch
  | MLSWelcomeMismatch
  | MLSMissingGroupInfo
  | MLSUnexpectedSenderClient
  | MLSSubConvUnsupportedConvType
  | MLSSubConvClientNotInParent
  | MLSMigrationCriteriaNotSatisfied
  | MLSFederatedOne2OneNotSupported
  | MLSFederatedResetNotSupported
  | GroupIdVersionNotSupported
  | -- | MLS and federation are incompatible with legalhold - this error is thrown if a user
    -- tries to create an MLS group while being under legalhold
    MLSLegalholdIncompatible
  | MLSIdentityMismatch
  | --
    NoBindingTeamMembers
  | NoBindingTeam
  | NotAOneMemberTeam
  | TooManyMembers
  | ConvMemberNotFound
  | GuestLinksDisabled
  | CodeNotFound
  | InvalidConversationPassword
  | InvalidMeetingPassword
  | CreateConversationCodeConflict
  | InvalidPermissions
  | InvalidTeamStatusUpdate
  | AccessDenied
  | CustomBackendNotFound
  | DeleteQueueFull
  | TeamSearchVisibilityNotEnabled
  | CannotEnableLegalHoldServiceLargeTeam
  | -- Legal hold Error
    -- FUTUREWORK: make LegalHoldError more static and documented
    MissingLegalholdConsent
  | MissingLegalholdConsentOldClients
  | NoUserLegalHoldConsent
  | LegalHoldNotEnabled
  | LegalHoldDisableUnimplemented
  | LegalHoldServiceInvalidKey
  | LegalHoldServiceBadResponse
  | UserLegalHoldAlreadyEnabled
  | LegalHoldServiceNotRegistered
  | LegalHoldCouldNotBlockConnections
  | UserLegalHoldIllegalOperation
  | TooManyTeamMembersOnTeamWithLegalhold
  | NoLegalHoldDeviceAllocated
  | UserLegalHoldNotPending
  | -- Team Member errors
    BulkGetMemberLimitExceeded
  | -- Team Notification errors
    InvalidTeamNotificationId
  | ChannelsNotEnabled
  | NotAnMlsConversation
  | MLSInvalidLeafNodeSignature
  | MeetingNotFound
  | CodeStoreNotFound
  | MLSHistoryClientConflict
  | MLSHistoryClientDuplication
  | CallInvitationsDisabled
  | TooManyCallGuests
  | InvalidCallGuestOperation
  | CallGuestForbidden
  deriving (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (CustomEncoded GalleyError)

instance S.ToSchema GalleyError

$(genSingletons [''GalleyError])

instance (Typeable (MapError e), KnownError (MapError e)) => IsSwaggerError (e :: GalleyError) where
  addToOpenApi = addStaticErrorToSwagger @(MapError e)

instance (KnownError (MapError e)) => APIError (Tagged (e :: GalleyError) ()) where
  toResponse _ = toResponse $ dynError @(MapError e)

-- | Convenience synonym for an operation denied error with an unspecified permission.
type OperationDenied = 'MissingPermission 'Nothing

-- | An MLS protocol error with associated text.
type MLSProtocolError = Tagged 'MLSProtocolErrorTag Text

-- | Create an MLS protocol error value.
mlsProtocolError :: Text -> MLSProtocolError
mlsProtocolError = Tagged

type family GalleyErrorEffect (e :: GalleyError) :: Effect where
  GalleyErrorEffect 'MLSProtocolErrorTag = Error MLSProtocolError
  GalleyErrorEffect e = ErrorS e

type instance ErrorEffect (e :: GalleyError) = GalleyErrorEffect e

type instance MapError 'InvalidAction = 'StaticError 400 "invalid-actions" "The specified actions are invalid"

type instance MapError 'InvalidTargetAccess = 'StaticError 403 "invalid-op" "Invalid target access"

type instance MapError 'TeamNotFound = 'StaticError 404 "no-team" "Team not found"

type instance MapError 'NonBindingTeam = 'StaticError 404 "non-binding-team" "Not a member of a binding team"

type instance MapError 'BroadcastLimitExceeded = 'StaticError 400 "too-many-users-to-broadcast" "Too many users to fan out the broadcast event to"

type instance MapError 'TeamMemberNotFound = 'StaticError 404 "no-team-member" "Team member not found"

type instance MapError 'NotATeamMember = 'StaticError 403 "no-team-member" "Requesting user is not a team member"

type instance MapError 'UserBindingExists = 'StaticError 403 "binding-exists" "User already bound to a different team"

type instance MapError 'NoAddToBinding = 'StaticError 403 "binding-team" "Cannot add users to binding teams, invite only"

type instance MapError 'TooManyTeamMembers = 'StaticError 403 "too-many-team-members" "Maximum number of members per team reached"

type instance MapError 'TooManyTeamAdmins = 'StaticError 403 "too-many-team-admins" "Maximum number of admins per team reached"

type instance MapError 'RoleManagedByScim = 'StaticError 403 "managed-by-scim" "Updating role is not allowed, because it is managed by SCIM"

type instance MapError ('MissingPermission mperm) = 'StaticError 403 "operation-denied" (MissingPermissionMessage mperm)

type instance MapError ('ActionDenied action) = 'StaticError 403 "action-denied" ("Insufficient authorization (missing " `AppendSymbol` ActionName action `AppendSymbol` ")")

type instance MapError 'NotConnected = 'StaticError 403 "not-connected" "Users are not connected"

type instance MapError 'InvalidOperation = 'StaticError 403 "invalid-op" "Invalid operation"

type instance MapError 'InvalidTarget = 'StaticError 403 "invalid-op" "Invalid target"

type instance MapError 'ConvNotFound = 'StaticError 404 "no-conversation" "Conversation not found"

type instance MapError 'ConvAccessDenied = 'StaticError 403 "access-denied" "Conversation access denied"

type instance MapError 'ConvInvalidProtocolTransition = 'StaticError 403 "invalid-protocol-transition" "Protocol transition is invalid"

type instance MapError 'HistoryNotSupported = 'StaticError 400 "history-not-supported" "Shared history is not supported on this conversation"

type instance MapError 'InvalidTeamNotificationId = 'StaticError 400 "invalid-notification-id" "Could not parse notification id (must be UUIDv1)."

type instance
  MapError 'MLSNotEnabled =
    'StaticError
      400
      "mls-not-enabled"
      "MLS is not configured on this backend. See docs.wire.com for instructions on how to enable it"

type instance MapError 'MLSNonEmptyMemberList = 'StaticError 400 "non-empty-member-list" "Attempting to add group members outside MLS"

type instance MapError 'MLSDuplicatePublicKey = 'StaticError 400 "mls-duplicate-public-key" "MLS public key for the given signature scheme already exists"

type instance MapError 'MLSInvalidLeafNodeIndex = 'StaticError 400 "mls-invalid-leaf-node-index" "A referenced leaf node index points to a blank or non-existing node"

type instance MapError 'MLSUnsupportedMessage = 'StaticError 422 "mls-unsupported-message" "Attempted to send a message with an unsupported combination of content type and wire format"

type instance MapError 'MLSProposalNotFound = 'StaticError 404 "mls-proposal-not-found" "A proposal referenced in a commit message could not be found"

type instance MapError 'MLSUnsupportedProposal = 'StaticError 422 "mls-unsupported-proposal" "Unsupported proposal type"

type instance MapError 'MLSProtocolErrorTag = MapError 'BrigError.MLSProtocolError

type instance MapError 'MLSClientMismatch = 'StaticError 409 "mls-client-mismatch" "A proposal of type Add or Remove does not apply to the full list of clients for a user"

type instance MapError 'MLSStaleMessage = 'StaticError 409 "mls-stale-message" "The conversation epoch in a message is too old"

type instance MapError 'MLSCommitMissingReferences = 'StaticError 400 "mls-commit-missing-references" "The commit is not referencing all pending proposals"

type instance MapError 'MLSSelfRemovalNotAllowed = 'StaticError 400 "mls-self-removal-not-allowed" "Self removal from group is not allowed"

type instance MapError 'MLSGroupConversationMismatch = 'StaticError 400 "mls-group-conversation-mismatch" "Conversation ID resolved from Group ID does not match submitted Conversation ID"

type instance MapError 'MLSClientSenderUserMismatch = 'StaticError 400 "mls-client-sender-user-mismatch" "User ID resolved from Client ID does not match message's sender user ID"

type instance MapError 'MLSWelcomeMismatch = 'StaticError 400 "mls-welcome-mismatch" "The list of targets of a welcome message does not match the list of new clients in a group"

type instance MapError 'MLSMissingGroupInfo = 'StaticError 404 "mls-missing-group-info" "The conversation has no group information"

type instance MapError 'MLSSubConvUnsupportedConvType = 'StaticError 403 "mls-subconv-unsupported-convtype" "MLS subconversations are only supported for regular conversations"

type instance MapError 'MLSSubConvClientNotInParent = 'StaticError 403 "mls-subconv-join-parent-missing" "MLS client cannot join the subconversation because it is not member of the parent conversation"

type instance MapError 'MLSMigrationCriteriaNotSatisfied = 'StaticError 400 "mls-migration-criteria-not-satisfied" "The migration criteria for mixed to MLS protocol transition are not satisfied for this conversation"

type instance MapError 'MLSFederatedOne2OneNotSupported = 'StaticError 400 "mls-federated-one2one-not-supported" "Federated One2One MLS conversations are only supported in API version >= 6"

type instance MapError 'MLSFederatedResetNotSupported = 'StaticError 400 "mls-federated-reset-not-supported" "Reset is not supported by the owning backend of the conversation"

type instance MapError 'GroupIdVersionNotSupported = 'StaticError 400 "mls-group-id-not-supported" "The group ID version of the conversation is not supported by one of the federated backends"

type instance MapError MLSLegalholdIncompatible = 'StaticError 409 "mls-legal-hold-not-allowed" "A user who is under legal-hold may not participate in MLS conversations"

type instance MapError 'MLSIdentityMismatch = 'StaticError 403 "mls-identity-mismatch" "Leaf node signature key does not match the client's key"

type instance MapError 'NoBindingTeamMembers = 'StaticError 403 "non-binding-team-members" "Both users must be members of the same binding team"

type instance MapError 'NoBindingTeam = 'StaticError 403 "no-binding-team" "Operation allowed only on binding teams"

type instance MapError 'NotAOneMemberTeam = 'StaticError 403 "not-one-member-team" "Can only delete teams with a single member"

type instance MapError 'TooManyMembers = 'StaticError 403 "too-many-members" "Maximum number of members per conversation reached"

type instance MapError 'ConvMemberNotFound = 'StaticError 404 "no-conversation-member" "Conversation member not found"

type instance MapError 'GuestLinksDisabled = 'StaticError 409 "guest-links-disabled" "The guest link feature is disabled and all guest links have been revoked"

type instance MapError 'CodeNotFound = 'StaticError 404 "no-conversation-code" "Conversation code not found"

type instance MapError 'InvalidConversationPassword = 'StaticError 403 "invalid-conversation-password" "Invalid conversation password"

type instance MapError 'InvalidMeetingPassword = 'StaticError 403 "invalid-meeting-password" "Invalid meeting password"

type instance MapError 'CreateConversationCodeConflict = 'StaticError 409 "create-conv-code-conflict" "Conversation code already exists with a different password setting than the requested one."

type instance MapError 'InvalidPermissions = 'StaticError 403 "invalid-permissions" "The specified permissions are invalid"

type instance MapError 'InvalidTeamStatusUpdate = 'StaticError 403 "invalid-team-status-update" "Cannot use this endpoint to update the team to the given status."

type instance MapError 'AccessDenied = 'StaticError 403 "access-denied" "You do not have permission to access this resource"

type instance MapError 'CustomBackendNotFound = 'StaticError 404 "custom-backend-not-found" "Custom backend not found"

type instance MapError 'DeleteQueueFull = 'StaticError 503 "queue-full" "The delete queue is full; no further delete requests can be processed at the moment"

type instance MapError 'TeamSearchVisibilityNotEnabled = 'StaticError 403 "team-search-visibility-not-enabled" "Custom search is not available for this team"

type instance MapError 'CannotEnableLegalHoldServiceLargeTeam = 'StaticError 403 "too-large-team-for-legalhold" "Cannot enable legalhold on large teams (reason: for removing LH from team, we need to iterate over all members, which is only supported for teams with less than 2k members)"

-- We need this to document possible (operation denied) errors in the servant routes.
type family MissingPermissionMessage (a :: Maybe Perm) :: Symbol where
  MissingPermissionMessage ('Just p) = "Insufficient permissions (missing " `AppendSymbol` Show_ p `AppendSymbol` ")"
  MissingPermissionMessage 'Nothing = "Insufficient permissions"

--------------------------------------------------------------------------------
-- Legal hold Errors

type instance MapError 'TooManyTeamMembersOnTeamWithLegalhold = 'StaticError 403 "too-many-members-for-legalhold" "cannot add more members to team when legalhold service is enabled."

type instance MapError 'LegalHoldServiceInvalidKey = 'StaticError 400 "legalhold-invalid-key" "legal hold service pubkey is invalid"

type instance MapError 'MissingLegalholdConsent = 'StaticError 403 "missing-legalhold-consent" "Failed to connect to a user or to invite a user to a group because somebody is under legalhold and somebody else has not granted consent"

type instance MapError 'MissingLegalholdConsentOldClients = 'StaticError 403 "missing-legalhold-consent-old-clients" "Failed to connect to a user or to invite a user to a group because somebody is under legalhold and somebody else has old clients that do not support legalhold's UI requirements"

type instance MapError 'LegalHoldServiceNotRegistered = 'StaticError 400 "legalhold-not-registered" "legal hold service has not been registered for this team"

type instance MapError 'LegalHoldServiceBadResponse = 'StaticError 400 "legalhold-status-bad" "legal hold service: invalid response"

type instance MapError 'LegalHoldNotEnabled = 'StaticError 403 "legalhold-not-enabled" "legal hold is not enabled for this team"

type instance MapError 'LegalHoldDisableUnimplemented = 'StaticError 403 "legalhold-disable-unimplemented" "legal hold cannot be disabled for whitelisted teams"

type instance MapError 'UserLegalHoldAlreadyEnabled = 'StaticError 409 "legalhold-already-enabled" "legal hold is already enabled for this user"

type instance MapError 'NoUserLegalHoldConsent = 'StaticError 409 "legalhold-no-consent" "user has not given consent to using legal hold"

type instance MapError 'UserLegalHoldIllegalOperation = 'StaticError 500 "legalhold-illegal-op" "internal server error: inconsistent change of user's legalhold state"

type instance MapError 'UserLegalHoldNotPending = 'StaticError 412 "legalhold-not-pending" "legal hold cannot be approved without being in a pending state"

type instance MapError 'NoLegalHoldDeviceAllocated = 'StaticError 404 "legalhold-no-device-allocated" "no legal hold device is registered for this user. POST /teams/:tid/legalhold/:uid/ to start the flow."

type instance MapError 'LegalHoldCouldNotBlockConnections = 'StaticError 500 "legalhold-internal" "legal hold service: could not block connections when resolving policy conflicts."

type instance MapError 'ChannelsNotEnabled = 'StaticError 403 "channels-not-enabled" "The channels feature is not enabled for this team"

type instance MapError 'NotAnMlsConversation = 'StaticError 403 "not-mls-conversation" "This operation requires an MLS conversation"

type instance MapError 'MLSInvalidLeafNodeSignature = 'StaticError 400 "mls-invalid-leaf-node-signature" "Invalid leaf node signature"

type instance MapError 'MLSHistoryClientConflict = 'StaticError 400 "mls-history-client-conflict" "History sharing settings of the conversation are conflicting with this request"

type instance MapError 'MLSHistoryClientDuplication = 'StaticError 400 "mls-history-client-duplication" "An MLS group can have at most one history client"

type instance MapError 'CallInvitationsDisabled = 'StaticError 403 "call-invitations-disabled" "Call invitations are not enabled for this user"

type instance MapError 'TooManyCallGuests = 'StaticError 409 "too-many-call-guests" "Maximum number of call guests reached"

type instance MapError 'InvalidCallGuestOperation = 'StaticError 400 "invalid-call-guest-op" "Invalid call guest operation"

type instance MapError 'CallGuestForbidden = 'StaticError 403 "call-guest-forbidden" "Call guests are not allowed to perform this operation"

--------------------------------------------------------------------------------
-- Meeting errors

type instance MapError 'MeetingNotFound = 'StaticError 404 "meeting-not-found" "Meeting not found"

type instance MapError 'MeetingNotLicensed = MeetingNotLicensedStatic

type instance MapError 'LinkUnavailable = MeetingLinkErrorStatic

type instance ErrorEffect (e :: MeetingError) = Error MeetingError

instance (Typeable (MapError e), KnownError (MapError e)) => IsSwaggerError (e :: MeetingError) where
  addToOpenApi = addStaticErrorToSwagger @(MapError e)

type instance MapError 'CodeStoreNotFound = 'StaticError 404 "code-store-not-found" "Code store not found"

-- | Errors raised by the meetings subsystem, exposed at the API level via
-- @CanThrow 'MeetingError'@. Each constructor carries an explicit
-- code/label/message; 'InvalidTimes' additionally records which validation
-- failed.
data MeetingError
  = InvalidTimes InvalidTimesReason
  | EmptyUpdate
  | MeetingsFeatureDisabled
  | -- | No join link can be produced: the code store cannot hold meeting
    -- codes, or no join-link URI is configured for the user's domain.
    LinkUnavailable
  | MeetingNotLicensed
  | ManagedByCalendar
  | -- | The externally_managed_by / caller / externally_calendar_* field
    -- pairing is inconsistent (e.g. an externally-managed create by a caller
    -- that is not the calendar integration, or calendar fields on a
    -- wire-managed one).
    InvalidCalendarFields
  deriving stock (Eq, Show)

-- | The individual failure modes of meeting time validation.
data InvalidTimesReason
  = -- | The (effective) end time is not after the start time.
    EndBeforeStart
  | -- | The start time of a new meeting is too far in the past.
    StartTimeTooFarInPast
  | -- | An updated time is further in the past than the past-edit window allows.
    TimesBeyondPastEditWindow
  deriving stock (Eq, Show)

meetingErrorToDyn :: MeetingError -> DynError
meetingErrorToDyn = \case
  InvalidTimes EndBeforeStart ->
    DynError 403 "invalid-op" "Meeting end time must be after the start time"
  InvalidTimes StartTimeTooFarInPast ->
    DynError 403 "invalid-op" "Meeting start time is too far in the past"
  InvalidTimes TimesBeyondPastEditWindow ->
    DynError 403 "invalid-op" "Meeting times must not be set further into the past than the past-edit window allows"
  EmptyUpdate -> DynError 403 "invalid-op" "Meeting update must set at least one field"
  MeetingsFeatureDisabled -> DynError 403 "invalid-op" "The meetings feature is not enabled"
  LinkUnavailable ->
    DynError
      500
      "link-unavailable"
      "Cannot produce a meeting join link: the code store must run in postgresql or migration-to-postgresql mode and a join-link URI must be configured for the user's domain"
  MeetingNotLicensed -> DynError 403 "id-feature-error" "Meeting feature is not licensed on this backend or not enabled for the meeting's team"
  ManagedByCalendar -> dynError @ManagedByCalendarStatic
  InvalidCalendarFields ->
    DynError 400 "invalid-op" "Externally-managed meetings must be created and mutated by the calendar integration and carry externally_calendar_event_id and externally_calendar_id; wire-managed meetings must not set them, nor be touched by the calendar integration"

type instance ErrorEffect MeetingError = Error MeetingError

instance APIError MeetingError where
  toResponse = toResponse . meetingErrorToDyn

-- | The swagger documentation for 'MeetingError': one representative static
-- error (the runtime messages are more detailed but share code and label).
type MeetingErrorStatic = 'StaticError 403 "invalid-op" "Invalid meeting times, empty update, or meetings feature disabled"

type MeetingLinkErrorStatic = 'StaticError 500 "link-unavailable" "No join link can be produced for this meeting"

type MeetingNotLicensedStatic = 'StaticError 403 "id-feature-error" "Meeting feature is not licensed on this backend or not enabled for the meeting's team"

type ManagedByCalendarStatic = 'StaticError 403 "externally-managed-by-calendar" "This meeting is managed by an external calendar integration"

type InvalidCalendarFieldsStatic = 'StaticError 400 "invalid-op" "Externally-managed meetings require the calendar integration and calendar fields; wire-managed meetings must not set them"

instance IsSwaggerError MeetingError where
  addToOpenApi =
    addStaticErrorToSwagger @MeetingErrorStatic
      . addStaticErrorToSwagger @MeetingLinkErrorStatic
      . addStaticErrorToSwagger @MeetingNotLicensedStatic
      . addStaticErrorToSwagger @ManagedByCalendarStatic
      . addStaticErrorToSwagger @InvalidCalendarFieldsStatic

instance (Member (Error DynError) r) => ServerEffect (Error MeetingError) r where
  interpretServerEffect = mapError meetingErrorToDyn

--------------------------------------------------------------------------------
-- Team Member errors

type instance MapError 'BulkGetMemberLimitExceeded = 'StaticError 400 "too-many-uids" ("Can only process " `AppendSymbol` Show_ HardTruncationLimit `AppendSymbol` " user ids per request.")

--------------------------------------------------------------------------------
-- Authentication errors

data AuthenticationError
  = ReAuthFailed
  | VerificationCodeAuthFailed
  | VerificationCodeRequired
  | RateLimitExceeded
  deriving (Show)

type instance MapError 'ReAuthFailed = 'StaticError 403 "access-denied" "This operation requires reauthentication"

type instance MapError 'VerificationCodeAuthFailed = 'StaticError 403 "code-authentication-failed" "Code authentication failed"

type instance MapError 'VerificationCodeRequired = 'StaticError 403 "code-authentication-required" "Verification code required"

type instance MapError 'RateLimitExceeded = 'StaticError 429 "too-many-requests" "Please try again later."

instance IsSwaggerError AuthenticationError where
  addToOpenApi =
    addStaticErrorToSwagger @(MapError 'ReAuthFailed)
      . addStaticErrorToSwagger @(MapError 'VerificationCodeAuthFailed)
      . addStaticErrorToSwagger @(MapError 'VerificationCodeRequired)
      . addStaticErrorToSwagger @(MapError 'RateLimitExceeded)

type instance ErrorEffect AuthenticationError = Error AuthenticationError

authenticationErrorToDyn :: AuthenticationError -> DynError
authenticationErrorToDyn ReAuthFailed = dynError @(MapError 'ReAuthFailed)
authenticationErrorToDyn VerificationCodeAuthFailed = dynError @(MapError 'VerificationCodeAuthFailed)
authenticationErrorToDyn VerificationCodeRequired = dynError @(MapError 'VerificationCodeRequired)
authenticationErrorToDyn RateLimitExceeded = dynError @(MapError 'RateLimitExceeded)

instance (Member (Error DynError) r) => ServerEffect (Error AuthenticationError) r where
  interpretServerEffect = mapError authenticationErrorToDyn

--------------------------------------------------------------------------------
-- Team feature errors

data TeamFeatureError
  = AppLockInactivityTimeoutTooLow
  | LegalHoldFeatureFlagNotEnabled
  | LegalHoldWhitelistedOnly
  | DisableSsoNotImplemented
  | FeatureLocked
  | MLSProtocolMismatch
  | MLSE2EIDMissingCrlProxy
  | EmptyDownloadLocation
  | InvalidStatusUpdate
  | MeetingsPremiumNotLicensed
  | CallInvitationsNotLicensed

instance IsSwaggerError TeamFeatureError where
  -- Do not display in Swagger
  addToOpenApi = id

instance (Member (Error DynError) r) => ServerEffect (Error TeamFeatureError) r where
  interpretServerEffect = mapError $ \case
    AppLockInactivityTimeoutTooLow ->
      DynError
        400
        "inactivity-timeout-too-low"
        "Applock inactivity timeout must be at least 30 seconds"
    LegalHoldFeatureFlagNotEnabled -> DynError 403 "legalhold-not-enabled" "Legal hold is not enabled for this wire instance"
    LegalHoldWhitelistedOnly -> DynError 403 "legalhold-whitelisted-only" "Legal hold is enabled for teams via server config and cannot be changed here"
    DisableSsoNotImplemented ->
      DynError
        403
        "not-implemented"
        "The SSO feature flag is disabled by default.  It can only be enabled once for any team, never disabled.\n\
        \\n\
        \Rationale: there are two services in the backend that need to keep their status in sync: galley (teams),\n\
        \and spar (SSO).  Galley keeps track of team features.  If galley creates an idp, the feature flag is\n\
        \checked.  For authentication, spar avoids this expensive check and assumes that the idp can only have\n\
        \been created if the SSO is enabled.  This assumption does not hold any more if the switch is turned off\n\
        \again, so we do not support this.\n\
        \\n\
        \It is definitely feasible to change this.  If you have a use case, please contact customer support, or\n\
        \open an issue on https://github.com/wireapp/wire-server."
    FeatureLocked -> DynError 409 "feature-locked" "Feature config cannot be updated (e.g. because it is configured to be locked, or because you need to upgrade your plan)"
    MLSProtocolMismatch -> DynError 400 "mls-protocol-mismatch" "The default protocol needs to be part of the supported protocols"
    MLSE2EIDMissingCrlProxy -> DynError 400 "mls-e2eid-missing-crl-proxy" "The field 'crlProxy' is missing in the request payload"
    EmptyDownloadLocation -> DynError 400 "empty-download-location" "Download location cannot be empty"
    InvalidStatusUpdate -> DynError 400 "invalid-status-update" "Status must be enabled and lock status must be unlocked"
    MeetingsPremiumNotLicensed ->
      DynError 403 "id-feature-error" "Meetings premium configuration exceeds this backend's license"
    CallInvitationsNotLicensed ->
      DynError 403 "id-feature-error" "Call invitations are not licensed on this backend"

type instance ErrorEffect TeamFeatureError = Error TeamFeatureError

--------------------------------------------------------------------------------
-- Proposal failure

data MLSProposalFailure = MLSProposalFailure
  { pfInner :: JSONResponse
  }

type instance ErrorEffect MLSProposalFailure = Error MLSProposalFailure

-- Proposal failures are only reported generically in Swagger
instance IsSwaggerError MLSProposalFailure where
  addToOpenApi = S.allOperations . S.description %~ Just . (<> desc) . fold
    where
      desc =
        "\n\n**Note**: this endpoint can execute proposals, and therefore \
        \return all possible errors associated with adding or removing members to \
        \a conversation, in addition to the ones listed below. See the documentation of [POST \
        \/conversations/{cnv}/members/v2](#/default/post_conversations__cnv__members_v2) \
        \and [POST \
        \/conversations/{cnv_domain}/{cnv}/members/{usr_domain}/{usr}](#/default/delete_conversations__cnv_domain___cnv__members__usr_domain___usr_) \
        \for more details on the possible error responses of each type of \
        \proposal."

instance (Member (Error JSONResponse) r) => ServerEffect (Error MLSProposalFailure) r where
  interpretServerEffect = mapError pfInner

--------------------------------------------------------------------------------
-- Non-federating backends

-- | This is returned when adding members to the conversation is not possible
-- because the backends involved do not form a fully connected graph.
data NonFederatingBackends = NonFederatingBackends Domain Domain
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema NonFederatingBackends

instance APIError NonFederatingBackends where
  toResponse e =
    JSONResponse
      { status = nonFederatingBackendsStatus,
        value = toJSON e,
        headers = []
      }

nonFederatingBackendsStatus :: HTTP.Status
nonFederatingBackendsStatus = HTTP.status409

nonFederatingBackendsToList :: NonFederatingBackends -> [Domain]
nonFederatingBackendsToList (NonFederatingBackends a b) = [a, b]

nonFederatingBackendsFromList :: (MonadFail m) => [Domain] -> m NonFederatingBackends
nonFederatingBackendsFromList [a, b] = pure (NonFederatingBackends a b)
nonFederatingBackendsFromList domains =
  fail $
    "Expected 2 backends, found " <> show (length domains)

instance ToSchema NonFederatingBackends where
  schema =
    object $
      withParser
        (nonFederatingBackendsToList .= field "non_federating_backends" (array schema))
        nonFederatingBackendsFromList

instance IsSwaggerError NonFederatingBackends where
  addToOpenApi =
    addErrorResponseToSwagger (HTTP.statusCode nonFederatingBackendsStatus) $
      mempty
        & S.description .~ "Adding members to the conversation is not possible because the backends involved do not form a fully connected graph"
        & S.content .~ singleton mediaType mediaTypeObject
    where
      mediaType = contentType $ Proxy @JSON
      mediaTypeObject =
        mempty
          & S.schema ?~ S.Inline (S.toSchema (Proxy @NonFederatingBackends))

type instance ErrorEffect NonFederatingBackends = Error NonFederatingBackends

instance (Member (Error JSONResponse) r) => ServerEffect (Error NonFederatingBackends) r where
  interpretServerEffect = mapError toResponse

--------------------------------------------------------------------------------
-- Unreachable backends

-- | This is returned when adding members to the conversation is not possible
-- because the backends involved do not form a fully connected graph.
data UnreachableBackends = UnreachableBackends {backends :: [Domain]}
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema UnreachableBackends

instance APIError UnreachableBackends where
  toResponse e =
    JSONResponse
      { status = unreachableBackendsStatus,
        value = toJSON e,
        headers = []
      }

unreachableBackendsStatus :: HTTP.Status
unreachableBackendsStatus = HTTP.mkStatus 533 "Unreachable backends"

instance ToSchema UnreachableBackends where
  schema =
    object $
      UnreachableBackends
        <$> (.backends) .= field "unreachable_backends" (array schema)

instance IsSwaggerError UnreachableBackends where
  addToOpenApi =
    addErrorResponseToSwagger (HTTP.statusCode unreachableBackendsStatus) $
      mempty
        & S.description .~ "Some domains are unreachable"
        -- Defaulting this to JSON, as openapi3 needs something to map a schema against.
        -- This _should_ be overridden with the actual media types once we are at the
        -- point of rendering out the schemas for MultiVerb.
        -- Check the instance of `S.HasOpenApi (MultiVerb method (cs :: [Type]) as r)`
        & S.content .~ singleton mediaType mediaTypeObject
    where
      mediaType = contentType $ Proxy @JSON
      mediaTypeObject = mempty & S.schema ?~ S.Inline (S.toSchema (Proxy @UnreachableBackends))

type instance ErrorEffect UnreachableBackends = Error UnreachableBackends

instance (Member (Error JSONResponse) r) => ServerEffect (Error UnreachableBackends) r where
  interpretServerEffect = mapError toResponse

unreachableUsersToUnreachableBackends :: UnreachableUsers -> UnreachableBackends
unreachableUsersToUnreachableBackends =
  UnreachableBackends
    . nubOrd
    . map qDomain
    . toList
    . unreachableUsers

-- | A newtype wrapper to preserve backward compatibility of the error response
-- for older versions.
newtype UnreachableBackendsLegacy = UnreachableBackendsLegacy UnreachableBackends
  deriving (IsSwaggerError)

instance APIError UnreachableBackendsLegacy where
  toResponse _ =
    toResponse $
      Wai.mkError
        unreachableBackendsStatus
        "federation-connection-refused"
        "Some backends are unreachable"

type instance ErrorEffect UnreachableBackendsLegacy = Error UnreachableBackendsLegacy

instance (Member (Error JSONResponse) r) => ServerEffect (Error UnreachableBackendsLegacy) r where
  interpretServerEffect = mapError toResponse

--------------------------------------------------------------------------------
-- Group info diagnostics

data GroupInfoDiagnostics = GroupInfoDiagnostics
  { commit :: ByteString,
    groupInfo :: ByteString,
    groupId :: GroupId,
    clients :: [(Int, GroupMember)],
    convId :: ConvOrSubConvId,
    domain :: Domain
  }
  deriving (Eq, Show, Generic)
  deriving (S.ToSchema, FromJSON, ToJSON) via Schema GroupInfoDiagnostics

groupInfoDiagnosticsStatus :: HTTP.Status
groupInfoDiagnosticsStatus = HTTP.status400

instance APIError GroupInfoDiagnostics where
  toResponse e =
    JSONResponse
      { status = groupInfoDiagnosticsStatus,
        value = toJSON e,
        headers = []
      }

indexedClientSchema :: ValueSchema NamedSwaggerDoc (Int, GroupMember)
indexedClientSchema =
  object $
    (,)
      <$> fst .= field "index" schema
      <*> snd .= field "client" schema

instance ToSchema GroupInfoDiagnostics where
  schema =
    object $
      GroupInfoDiagnostics
        <$> (.commit) .= field "commit" base64Schema
        <*> (.groupInfo) .= field "group_info" base64Schema
        <*> (.groupId) .= field "group_id" schema
        <*> (.clients) .= field "clients" (array indexedClientSchema)
        <*> (.convId) .= convOrSubConvIdObjectSchema
        <*> (.domain) .= field "domain" schema
        <* const (400 :: Int) .= field "code" schema
        <* const ("inconsistent-group-state" :: Text) .= field "label" schema
        <* const ("Submitted group info is inconsistent with the backend group state" :: Text) .= field "message" schema

instance IsSwaggerError GroupInfoDiagnostics where
  addToOpenApi =
    addErrorResponseToSwagger (HTTP.statusCode groupInfoDiagnosticsStatus) $
      mempty
        & S.description .~ "Submitted group info is inconsistent with the backend group state (label `inconsistent-group-state`)"
        & S.content .~ singleton mediaType mediaTypeObject
    where
      mediaType = contentType $ Proxy @JSON
      mediaTypeObject = mempty & S.schema ?~ S.Inline (S.toSchema (Proxy @GroupInfoDiagnostics))

type instance ErrorEffect GroupInfoDiagnostics = Error GroupInfoDiagnostics

instance (Member (Error JSONResponse) r) => ServerEffect (Error GroupInfoDiagnostics) r where
  interpretServerEffect = mapError toResponse

--------------------------------------------------------------------------------
-- MLSOutOfSyncError

data MLSOutOfSyncError = MLSOutOfSyncError
  {missingUsers :: [Qualified UserId]}
  deriving (Eq, Show, Generic)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema MLSOutOfSyncError

mlsOutOfSyncErrorStatus :: HTTP.Status
mlsOutOfSyncErrorStatus = HTTP.status409

instance APIError MLSOutOfSyncError where
  toResponse e =
    JSONResponse
      { status = mlsOutOfSyncErrorStatus,
        value =
          A.object
            ( fold (schemaOut mlsOutOfSyncErrorObjectSchema e)
                <> [ "label" A..= ("mls-group-out-of-sync" :: Text),
                     "message" A..= ("Group is out of sync" :: Text),
                     "code" A..= HTTP.statusCode mlsOutOfSyncErrorStatus
                   ]
            ),
        headers = []
      }

mlsOutOfSyncErrorObjectSchema :: ObjectSchema SwaggerDoc MLSOutOfSyncError
mlsOutOfSyncErrorObjectSchema =
  MLSOutOfSyncError
    <$> (.missingUsers) .= field "missing_users" (array schema)

instance ToSchema MLSOutOfSyncError where
  schema = object mlsOutOfSyncErrorObjectSchema

instance IsSwaggerError MLSOutOfSyncError where
  addToOpenApi =
    addErrorResponseToSwagger (HTTP.statusCode mlsOutOfSyncErrorStatus) $
      mempty
        & S.description .~ "Group is out of sync"
        & S.content .~ singleton mediaType mediaTypeObject
    where
      mediaType = contentType $ Proxy @JSON
      mediaTypeObject = mempty & S.schema ?~ S.Inline (S.toSchema (Proxy @MLSOutOfSyncError))

type instance ErrorEffect MLSOutOfSyncError = Error MLSOutOfSyncError

instance (Member (Error JSONResponse) r) => ServerEffect (Error MLSOutOfSyncError) r where
  interpretServerEffect = mapError toResponse

--------------------------------------------------------------------------------
-- AdminlessConversation

data AdminlessConversation = AdminlessConversation
  {eligibleMembers :: [Qualified UserId]}
  deriving (Eq, Show, Generic)
  deriving (FromJSON, ToJSON, S.ToSchema) via Schema AdminlessConversation

instance APIError AdminlessConversation where
  toResponse e =
    JSONResponse
      { status = HTTP.status403,
        value =
          A.object
            ( fold (schemaOut adminlessConversationObjectSchema e)
                <> [ "label" A..= ("adminless-conversation" :: Text),
                     "message" A..= ("The conversation would be left without an admin" :: Text),
                     "code" A..= HTTP.statusCode HTTP.status403
                   ]
            ),
        headers = []
      }

adminlessConversationObjectSchema :: ObjectSchema SwaggerDoc AdminlessConversation
adminlessConversationObjectSchema =
  AdminlessConversation
    <$> (.eligibleMembers) .= field "eligible_members" (array schema)

instance ToSchema AdminlessConversation where
  schema = object adminlessConversationObjectSchema

instance IsSwaggerError AdminlessConversation where
  addToOpenApi =
    addErrorResponseToSwagger (HTTP.statusCode HTTP.status403) $
      mempty
        & S.description .~ "The conversation would be left without an admin"
        & S.content .~ singleton mediaType mediaTypeObject
    where
      mediaType = contentType $ Proxy @JSON
      mediaTypeObject = mempty & S.schema ?~ S.Inline (S.toSchema (Proxy @AdminlessConversation))

type instance ErrorEffect AdminlessConversation = Error AdminlessConversation

instance (Member (Error JSONResponse) r) => ServerEffect (Error AdminlessConversation) r where
  interpretServerEffect = mapError toResponse
