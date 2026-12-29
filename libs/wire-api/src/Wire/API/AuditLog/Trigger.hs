-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option)
-- any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

-- | Typed audit triggers.
--
-- Every audit event has two ends in the code:
--
-- * the __trigger__, where the event is requested (ideally at the handler
--   boundary), and
-- * the __discharge__, where the event actually happens and is emitted (see
--   @Wire.AuditLogSubsystem.discharge@).
--
-- A 'Trigger' carries the statically known information in its type (where the
-- request came from, which event it is) and the dynamic information in its
-- value (event ID, actor, request ID, parent event).
--
-- This is the light version: phantom types only, no linear types and no
-- receipts for derived events.
module Wire.API.AuditLog.Trigger
  ( -- * Static information
    Origin (..),
    EventKind (..),
    KnownEventKind (..),

    -- * Actor context
    ActorContext (..),
    actorContextComponent,
    actorContextJustification,

    -- * Trigger
    Trigger (..),

    -- * Event details
    Details (..),
    detailsChanges,
  )
where

import Data.Id
import Imports
import Wire.API.AuditLog.Event
import Wire.API.Team.Role (Role)

-- | Where a request entered the system. Used as a type index.
data Origin
  = -- | A public endpoint, called by a user.
    PublicApi
  | -- | An internal endpoint, called without a user (e.g. from stern before
    -- the operator identity is passed on).
    InternalApi
  | -- | A SCIM request, authenticated with a team SCIM token.
    Scim
  | -- | A request from Wire support through stern, with the operator identity.
    Stern
  | -- | A background job or timer.
    System
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)

-- | Which event a trigger requests. Used as a type index. Grows with every
-- new audit event.
data EventKind
  = TeamMemberRoleUpdated
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)

-- | Static information about an event kind.
class KnownEventKind (e :: EventKind) where
  eventKindType :: EventType
  eventKindDatapoint :: Datapoint

instance KnownEventKind 'TeamMemberRoleUpdated where
  eventKindType = EventUpdate
  eventKindDatapoint = "team.member.role"

-- | Who made the request, indexed by its origin: a SCIM trigger can only carry
-- SCIM information, a public API trigger only a calling user, and so on.
data ActorContext (o :: Origin) where
  -- | The calling user, and their team role if they are a team member. The
  -- handler looks the role up.
  ApiCaller :: UserId -> Maybe Role -> ActorContext 'PublicApi
  InternalCaller :: ActorContext 'InternalApi
  -- | The team and the ID (never the value) of the SCIM token.
  ScimCaller :: TeamId -> ScimTokenId -> ActorContext 'Scim
  -- | The job name.
  SystemJob :: Text -> ActorContext 'System
  -- | The operator ID and the justification.
  SupportOperator :: Text -> Justification -> ActorContext 'Stern

deriving instance Eq (ActorContext o)

deriving instance Show (ActorContext o)

-- | The @source.component@ of events requested from this context.
actorContextComponent :: ActorContext o -> SourceComponent
actorContextComponent = \case
  ApiCaller {} -> SourcePublicApi
  InternalCaller -> SourceInternalApi
  ScimCaller {} -> SourceScim
  SystemJob {} -> SourceSystem
  SupportOperator {} -> SourceStern

-- | The justification, if the context carries one (only Wire support does).
actorContextJustification :: ActorContext o -> Maybe Justification
actorContextJustification = \case
  SupportOperator _ j -> Just j
  _ -> Nothing

-- | A request for one audit event of kind @e@, made from origin @o@.
data Trigger (o :: Origin) (e :: EventKind) = Trigger
  { -- | Generated once, when the trigger is built. It stays the same across
    -- retries, so it can be used for dedup. Never generate it inside a
    -- (retried) transaction.
    triggerEventId :: AuditEventId,
    triggerActor :: ActorContext o,
    triggerRequestId :: RequestId,
    -- | The event that caused this one, if any.
    triggerParent :: Maybe AuditEventId
  }
  deriving stock (Eq, Show)

-- | What happened, per event kind. Supplied at discharge time, when the
-- values are known.
data Details (e :: EventKind) where
  -- | The team role before and after.
  RoleChangeDetails :: Role -> Role -> Details 'TeamMemberRoleUpdated

deriving instance Eq (Details e)

deriving instance Show (Details e)

detailsChanges :: Details e -> Maybe [Change]
detailsChanges = \case
  RoleChangeDetails before after -> Just [RoleChanged before after]
