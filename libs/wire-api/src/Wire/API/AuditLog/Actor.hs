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

-- | Actor classification (tech notes, Appendix E).
module Wire.API.AuditLog.Actor
  ( Classification (..),
    classifyActor,
  )
where

import Data.Id
import Imports
import Wire.API.AuditLog.Event
import Wire.API.AuditLog.Trigger
import Wire.API.Team.Role (Role (..))

data Classification
  = Logged Actor
  | -- | The action is out of scope for audit logging (e.g. a user acting on
    -- their own data).
    NotLogged
  deriving stock (Eq, Show)

-- | Decides who the actor of an event is, or that the event is not logged:
--
-- * team owner or admin acting on another user or on a team: @team_admin@,
--   with the user ID
-- * SCIM request (team SCIM token): @team_admin@, with the token ID; the
--   event gets @source.component = scim@
-- * internal endpoint without a user: @internal_api@, without an ID
-- * background job or timer: @system@, with the job name
-- * request from stern: @wire_support@, with the operator ID
-- * user acting on themselves (also a team admin): not logged
--
-- Not in Appendix E, provisional: a team member without an admin role, or a
-- user without a team, acting on someone else is not logged either, because
-- only team admins, Wire support and the system are actors in scope.
classifyActor :: ActorContext o -> Subject -> Classification
classifyActor ctx subject = case ctx of
  ApiCaller uid mrole
    | actsOnSelf uid -> NotLogged
    | mrole `elem` [Just RoleOwner, Just RoleAdmin] ->
        Logged (Actor ActorTeamAdmin (Just (idToText uid)))
    | otherwise -> NotLogged
  InternalCaller -> Logged (Actor ActorInternalApi Nothing)
  ScimCaller _ tokenId -> Logged (Actor ActorTeamAdmin (Just (idToText tokenId)))
  SystemJob jobName -> Logged (Actor ActorSystem (Just jobName))
  SupportOperator operatorId _ -> Logged (Actor ActorWireSupport (Just operatorId))
  where
    actsOnSelf :: UserId -> Bool
    actsOnSelf uid = case subject of
      SubjectUser target _ -> target == uid
      SubjectTeam _ -> False
