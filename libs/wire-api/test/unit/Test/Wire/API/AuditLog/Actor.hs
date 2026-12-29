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

-- | 'classifyActor': one case per row of the Appendix E table, plus edge
-- cases. All IDs are synthetic.
module Test.Wire.API.AuditLog.Actor (tests) where

import Data.Id
import Data.UUID qualified as UUID
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Text.Printf (printf)
import Wire.API.AuditLog.Actor
import Wire.API.AuditLog.Event
import Wire.API.AuditLog.Trigger
import Wire.API.Team.Role (Role (..))

tests :: TestTree
tests =
  testGroup
    "AuditLog.Actor"
    [ testGroup
        "Appendix E"
        [ testCase "team admin acting on another user: team_admin" $
            classifyActor (ApiCaller caller (Just RoleAdmin)) otherUser
              @?= Logged (Actor ActorTeamAdmin (Just (idToText caller))),
          testCase "team owner acting on another user: team_admin" $
            classifyActor (ApiCaller caller (Just RoleOwner)) otherUser
              @?= Logged (Actor ActorTeamAdmin (Just (idToText caller))),
          testCase "team admin acting on the team: team_admin" $
            classifyActor (ApiCaller caller (Just RoleAdmin)) (SubjectTeam team)
              @?= Logged (Actor ActorTeamAdmin (Just (idToText caller))),
          testCase "SCIM request: team_admin with the token ID, source scim" $ do
            let ctx = ScimCaller team scimToken
            classifyActor ctx otherUser
              @?= Logged (Actor ActorTeamAdmin (Just (idToText scimToken)))
            actorContextComponent ctx @?= SourceScim,
          testCase "internal endpoint without a user: internal_api without an ID" $
            classifyActor InternalCaller otherUser
              @?= Logged (Actor ActorInternalApi Nothing),
          testCase "background job: system with the job name" $
            classifyActor (SystemJob "synthetic-cleanup-job") otherUser
              @?= Logged (Actor ActorSystem (Just "synthetic-cleanup-job")),
          testCase "request from stern: wire_support with the operator ID" $
            classifyActor (SupportOperator "operator-1" justification) otherUser
              @?= Logged (Actor ActorWireSupport (Just "operator-1")),
          testCase "user acting on themselves: not logged" $
            classifyActor (ApiCaller caller Nothing) self @?= NotLogged,
          testCase "team admin acting on themselves (e.g. own role): not logged" $
            classifyActor (ApiCaller caller (Just RoleAdmin)) self @?= NotLogged
        ],
      testGroup
        "edge cases (provisional)"
        [ testCase "team member acting on another user: not logged" $
            classifyActor (ApiCaller caller (Just RoleMember)) otherUser @?= NotLogged,
          testCase "external partner acting on another user: not logged" $
            classifyActor (ApiCaller caller (Just RoleExternalPartner)) otherUser @?= NotLogged,
          testCase "user without a team acting on another user: not logged" $
            classifyActor (ApiCaller caller Nothing) otherUser @?= NotLogged,
          testCase "non-user contexts are logged even if the subject is a user" $
            classifyActor InternalCaller self @?= Logged (Actor ActorInternalApi Nothing)
        ],
      testGroup
        "actor context"
        [ testCase "source component per origin" $ do
            actorContextComponent (ApiCaller caller Nothing) @?= SourcePublicApi
            actorContextComponent InternalCaller @?= SourceInternalApi
            actorContextComponent (ScimCaller team scimToken) @?= SourceScim
            actorContextComponent (SystemJob "synthetic-cleanup-job") @?= SourceSystem
            actorContextComponent (SupportOperator "operator-1" justification) @?= SourceStern,
          testCase "only Wire support carries a justification" $ do
            actorContextJustification (SupportOperator "operator-1" justification) @?= Just justification
            actorContextJustification (ApiCaller caller (Just RoleAdmin)) @?= Nothing
            actorContextJustification InternalCaller @?= Nothing
        ],
      testGroup
        "event kind"
        [ testCase "TeamMemberRoleUpdated is an UPDATE of team.member.role" $ do
            eventKindType @'TeamMemberRoleUpdated @?= EventUpdate
            eventKindDatapoint @'TeamMemberRoleUpdated @?= "team.member.role",
          testCase "role change details become one change" $
            detailsChanges (RoleChangeDetails RoleMember RoleAdmin)
              @?= Just [RoleChanged RoleMember RoleAdmin]
        ]
    ]

mkId :: Int -> Id a
mkId n = Id . fromJust . UUID.fromString $ "00000000-0000-0000-0000-" <> printf "%012d" n

caller :: UserId
caller = mkId 1

team :: TeamId
team = mkId 2

scimToken :: ScimTokenId
scimToken = mkId 3

self :: Subject
self = SubjectUser caller (Just team)

otherUser :: Subject
otherUser = SubjectUser (mkId 4) (Just team)

justification :: Justification
justification = Justification "support-ticket"
