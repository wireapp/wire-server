{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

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

-- | SCIM is the only writer of the user attributes it owns: since we never push SCIM data
-- back to the IdP\/provisioning side, any change by somebody else would silently put wire
-- and the SCIM client out of sync.  So for a user with @managed_by == scim@, every field of
-- @Wire.API.User.User@ that SCIM can write (ie., that is derived from
-- @Wire.API.User.Scim.ValidScimUser@) must be rejected for all other actors.
--
-- The remaining @User@ fields (@userTextStatus@, @userPict@, @userAssets@, @userAccentId@,
-- @userSupportedProtocols@, @userSearchable@, ...) are not SCIM-managed and stay writable;
-- 'testNonScimManagedFieldsStayWritable' pins that down so the guards above don't
-- accidentally grow into a blanket lock.  SCIM-provisioned user /groups/ are not
-- write-protected either; see 'testScimGroupIsWritableByTeamAdmin'.
module Test.Spar.SCIM where

import API.Brig
import API.BrigInternal (getUsersByEmail)
import API.Common (defPassword, randomEmail)
import qualified API.Galley as Galley
import API.GalleyInternal (setTeamFeatureStatus)
import API.Spar
import SetupHelpers
import Testlib.Prelude

-- | Team with a SCIM token, one SCIM-provisioned (and registered, hence password-owning)
-- member, and one ordinary wire-managed member.  Returns (owner, scim user, wire user).
setupScimTeam :: (HasCallStack) => App (Value, Value, Value)
setupScimTeam = do
  (owner, tid, [wireUser]) <- createTeam OwnDomain 2
  tok <- createScimToken owner def >>= getJSON 200 >>= (%. "token") >>= asString
  scimUser <- randomScimUser
  email <- scimUser %. "emails" >>= asList >>= assertOne >>= (%. "value") >>= asString
  void $ createScimUser OwnDomain tok scimUser >>= getJSON 201
  registerInvitedUser OwnDomain tid email
  user <- getUsersByEmail OwnDomain [email] >>= getJSON 200 >>= asList >>= assertOne
  user %. "managed_by" `shouldMatch` "scim"
  pure (owner, user, wireUser)

-- | @userHandle@ and @userDisplayName@ are SCIM-managed, so the user may not change them
-- herself.
testScimUserIsNotAllowedToChangeName :: (HasCallStack) => App ()
testScimUserIsNotAllowedToChangeName = do
  (_owner, scimUser, _wireUser) <- setupScimTeam
  putHandle scimUser "foo" `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"
  putSelf scimUser def {name = Just "foo"} `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"

-- | @userLocale@ is SCIM-managed, so the user may not change it herself.  (The same is
-- checked for e2eid teams in 'Test.Spar.testAllowUpdatesBySCIMWhenE2EIdEnabled'; here the
-- team has no e2eid, so the lock can only come from @managed_by == scim@.)
testScimManagedLocaleIsLockedForUser :: (HasCallStack) => App ()
testScimManagedLocaleIsLockedForUser = do
  (_owner, scimUser, wireUser) <- setupScimTeam
  localeBefore <- scimUser %. "locale"

  putSelfLocale scimUser "de" `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"
  getSelf scimUser `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "locale" `shouldMatch` localeBefore

  -- control: the same request is fine for a wire-managed team member
  putSelfLocale wireUser "de" >>= assertStatus 200

-- | @userIdentity@ (the email part) is SCIM-managed, so the user may not change it herself.
testScimManagedEmailIsLockedForUser :: (HasCallStack) => App ()
testScimManagedEmailIsLockedForUser = do
  (_owner, scimUser, _wireUser) <- setupScimTeam
  emailBefore <- scimUser %. "email" >>= asString
  (cookie, token) <- loginWithCookieAndToken OwnDomain emailBefore defPassword

  newEmail <- randomEmail
  updateEmail scimUser newEmail cookie token `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"
  getSelf scimUser `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "email" `shouldMatch` emailBefore
    lookupField resp.json "email_unvalidated" `shouldMatch` (Nothing :: Maybe Value)

-- | Removing a SCIM-managed email must be rejected without changing the identity.
testScimManagedEmailCannotBeRemoved :: (HasCallStack) => App ()
testScimManagedEmailCannotBeRemoved = do
  (_owner, scimUser, _wireUser) <- setupScimTeam
  emailBefore <- scimUser %. "email"

  deleteSelfEmail scimUser `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"
  getSelf scimUser `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "email" `shouldMatch` emailBefore

-- | ... and neither may a team admin, who can change the email address of any other
-- wire-managed member of her team (@PUT \/users\/:uid\/email@).
testScimManagedEmailIsLockedForTeamAdmin :: (HasCallStack) => App ()
testScimManagedEmailIsLockedForTeamAdmin = do
  (owner, scimUser, wireUser) <- setupScimTeam
  emailBefore <- scimUser %. "email"

  newEmail <- randomEmail
  putUserEmail owner scimUser newEmail `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"
  getSelf scimUser `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "email" `shouldMatch` emailBefore
    lookupField resp.json "email_unvalidated" `shouldMatch` (Nothing :: Maybe Value)

  -- control: the same request is fine for a wire-managed team member
  otherEmail <- randomEmail
  putUserEmail owner wireUser otherEmail >>= assertStatus 200

-- | A team owner must not overwrite a SCIM-provisioned role.
testScimManagedRoleIsLockedForTeamAdmin :: (HasCallStack) => App ()
testScimManagedRoleIsLockedForTeamAdmin = do
  (owner, scimUser, wireUser) <- setupScimTeam
  tid <- scimUser %. "team" >>= asString
  uid <- scimUser %. "id" >>= asString
  before <- Galley.getTeamMember owner tid uid >>= getJSON 200 >>= (%. "permissions")
  Galley.updateTeamMember tid owner scimUser Galley.Admin `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "managed-by-scim"
  after <- Galley.getTeamMember owner tid uid >>= getJSON 200 >>= (%. "permissions")
  after `shouldMatch` before
  Galley.updateTeamMember tid owner wireUser Galley.Admin >>= assertSuccess

-- | Missing or empty roles on creation default to member; empty roles on update
-- preserve the existing role rather than leaving the user without one.
testScimUserAlwaysHasRole :: (HasCallStack) => App ()
testScimUserAlwaysHasRole = do
  (owner, tid, _) <- createTeam OwnDomain 1
  tok <- createScimToken owner def >>= getJSON 200 >>= (%. "token") >>= asString
  let assertRole :: (HasCallStack) => String -> String -> App ()
      assertRole uid expected = do
        stored <- getScimUser OwnDomain tok uid >>= getJSON 200
        role <- stored %. "roles" >>= asList >>= assertOne
        role %. "value" `shouldMatch` expected

  forM_ [False, True] $ \explicitEmptyRoles -> do
    -- creating new user without role gives it the default role.
    user <- randomScimUser
    withoutRoles <-
      if explicitEmptyRoles
        then setField "roles" ([] :: [Value]) user
        else removeField "roles" user
    created <- createScimUser OwnDomain tok withoutRoles >>= getJSON 201
    uid <- created %. "id" >>= asString
    assertRole uid "member"
    -- Accept the invitation so role updates operate on an actual team member,
    -- rather than reading back the default role for a pending invitation.
    email <- user %. "emails" >>= asList >>= assertOne >>= (%. "value") >>= asString
    registerInvitedUser OwnDomain tid email

    -- Setting roles to '[]' explicitly in an update preserves the existing role.
    admin <- setField "roles" [object ["value" .= ("admin" :: String)]] created
    updateScimUser OwnDomain tok uid admin >>= assertStatus 200
    assertRole uid "admin"
    before <- Galley.getTeamMember owner tid uid >>= getJSON 200 >>= (%. "permissions")
    emptyRoles <- setField "roles" ([] :: [Value]) admin
    updateScimUser OwnDomain tok uid emptyRoles >>= assertStatus 200
    assertRole uid "admin"
    after <- Galley.getTeamMember owner tid uid >>= getJSON 200 >>= (%. "permissions")
    after `shouldMatch` before

-- | Role changes must also apply before the SCIM invitation is accepted.
testScimInvitationRoleCanBeUpdated :: (HasCallStack) => App ()
testScimInvitationRoleCanBeUpdated = do
  (owner, tid, _) <- createTeam OwnDomain 1
  tok <- createScimToken owner def >>= getJSON 200 >>= (%. "token") >>= asString
  let assertRole :: (HasCallStack) => String -> String -> App ()
      assertRole uid expected = do
        stored <- getScimUser OwnDomain tok uid >>= getJSON 200
        role <- stored %. "roles" >>= asList >>= assertOne
        role %. "value" `shouldMatch` expected

  user <- randomScimUser >>= setField "roles" [object ["value" .= ("admin" :: String)]]
  created <- createScimUser OwnDomain tok user >>= getJSON 201
  uid <- created %. "id" >>= asString
  assertRole uid "admin"
  forM_ ["member", "admin"] $ \role -> do
    updated <- setField "roles" [object ["value" .= (role :: String)]] created
    updateScimUser OwnDomain tok uid updated >>= assertStatus 200
    assertRole uid role
  emptyRoles <- setField "roles" ([] :: [Value]) created
  updateScimUser OwnDomain tok uid emptyRoles >>= assertStatus 200
  assertRole uid "admin"

  email <- user %. "emails" >>= asList >>= assertOne >>= (%. "value") >>= asString
  registerInvitedUser OwnDomain tid email
  -- This read now derives the role from Galley, not the pending invitation.
  assertRole uid "admin"

-- | Unlike the user attributes above, a SCIM-provisioned /group/ is not write-protected:
-- a team admin may rename it, change its membership and delete it through the public API.
testScimGroupIsWritableByTeamAdmin :: (HasCallStack) => App ()
testScimGroupIsWritableByTeamAdmin = do
  (owner, scimUser, wireUser) <- setupScimTeam
  tok <- createScimToken owner def >>= getJSON 200 >>= (%. "token") >>= asString
  uid <- scimUser %. "id" >>= asString
  other <- wireUser %. "id" >>= asString
  let newScimGroup =
        createScimUserGroup OwnDomain tok (mkScimGroup "original" [mkScimUser uid])
          >>= getJSON 201
          >>= (%. "id")
          >>= asString

  gid <- newScimGroup
  updateUserGroup owner gid (object ["name" .= ("changed" :: String)]) >>= assertSuccess
  addUserToGroup owner gid other >>= assertSuccess
  removeUserFromGroup owner gid other >>= assertSuccess
  addUsersToGroup owner gid [other] >>= assertSuccess
  updateUserGroupUsers owner gid [other] >>= assertSuccess
  getScimUserGroup OwnDomain tok gid `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "displayName" `shouldMatch` "changed"
    members <- resp.json %. "members" >>= asList >>= traverse (%. "value")
    members `shouldMatch` [other]

  deleteUserGroup owner gid >>= assertSuccess
  getScimUserGroup OwnDomain tok gid >>= assertStatus 404

-- | Non-provisioned profile fields must not acquire a blanket SCIM lock.
testNonScimManagedFieldsStayWritable :: (HasCallStack) => App ()
testNonScimManagedFieldsStayWritable = do
  (_owner, scimUser, _wireUser) <- setupScimTeam
  putSelf scimUser def {accent = Just 5} >>= assertStatus 200
  getSelf scimUser `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "accent_id" `shouldMatchInt` 5

testScimRejectsNulInExternalId :: (HasCallStack) => TaggedBool "withIdP" -> App ()
testScimRejectsNulInExternalId (TaggedBool withIdP) = do
  (owner, tid, _) <- createTeam OwnDomain 1
  when withIdP $ do
    void $ setTeamFeatureStatus owner tid "sso" "enabled"
    void $ registerTestIdPWithMeta owner >>= getJSON 201
  tok <- createScimTokenV6 owner def >>= getJSON 200 >>= (%. "token") >>= asString
  scimUser <- randomScimUser
  extId <- scimUser %. "externalId" >>= asString
  nulScimUser <- setField "externalId" (extId <> "\0") scimUser

  let assertRejected resp = do
        resp.status `shouldMatchInt` 400
        resp.json %. "scimType" `shouldMatch` "invalidValue"
        resp.json %. "detail" `shouldMatch` "externalId must not contain the NUL character"

  createScimUser OwnDomain tok nulScimUser `bindResponse` assertRejected
  uid <- createScimUser OwnDomain tok scimUser >>= getJSON 201 >>= (%. "id") >>= asString
  updateScimUser OwnDomain tok uid nulScimUser `bindResponse` assertRejected
  updateScimUser OwnDomain tok uid scimUser >>= assertSuccess
