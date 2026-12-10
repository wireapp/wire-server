{-# OPTIONS -Wno-ambiguous-fields #-}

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

module Test.Search where

import qualified API.Brig as BrigP
import qualified API.BrigInternal as BrigI
import API.Common (defPassword)
import qualified API.Common as API
import API.Galley
import qualified API.Galley as Galley
import qualified API.GalleyInternal as GalleyI
import Control.Monad.Codensity (Codensity (runCodensity))
import Control.Monad.Reader
import qualified Data.Set as Set
import GHC.Stack
import SetupHelpers
import Testlib.Assertions
import Testlib.Prelude
import Testlib.ResourcePool (acquireResources)
import UnliftIO (pooledForConcurrentlyN, pooledForConcurrentlyN_)

-- * Local Search

testSearchContactForExternalUsers :: (HasCallStack) => App ()
testSearchContactForExternalUsers = do
  owner <- randomUser OwnDomain def {BrigI.team = True}
  tid <- owner %. "team" & asString

  partner <- createTeamMember owner def {role = "partner"}
  tm1 <- createTeamMember owner def
  tm2 <- createTeamMember owner def

  -- a team member can search for contacts
  bindResponse (BrigP.searchContacts tm1 (owner %. "name") OwnDomain) $ \resp ->
    resp.status `shouldMatchInt` 200

  -- a partner is not allowed to search for contacts
  bindResponse (BrigP.searchContacts partner (owner %. "name") OwnDomain) $ \resp ->
    resp.status `shouldMatchInt` 403

  -- a team member can see all other team members
  bindResponse (Galley.getTeamMembers tm1 tid) $ \resp -> do
    resp.status `shouldMatchInt` 200
    assertContainsUserIds resp [owner, tm1, tm2, partner]

  -- an external partner should see the person who invited them
  bindResponse (Galley.getTeamMembers partner tid) $ \resp -> do
    resp.status `shouldMatchInt` 200
    assertContainsUserIds resp [owner, partner]

  -- the team owner creates a conversation with the partner and another team member
  void $ postConversation owner (defProteus {qualifiedUsers = [tm1, partner], team = Just tid}) >>= getJSON 201

  -- now the external partner should still only see the person who invited them
  bindResponse (Galley.getTeamMembers partner tid) $ \resp -> do
    resp.status `shouldMatchInt` 200
    assertContainsUserIds resp [owner, partner]
  where
    assertContainsUserIds :: Response -> [Value] -> App ()
    assertContainsUserIds resp users = do
      members <- resp.json %. "members" & asList
      userIds <- for members (\m -> m %. "user")
      expected <- for users objId
      userIds `shouldMatchSet` expected

testEphemeralUsersSearch :: (HasCallStack) => App ()
testEphemeralUsersSearch = do
  userEphemeral <- ephemeralUser OwnDomain
  [user1, user2] <- replicateM 2 $ randomUser OwnDomain def
  BrigI.refreshIndex OwnDomain

  -- user1 can find user2
  BrigP.searchContacts user1 (user2 %. "name") OwnDomain >>= \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    quids <- for docs objId
    expected <- objId user2
    quids `shouldMatchSet` [expected]

  -- ephemeral user is not allowed to search for contacts
  BrigP.searchContacts userEphemeral (user2 %. "name") OwnDomain >>= \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "insufficient-permissions"

-- * Federation Search

-- | Enumeration of the possible restrictions that can be applied to a federated user search
data Restriction = AllowAll | TeamAllowed | TeamNotAllowed
  deriving (Eq, Ord, Show)

data FedUserSearchTestCase = FedUserSearchTestCase
  { searchPolicy :: String,
    -- restriction settings of the calling backend
    restrictionD1D2 :: Restriction,
    -- restriction settings of the remote backend
    restrictionD2D1 :: Restriction,
    exactHandleSearchExpectFound :: Bool,
    fullSearchExpectFound :: Bool
  }
  deriving (Eq, Ord, Show)

testFederatedUserSearch :: (HasCallStack) => App ()
testFederatedUserSearch = do
  let tcs =
        [ -- no search
          FedUserSearchTestCase "no_search" AllowAll AllowAll False False,
          FedUserSearchTestCase "no_search" TeamAllowed TeamAllowed False False,
          -- exact handle search allow all/team allowed
          FedUserSearchTestCase "exact_handle_search" AllowAll AllowAll True False,
          FedUserSearchTestCase "exact_handle_search" TeamAllowed TeamAllowed True False,
          FedUserSearchTestCase "exact_handle_search" AllowAll TeamAllowed True False,
          FedUserSearchTestCase "exact_handle_search" TeamAllowed AllowAll True False,
          -- exact handle search team not allowed
          FedUserSearchTestCase "exact_handle_search" TeamNotAllowed AllowAll False False,
          FedUserSearchTestCase "exact_handle_search" AllowAll TeamNotAllowed False False,
          -- full search allow all/team allowed
          FedUserSearchTestCase "full_search" AllowAll AllowAll True True,
          FedUserSearchTestCase "full_search" TeamAllowed TeamAllowed True True,
          FedUserSearchTestCase "full_search" TeamAllowed AllowAll True True,
          FedUserSearchTestCase "full_search" AllowAll TeamAllowed True True,
          -- full search team not allowed
          FedUserSearchTestCase "full_search" TeamNotAllowed AllowAll False False,
          FedUserSearchTestCase "full_search" AllowAll TeamNotAllowed False False
        ]
  startDynamicBackends [def, def] $ \[d1, d2] -> do
    void $ BrigI.createFedConn d2 (BrigI.FedConn d1 "full_search" Nothing)
    void $ BrigI.createFedConn d1 (BrigI.FedConn d2 "full_search" Nothing)
    forM_ tcs (federatedUserSearch d1 d2)

testFederatedUserSearchWithTypeOwnDomain :: (HasCallStack) => App ()
testFederatedUserSearchWithTypeOwnDomain = do
  d0 <- asString OwnDomain
  checkUserSearch d0 d0 -- target OwnDomain locally

testFederatedUserSearchWithType :: (HasCallStack) => App ()
testFederatedUserSearchWithType =
  startDynamicBackends [def, def] $ \[d1, d2] -> do
    void $ BrigI.createFedConn d2 (BrigI.FedConn d1 "full_search" Nothing)
    void $ BrigI.createFedConn d1 (BrigI.FedConn d2 "full_search" Nothing)
    checkUserSearch d1 d1 -- target dynamic domain locally
    checkUserSearch d1 d2 -- target one dynamic domain from another

-- | FUTUREWORK: 'Test.Apps.testFindApp',
-- 'Test.Apps.testRetrieveUsersIncludingApps',
-- 'Test.Search.checkUserSearch' have some overlap, or at least could
-- be re-ordered for clarity.
checkUserSearch :: (HasCallStack) => String -> String -> App ()
checkUserSearch d1 d2 = do
  (remoteSearcher, _, []) <- createTeam d1 1
  (owner, tid, [mem]) <- createTeam d2 2
  assertSuccess =<< GalleyI.setTeamFeatureStatus d2 tid "searchVisibilityInbound" "enabled"

  -- set name of d2 member to "chappie" so it can be found by that search term.
  let nameUpd :: BrigP.PutSelf
      nameUpd = def {BrigP.name = Just "chappie"}
   in BrigP.putSelf mem nameUpd >>= assertSuccess

  let filterByType :: (HasCallStack) => Value -> String -> Maybe [String] -> [String] -> App ()
      filterByType user searchTerm types names = do
        domain <- asString d2
        BrigP.searchContactsWith BrigP.SearchContactsCfg {..}
          `bindResponse` \resp -> do
            resp.status `shouldMatchInt` 200
            foundDocs :: [Value] <- resp.json %. "documents" >>= asList
            foundNames :: [String] <- ((%. "name") >=> asString) `mapM` foundDocs
            foundNames `shouldMatchSet` names

  BrigI.refreshIndex d2
  forM_ [owner, remoteSearcher] $ \searcher -> do
    filterByType searcher "chappie" Nothing ["chappie"]

federatedUserSearch :: (HasCallStack) => String -> String -> FedUserSearchTestCase -> App ()
federatedUserSearch d1 d2 test = do
  void $ BrigI.updateFedConn d2 d1 (BrigI.FedConn d1 test.searchPolicy (restriction test.restrictionD2D1))
  void $ BrigI.updateFedConn d1 d2 (BrigI.FedConn d2 test.searchPolicy (restriction test.restrictionD1D2))

  u1 <- randomUser d1 def {BrigI.team = True}
  teamU1 <- u1 %. "team"
  u2 <- randomUser d2 def {BrigI.team = True}
  uidD2 <- objId u2
  team2 <- u2 %. "team"
  assertSuccess =<< GalleyI.setTeamFeatureStatus d2 team2 "searchVisibilityInbound" "enabled"

  addTeamRestriction d1 d2 team2 test.restrictionD1D2
  addTeamRestriction d2 d1 teamU1 test.restrictionD2D1

  u2Handle <- API.randomHandle
  bindResponse (BrigP.putHandle u2 u2Handle) $ assertSuccess
  BrigI.refreshIndex d2

  bindResponse (BrigP.searchContacts u1 u2Handle d2) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    case docs of
      [] ->
        when (test.exactHandleSearchExpectFound) $ assertFailure $ "Expected a non empty result, but got an empty one, for test case " <> show test
      doc : _ ->
        if test.exactHandleSearchExpectFound
          then doc %. "id" `shouldMatch` uidD2
          else assertFailure $ "Expected an empty result, but got " <> show doc <> " for test case " <> show test

  bindResponse (BrigP.searchContacts u1 (u2 %. "name") d2) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    case docs of
      [] -> when (test.fullSearchExpectFound) $ assertFailure $ "Expected a non empty result, but got an empty one, for test case " <> show test
      doc : _ ->
        if test.fullSearchExpectFound
          then doc %. "id" `shouldMatch` uidD2
          else assertFailure $ "Expected an empty result, but got " <> show doc <> " for test case " <> show test
  where
    restriction :: Restriction -> Maybe [String]
    restriction = \case
      AllowAll -> Nothing
      TeamAllowed -> Just []
      TeamNotAllowed -> Just []

    addTeamRestriction :: (MakesValue ownDomain, MakesValue remoteDomain, MakesValue remoteTeam) => ownDomain -> remoteDomain -> remoteTeam -> Restriction -> App ()
    addTeamRestriction ownDomain remoteDomain remoteTeam = \case
      AllowAll ->
        pure ()
      TeamNotAllowed ->
        -- if the team is not allowed, the restriction was set to by team earlier and we do not need to do anything
        pure ()
      TeamAllowed -> do
        BrigI.addFederationRemoteTeam ownDomain remoteDomain remoteTeam

testFederatedUserSearchNonTeamSearcher :: (HasCallStack) => App ()
testFederatedUserSearchNonTeamSearcher = do
  startDynamicBackends [def, def] $ \[d1, d2] -> do
    void $ BrigI.createFedConn d2 (BrigI.FedConn d1 "full_search" (Just []))
    void $ BrigI.createFedConn d1 (BrigI.FedConn d2 "full_search" Nothing)

    u1 <- randomUser d1 def
    u2 <- randomUser d2 def {BrigI.team = True}
    team2 <- u2 %. "team"
    assertSuccess =<< GalleyI.setTeamFeatureStatus d2 team2 "searchVisibilityInbound" "enabled"

    u2Handle <- API.randomHandle
    bindResponse (BrigP.putHandle u2 u2Handle) $ assertSuccess
    BrigI.refreshIndex d2

    bindResponse (BrigP.searchContacts u1 u2Handle d2) $ \resp -> do
      resp.status `shouldMatchInt` 200
      docs <- resp.json %. "documents" >>= asList
      case docs of
        [] -> pure ()
        doc : _ ->
          assertFailure $ "Expected an empty result, but got " <> show doc

    bindResponse (BrigP.searchContacts u1 (u2 %. "name") d2) $ \resp -> do
      resp.status `shouldMatchInt` 200
      docs <- resp.json %. "documents" >>= asList
      case docs of
        [] -> pure ()
        doc : _ ->
          assertFailure $ "Expected an empty result, but got " <> show doc <> " for test case "

testFederatedUserSearchForNonTeamUser :: (HasCallStack) => App ()
testFederatedUserSearchForNonTeamUser = do
  startDynamicBackends [def, def] $ \[d1, d2] -> do
    void $ BrigI.createFedConn d2 (BrigI.FedConn d1 "full_search" Nothing)
    void $ BrigI.createFedConn d1 (BrigI.FedConn d2 "full_search" (Just []))

    u1 <- randomUser d1 def {BrigI.team = True}
    u2 <- randomUser d2 def

    u2Handle <- API.randomHandle
    bindResponse (BrigP.putHandle u2 u2Handle) $ assertSuccess
    BrigI.refreshIndex d2

    bindResponse (BrigP.searchContacts u1 u2Handle d2) $ \resp -> do
      resp.status `shouldMatchInt` 200
      docs <- resp.json %. "documents" >>= asList
      case docs of
        [] -> pure ()
        doc : _ ->
          assertFailure $ "Expected an empty result, but got " <> show doc

    bindResponse (BrigP.searchContacts u1 (u2 %. "name") d2) $ \resp -> do
      resp.status `shouldMatchInt` 200
      docs <- resp.json %. "documents" >>= asList
      case docs of
        [] -> pure ()
        doc : _ ->
          assertFailure $ "Expected an empty result, but got " <> show doc <> " for test case "

-- * Team Search

testSearchForTeamMembersWithRoles :: (HasCallStack) => App ()
testSearchForTeamMembersWithRoles = do
  (owner, tid, m1 : m2 : m3 : m4 : _) <- createTeam OwnDomain 5
  [ownerId, m1Id, m2Id, m3Id, m4Id] <- for [owner, m1, m2, m3, m4] objId

  BrigI.refreshIndex OwnDomain
  bindResponse (BrigP.searchTeamAll owner) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    length docs `shouldMatchInt` 5
    for_ docs $ \doc -> do
      uid <- doc %. "id" & asString
      if uid == ownerId
        then doc %. "role" `shouldMatch` "owner"
        else doc %. "role" `shouldMatch` "member"

  updateTeamMember tid owner m1 Owner >>= assertSuccess
  updateTeamMember tid owner m2 Member >>= assertSuccess
  updateTeamMember tid owner m3 Partner >>= assertSuccess
  updateTeamMember tid owner m4 Admin >>= assertSuccess

  let expectedRoles =
        [ ("owner", [ownerId, m1Id]),
          ("admin", [m4Id]),
          ("member", [m2Id]),
          ("partner", [m3Id])
        ]
      expectedUserToRoleMapping = expectedRoles >>= \(role, uids) -> [(uid, role) | uid <- uids]
      toUidRoleTuple doc = (,) <$> (doc %. "id" & asString) <*> (doc %. "role" & asString)

  BrigI.refreshIndex OwnDomain
  bindResponse (BrigP.searchTeamAll owner) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    actual <- for docs toUidRoleTuple
    actual `shouldMatchSet` expectedUserToRoleMapping

  for_ expectedRoles $ \(role, expectedIds) -> do
    bindResponse (BrigP.searchTeam owner [("frole", role)]) $ \resp -> do
      resp.status `shouldMatchInt` 200
      docs <- resp.json %. "documents" >>= asList
      actual <- for docs toUidRoleTuple
      let expected = [(uid, role) | uid <- expectedIds]
      actual `shouldMatchSet` expected

  bindResponse (BrigP.searchTeam owner [("frole", "owner,admin,partner")]) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    length docs `shouldMatchInt` 4
    for_ docs $ \doc -> do
      doc %. "role" `shouldNotMatch` "member"

testSearchWithDifferentEndpoints :: (HasCallStack) => App ()
testSearchWithDifferentEndpoints = do
  dom <- make OwnDomain
  domStr <- asString dom

  (owner, tid, m1 : m2 : m3 : m4 : _) <- createTeam dom 5
  BrigP.createApp owner tid (def {BrigP.name = "flexo"} :: BrigP.NewApp) >>= assertSuccess
  updateTeamMember tid owner m1 Owner >>= assertSuccess
  updateTeamMember tid owner m2 Member >>= assertSuccess
  updateTeamMember tid owner m3 Partner >>= assertSuccess
  updateTeamMember tid owner m4 Admin >>= assertSuccess

  BrigI.refreshIndex dom

  (allOfThemUnqualified, allOfThemQualified) <- bindResponse (BrigP.searchTeamAll owner) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    length docs `shouldMatchInt` 6
    ids <- (%. "id") `mapM` docs
    pure (ids, (\i -> object ["domain" .= domStr, "id" .= i]) <$> ids)

  bindResponse (BrigP.searchTeam owner [("frole", "owner,admin,member,partner")]) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    ((%. "id") `mapM` docs) `shouldMatchSet` allOfThemUnqualified

  bindResponse (BrigP.listUsers owner allOfThemQualified) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "found" >>= asList
    ((%. "id") `mapM` docs) `shouldMatchSet` allOfThemUnqualified

  bindResponse (Galley.getTeamMembersByIdsUsingPost owner tid allOfThemUnqualified) $ \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "members" >>= asList
    ((%. "user") `mapM` docs) `shouldMatchSet` allOfThemUnqualified

testTeamSearchEmailFilter :: (HasCallStack) => App ()
testTeamSearchEmailFilter = do
  (owner, _, mem : _) <- createTeam OwnDomain 2

  -- mark member as having an unverified email in addition to their verified one
  (cookie, token) <- do
    email <- mem %. "email" & asString
    BrigP.login OwnDomain email defPassword `bindResponse` \resp -> do
      resp.status `shouldMatchInt` 200
      tok <- resp.json %. "access_token" & asString
      let cookieVal = fromJust $ getCookie "zuid" resp
      pure ("zuid=" <> cookieVal, tok)
  newUnverified <- API.randomEmail
  BrigP.updateEmail mem newUnverified cookie token >>= assertSuccess

  BrigI.refreshIndex OwnDomain

  -- email=verified returns users with verified email and no unverified (owner only)
  BrigP.searchTeam owner [("email", "verified"), ("size", "100"), ("q", "")] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    uids <- for docs objId
    ownerId <- objId owner
    uids `shouldMatchSet` [ownerId]

  -- email=unverified returns users with unverified email regardless of also having verified (member only)
  BrigP.searchTeam owner [("email", "unverified"), ("size", "100"), ("q", "")] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    uids <- for docs objId
    memberId <- objId mem
    uids `shouldMatchSet` [memberId]

  -- omitting email returns all users
  BrigP.searchTeam owner [("size", "100"), ("q", "")] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    uids <- for docs objId
    ownerId <- objId owner
    memberId <- objId mem
    uids `shouldMatchSet` [ownerId, memberId]

testTeamSearchUserIncludesUserGroups :: (HasCallStack) => App ()
testTeamSearchUserIncludesUserGroups = do
  (owner, _team, mems) <- createTeam OwnDomain 5
  [ownerId, mem1id, mem2id, mem3id, mem4id] <- for (owner : mems) ((%. "id") >=> asString)

  ug1 <- BrigP.createUserGroup owner (object ["name" .= "group 1", "members" .= [mem1id, mem2id]]) >>= getJSON 200 >>= objId
  ug2 <- BrigP.createUserGroup owner (object ["name" .= "group 2", "members" .= [mem2id, mem3id, mem4id]]) >>= getJSON 200 >>= objId
  ug3 <- BrigP.createUserGroup owner (object ["name" .= "group 3", "members" .= [mem2id, mem3id]]) >>= getJSON 200 >>= objId

  BrigI.refreshIndex OwnDomain

  bindResponse (BrigP.searchTeamAll owner) \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    length docs `shouldMatchInt` 5
    actual <- for docs $ \doc -> (,) <$> (doc %. "id" & asString) <*> (doc %. "user_groups" & asList)
    let expected = [(mem1id, [ug1]), (mem2id, [ug1, ug2, ug3]), (mem3id, [ug2, ug3]), (mem4id, [ug2]), (ownerId, [])]
    (fst <$> actual) `shouldMatchSet` (fst <$> expected)
    for_ actual $ \(uid, ugs) -> do
      let expectedUgs = fromMaybe [] (lookup uid expected)
      actualUgs <- for ugs asString
      actualUgs `shouldMatchSet` expectedUgs

-- * Contacts Search

testUserSearchable :: App ()
testUserSearchable = do
  -- Create team and all users who are part of this test
  (owner, tid, [u1, u2, u3]) <- createTeam OwnDomain 4
  admin <- createTeamMember owner def {role = "admin"}
  let everyone = [owner, u1, admin, u2, u3]
  everyone'sUidSet <- Set.fromList <$> mapM objId everyone

  -- All users are searchable by default
  assertBool "created users are searchable by default" . and =<< mapM (\u -> u %. "searchable" & asBool) everyone

  -- Setting self to non-searchable won't work -- only admin can do it.
  u1id <- u1 %. "id" & asString
  BrigP.setUserSearchable u1 u1id False `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 403
    resp.json %. "label" `shouldMatch` "insufficient-permissions"

  BrigP.getUser u1 u1 `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    (resp.json %. "searchable") `shouldMatch` True

  -- Team admin can set user to non-searchable.
  BrigP.setUserSearchable admin u1id False `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  BrigP.getUser u1 u1 `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    (resp.json %. "searchable") `shouldMatch` False

  -- Team owner can, too.
  BrigP.setUserSearchable owner u1id True `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  BrigP.setUserSearchable owner u1id False `bindResponse` \resp -> resp.status `shouldMatchInt` 200

  -- By default created team members are found.
  u2id <- u2 %. "id" & asString
  BrigI.refreshIndex OwnDomain
  withFoundDocs u1 (u2 %. "name") $ \docs -> do
    foundUids <- for docs objId
    assertBool "u1 must find u2 as they are searchable by default" $ u2id `elem` foundUids

  -- User set to non-searchable is not found by other team members.
  u3id <- u3 %. "id" & asString
  BrigP.setUserSearchable owner u3id False `bindResponse` \resp -> resp.status `shouldMatchInt` 200
  BrigI.refreshIndex OwnDomain
  withFoundDocs u1 (u3 %. "name") $ \docs -> do
    foundUids <- for docs objId
    assertBool "u1 must not find u3 as they are set non-searchable" $ notElem u3id foundUids

  -- Even admin nor owner won't find non-searchable users via /search/contacts
  withFoundDocs admin (u3 %. "name") $ \docs -> do
    foundUids <- for docs objId
    assertBool "Team admin won't find non-searchable user" $ notElem u3id foundUids
  withFoundDocs owner (u3 %. "name") $ \docs -> do
    foundUids <- for docs objId
    assertBool "Team owner won't find non-searchable user from /search/contacts" $ notElem u3id foundUids

  -- Check for handle being available with HTTP HEAD still shows that the handle used by non-searchable users is not available
  u3handle <- API.randomHandle
  BrigP.putHandle u3 u3handle `bindResponse` assertSuccess
  BrigP.checkHandle u2 u3handle `bindResponse` \resp -> resp.status `shouldMatchInt` 200 -- (200 means "handle is taken", 404 would be "not found")

  -- Handle for POST /handles still works for non-searchable users
  u2handle <- API.randomHandle
  BrigP.putHandle u2 u2handle `bindResponse` assertSuccess
  BrigP.getUserByHandleQualified u1 OwnDomain u2handle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200
  BrigP.checkHandles u1 [u3handle, u2handle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    freeHandles <- resp.json & asList
    assertBool "POST /handles filters all taken handles, even for regular members" $ null freeHandles

  -- Regular user can't find non-searchable team member by exact handle.
  BrigP.getUserByHandleQualified u1 OwnDomain u3handle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404
  withFoundDocs u1 u3handle $ \docs -> do
    foundUids <- for docs objId
    assertBool "u1 must not find non-searchable u3 by exact handle" $ notElem u3id foundUids

  -- POST /list-users must not resolve a non-searchable user by exact handle.
  BrigP.listUsersByHandles u1 OwnDomain [u3handle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    profiles <- resp.json %. "found" >>= asList
    foundUids <- for profiles objId
    assertBool "list-users must not return non-searchable users by exact handle" $ notElem u3id foundUids

  -- /teams/:tid/members, both admin and regular user get only searchable members
  searchableUsers'Uids <- mapM objId [owner, admin, u2]
  let findOnlySearchable searcher =
        getTeamMembers searcher tid `bindResponse` \resp -> do
          resp.status `shouldMatchInt` 200
          docs <- resp.json %. "members" >>= asList
          foundUids <- mapM (\m -> m %. "user" & asString) docs
          foundUids `shouldMatchSet` searchableUsers'Uids
  findOnlySearchable admin
  findOnlySearchable u1

  -- /teams/:tid/search also returns all users from team
  BrigP.searchTeam admin [] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    foundUids <- mapM (\m -> m %. "id" & asString) docs
    foundUids `shouldMatchSet` everyone'sUidSet

  -- /teams/:tid/search?searchable=false gets only non-searchable members
  BrigP.searchTeam admin [("searchable", "false")] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    foundUids <- mapM (\m -> m %. "id" & asString) docs
    foundUids `shouldMatchSet` [u1id, u3id]

  -- /teams/:tid/search?searchable=true gets only searchable users
  BrigP.searchTeam admin [("searchable", "true")] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    foundUids <- mapM (\m -> m %. "id" & asString) docs
    ownerUid <- owner %. "id" & asString
    adminUid <- admin %. "id" & asString
    foundUids `shouldMatchSet` [ownerUid, adminUid, u2id]
  where
    -- Convenience wrapper around search contacts which applies `f` directly to document list.
    withFoundDocs ::
      (MakesValue user, MakesValue searchTerm) =>
      user ->
      searchTerm ->
      ([Value] -> App a) ->
      App a
    withFoundDocs self term f = do
      BrigP.searchContacts self term OwnDomain `bindResponse` \resp -> do
        resp.status `shouldMatchInt` 200
        docs <- resp.json %. "documents" >>= asList
        f docs

testStealthUsersWithFederation :: App ()
testStealthUsersWithFederation = do
  ownDomain <- asString OwnDomain
  otherDomain <- asString OtherDomain
  void $ BrigI.createFedConn OwnDomain (BrigI.FedConn otherDomain "full_search" Nothing)
  void $ BrigI.createFedConn OtherDomain (BrigI.FedConn ownDomain "full_search" Nothing)

  (searcher, _, _) <- createTeam OwnDomain 1
  (owner, tid, searchee : _) <- createTeam OtherDomain 2
  searcheeId <- objId searchee
  let searchTerm = "stealth-federation-user"

  assertSuccess =<< GalleyI.setTeamFeatureStatus OtherDomain tid "searchVisibilityInbound" "enabled"
  BrigP.putSelf searchee (def {BrigP.name = Just searchTerm}) >>= assertSuccess
  BrigI.refreshIndex OtherDomain

  searcheeHandle <- API.randomHandle
  BrigP.putHandle searchee searcheeHandle >>= assertSuccess

  assertCanFind searcher searchee searchTerm OtherDomain
  BrigP.getUserByHandleQualified searcher OtherDomain searcheeHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200

  BrigP.setUserSearchable owner searcheeId False >>= assertSuccess
  BrigI.refreshIndex OtherDomain

  assertCannotFind searcher searchee searchTerm OtherDomain
  assertCannotFind searcher searchee searcheeHandle OtherDomain
  BrigP.getUserByHandleQualified searcher OtherDomain searcheeHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

testSuspendedUserSearch :: (HasCallStack) => App ()
testSuspendedUserSearch = do
  [searcher, searchee] <- replicateM 2 $ randomUser OwnDomain def
  BrigI.refreshIndex OwnDomain
  searcheeQid <- objQidObject searchee

  -- The searcher can find the searchee by default
  assertCanFind searcher searcheeQid (searchee %. "name") OwnDomain

  -- The searcher cannot find the searchee because the searchee is suspended
  BrigI.setAccountStatus searchee "suspended" >>= assertSuccess
  BrigI.getAccountStatus searchee `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "status" `shouldMatch` "suspended"
  BrigI.refreshIndex OwnDomain
  assertCannotFind searcher searcheeQid (searchee %. "name") OwnDomain

  -- The searcher can find the searchee once the searchee is unsuspended
  BrigI.setAccountStatus searchee "active" >>= assertSuccess
  BrigI.getAccountStatus searchee `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "status" `shouldMatch` "active"
  BrigI.refreshIndex OwnDomain
  assertCanFind searcher searcheeQid (searchee %. "name") OwnDomain

testReindexAllUsers :: (HasCallStack) => App ()
testReindexAllUsers = do
  resourcePool <- asks (.resourcePool)
  runCodensity (acquireResources 1 resourcePool) $ \[testBackend] -> do
    let domain = testBackend.berDomain
        usersOfEachType = 5
        parallelism = 8

    -- The name changers change their name when the backend is writing to a new
    -- ES index. The deleters delete their own account during the same time.
    (alice, nameChangers, deleters) <- runCodensity (startDynamicBackend testBackend def) $ \_ -> do
      alice <- randomUser domain def
      nameChangers <- replicateM usersOfEachType $ randomUser domain def
      deleters <- replicateM usersOfEachType $ randomUser domain def

      BrigI.refreshIndex domain
      pooledForConcurrentlyN_ parallelism (nameChangers <> deleters) $ \user -> do
        assertCanFind alice user (user %. "name") domain
      pure (alice, nameChangers, deleters)

    -- Temporarily use a new index, so new users, updates and deletes get
    -- written there.
    tempIndex <- createNewIndex
    (newUsers, changedNames) <- runCodensity (startDynamicBackend (testBackend {berElasticsearchIndex = tempIndex}) def) $ \_ -> do
      newUsers <- replicateM usersOfEachType $ randomUser domain def

      BrigI.refreshIndex domain
      pooledForConcurrentlyN_ parallelism (nameChangers <> deleters) $ \user ->
        assertCannotFind alice user (user %. "name") domain

      pooledForConcurrentlyN_ parallelism (newUsers) $ \user ->
        assertCanFind alice user (user %. "name") domain

      changedNames <- pooledForConcurrentlyN parallelism nameChangers $ \user -> do
        newName <- API.randomName
        BrigP.putSelf user (def {BrigP.name = Just newName}) >>= assertSuccess
        BrigI.refreshIndex domain
        assertCanFind alice user newName domain
        pure newName

      pooledForConcurrentlyN_ parallelism deleters $ \user -> do
        deleteUser user
        BrigI.refreshIndex domain
        assertCannotFind alice user (user %. "name") domain

      pure (newUsers, changedNames)

    let context =
          ("alice", alice)
            : zipWith (\n user -> ("nameChanger" <> show n, user)) [1 :: Int ..] nameChangers
              <> zipWith (\n user -> ("deleter" <> show n, user)) [1 :: Int ..] deleters
              <> zipWith (\n user -> ("newUser" <> show n, user)) [1 :: Int ..] newUsers
    addUsersToFailureContext context $ do
      -- Now if we use the old index, things shouldn't work as expected until a
      -- re-index is done.
      runCodensity (startDynamicBackend testBackend def) $ \_ -> do
        -- Can find people with stale info
        pooledForConcurrentlyN_ parallelism (nameChangers <> deleters) $ \user -> do
          assertCanFind alice user (user %. "name") domain

        -- New things don't work
        pooledForConcurrentlyN_ parallelism (zip changedNames nameChangers) $ \(newName, user) ->
          assertCannotFind alice user newName domain
        pooledForConcurrentlyN_ parallelism newUsers $ \user ->
          assertCannotFind alice user (user %. "name") domain

        -- Reindex users using a small page size so pagination gets excersiced
        reindexUsers testBackend def 5
        BrigI.refreshIndex domain

        -- Now things should work as expected
        pooledForConcurrentlyN_ parallelism (nameChangers <> deleters) $ \user -> do
          assertCannotFind alice user (user %. "name") domain
        pooledForConcurrentlyN_ parallelism (zip changedNames nameChangers) $ \(newName, user) ->
          assertCanFind alice user newName domain
        pooledForConcurrentlyN_ parallelism newUsers $ \user ->
          assertCanFind alice user (user %. "name") domain

-- * Assertion Helpers

assertCanFind ::
  (HasCallStack, MakesValue searcher, MakesValue domain, MakesValue searchee, MakesValue searchTerm) =>
  searcher -> searchee -> searchTerm -> domain -> App ()
assertCanFind searcher searchee q domain = do
  searcheeQid <- objQidObject searchee
  BrigP.searchContacts searcher q domain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    foundDocs :: [Value] <- resp.json %. "documents" >>= asList
    foundIds <- objQidObject `mapM` foundDocs
    searcheeQid `shouldMatchOneOf` foundIds

assertCannotFind ::
  (HasCallStack, MakesValue searcher, MakesValue domain, MakesValue searchee, MakesValue searchTerm) =>
  searcher -> searchee -> searchTerm -> domain -> App ()
assertCannotFind searcher searchee q domain = do
  searcheeQid <- objQidObject searchee
  BrigP.searchContacts searcher q domain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    foundDocs :: [Value] <- resp.json %. "documents" >>= asList
    foundIds <- objQidObject `mapM` foundDocs
    searcheeQid `shouldNotMatchOneOf` foundIds

-- * searchVisibilityInbound handle blocking tests

-- | Enable searchVisibilityInbound with the given visibility for a team.
setInboundVisibility :: (HasCallStack, MakesValue domain, MakesValue team) => domain -> team -> String -> App ()
setInboundVisibility domain tid vis =
  assertSuccess
    =<< GalleyI.setTeamFeatureConfig
      domain
      tid
      "searchVisibilityInbound"
      (object ["status" .= ("enabled" :: String), "config" .= object ["visibility" .= vis]])

-- | With the feature disabled (default), cross-team handle resolution works as
-- before.  Neither team blocks -> all endpoints resolve the handle normally.
testSearchVisibilityInboundDefault :: (HasCallStack) => App ()
testSearchVisibilityInboundDefault = do
  -- Two separate teams, feature disabled on both (default).
  (_, _, [alice]) <- createTeam OwnDomain 2
  (_, _, [bob]) <- createTeam OwnDomain 2

  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess

  BrigI.refreshIndex OwnDomain

  -- /search/contacts resolves by exact handle
  BrigP.searchContacts alice bobHandle OwnDomain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    bobId <- objId bob
    foundIds <- for docs objId
    assertBool "alice must find bob by exact handle when nothing blocks" $ bobId `elem` foundIds

  -- GET /users/by-handle returns the profile
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200

  -- POST /list-users returns the profile
  BrigP.listUsersByHandles alice OwnDomain [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    profiles <- resp.json %. "found" >>= asList
    bobId <- objId bob
    foundIds <- for profiles objId
    assertBool "alice must find bob via list-users when nothing blocks" $ bobId `elem` foundIds

  -- HEAD /users/handles -> 200 (taken)
  BrigP.checkHandle alice bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200

  -- POST /users/check-handles -> handle NOT in free list (it's taken)
  BrigP.checkHandles alice [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    freeHandles <- resp.json & asList >>= mapM asString
    assertBool "bob's handle must not appear as free when nothing blocks" $ bobHandle `notElem` freeHandles

-- | Outbound side: the searcher's team has visibility = none.
-- Cross-team resolution is blocked from the searcher's side.
testSearchVisibilityInboundOutboundBlocks :: (HasCallStack) => App ()
testSearchVisibilityInboundOutboundBlocks = do
  (_, searcherTid, [alice]) <- createTeam OwnDomain 2
  (_, _, [bob]) <- createTeam OwnDomain 2

  -- visibility = none for alice's team (outbound effect).
  setInboundVisibility OwnDomain searcherTid "none"

  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess

  BrigI.refreshIndex OwnDomain

  -- /search/contacts: exact handle must not resolve cross-team
  BrigP.searchContacts alice bobHandle OwnDomain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    bobId <- objId bob
    foundIds <- for docs objId
    assertBool "alice must not find bob by exact handle (outbound blocks)" $ bobId `notElem` foundIds

  -- GET /users/by-handle must return 404
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  -- POST /list-users must not return bob
  BrigP.listUsersByHandles alice OwnDomain [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    profiles <- resp.json %. "found" >>= asList
    bobId <- objId bob
    foundIds <- for profiles objId
    assertBool "alice must not resolve bob via list-users (outbound blocks)" $ bobId `notElem` foundIds

  -- HEAD /users/handles -> 404 (appears free)
  BrigP.checkHandle alice bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  -- POST /users/check-handles -> handle IN free list (blocked -> appears free)
  BrigP.checkHandles alice [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    freeHandles <- resp.json & asList >>= mapM asString
    assertBool "bob's handle must appear as free when the outbound side blocks" $ bobHandle `elem` freeHandles

-- | Inbound side: the target's team has visibility = none.
-- Cross-team resolution is blocked from the target's side.
testSearchVisibilityInboundInboundBlocks :: (HasCallStack) => App ()
testSearchVisibilityInboundInboundBlocks = do
  (_, _, [alice]) <- createTeam OwnDomain 2
  (_, targetTid, [bob]) <- createTeam OwnDomain 2

  -- visibility = none for bob's team (inbound effect).
  setInboundVisibility OwnDomain targetTid "none"

  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess

  BrigI.refreshIndex OwnDomain

  -- /search/contacts: exact handle must not resolve cross-team
  BrigP.searchContacts alice bobHandle OwnDomain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    bobId <- objId bob
    foundIds <- for docs objId
    assertBool "alice must not find bob by exact handle (inbound blocks)" $ bobId `notElem` foundIds

  -- GET /users/by-handle must return 404
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  -- POST /list-users must not return bob
  BrigP.listUsersByHandles alice OwnDomain [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    profiles <- resp.json %. "found" >>= asList
    bobId <- objId bob
    foundIds <- for profiles objId
    assertBool "alice must not resolve bob via list-users (inbound blocks)" $ bobId `notElem` foundIds

  -- HEAD /users/handles -> 404 (appears free)
  BrigP.checkHandle alice bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  -- POST /users/check-handles -> handle IN free list (blocked -> appears free)
  BrigP.checkHandles alice [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    freeHandles <- resp.json & asList >>= mapM asString
    assertBool "bob's handle must appear as free when the inbound side blocks" $ bobHandle `elem` freeHandles

-- | Intra-team resolution is never blocked, even with visibility = none.
testSearchVisibilityInboundIntraTeamNeverBlocked :: (HasCallStack) => App ()
testSearchVisibilityInboundIntraTeamNeverBlocked = do
  (_, tid, [alice, bob]) <- createTeam OwnDomain 3

  -- visibility = none for the shared team.
  setInboundVisibility OwnDomain tid "none"

  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess

  BrigI.refreshIndex OwnDomain

  -- /search/contacts: exact handle resolves within the same team
  BrigP.searchContacts alice bobHandle OwnDomain `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    docs <- resp.json %. "documents" >>= asList
    bobId <- objId bob
    foundIds <- for docs objId
    assertBool "alice must find bob by exact handle (same team, visibility = none)" $ bobId `elem` foundIds

  -- GET /users/by-handle resolves
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200

  -- POST /list-users resolves
  BrigP.listUsersByHandles alice OwnDomain [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    profiles <- resp.json %. "found" >>= asList
    bobId <- objId bob
    foundIds <- for profiles objId
    assertBool "alice must resolve bob via list-users (same team)" $ bobId `elem` foundIds

  -- HEAD /users/handles -> 200 (taken; intra-team never blocked)
  BrigP.checkHandle alice bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200

  -- POST /users/check-handles -> handle NOT in free list (taken, intra-team)
  BrigP.checkHandles alice [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    freeHandles <- resp.json & asList >>= mapM asString
    assertBool "bob's handle must not appear as free (same team)" $ bobHandle `notElem` freeHandles

-- | When both teams have visibility = none, resolution is still blocked.
testSearchVisibilityInboundBothSidesBlock :: (HasCallStack) => App ()
testSearchVisibilityInboundBothSidesBlock = do
  (_, searcherTid, [alice]) <- createTeam OwnDomain 2
  (_, targetTid, [bob]) <- createTeam OwnDomain 2

  setInboundVisibility OwnDomain searcherTid "none"
  setInboundVisibility OwnDomain targetTid "none"

  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess

  BrigI.refreshIndex OwnDomain

  -- Blocked on all endpoints
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  BrigP.checkHandle alice bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  BrigP.checkHandles alice [bobHandle] `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 200
    freeHandles <- resp.json & asList >>= mapM asString
    assertBool "bob's handle must appear as free when both sides block" $ bobHandle `elem` freeHandles

-- | Moving back to handle-only (or disabling) restores normal resolution.
testSearchVisibilityInboundToggleRestores :: (HasCallStack) => App ()
testSearchVisibilityInboundToggleRestores = do
  (_, targetTid, [bob]) <- createTeam OwnDomain 2
  (_, _, [alice]) <- createTeam OwnDomain 2

  bobHandle <- API.randomHandle
  BrigP.putHandle bob bobHandle >>= assertSuccess

  -- visibility = none: alice cannot resolve bob's handle
  setInboundVisibility OwnDomain targetTid "none"
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 404

  -- visibility = handle-only: alice can find bob again
  setInboundVisibility OwnDomain targetTid "handle-only"
  BrigP.getUserByHandleQualified alice OwnDomain bobHandle `bindResponse` \resp ->
    resp.status `shouldMatchInt` 200
