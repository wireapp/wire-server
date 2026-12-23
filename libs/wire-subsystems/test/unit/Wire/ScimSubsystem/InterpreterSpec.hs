{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-incomplete-uni-patterns -Wno-incomplete-patterns -Wno-orphans #-}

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

module Wire.ScimSubsystem.InterpreterSpec (spec) where

import Data.Id
import Data.Json.Util
import Data.Range (Range, fromRange)
import Data.Text qualified as Text
import Imports
import Network.HTTP.Types.Status (internalServerError500)
import Network.URI
import Network.Wai.Utilities.Error qualified as Wai
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.Internal.Kind
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Web.Scim.Class.Group qualified as Group
import Web.Scim.Class.Group qualified as SCG
import Web.Scim.Filter qualified as Scim
import Web.Scim.Schema.Common qualified as Common
import Web.Scim.Schema.ListResponse qualified as Scim
import Web.Scim.Schema.Meta qualified as Common
import Web.Scim.Schema.Schema qualified as Scim
import Wire.API.Routes.Internal.Brig (GetBy (..))
import Wire.API.Team.Member as TM
import Wire.API.User as User
import Wire.API.User.Scim
import Wire.API.UserGroup
import Wire.API.UserGroup.Pagination (GroupNameFilter (..))
import Wire.BrigAPIAccess (BrigAPIAccess (..))
import Wire.MockInterpreters
import Wire.ScimSubsystem
import Wire.ScimSubsystem.Interpreter
import Wire.StoredUser
import Wire.UserGroupSubsystem qualified as UGS
import Wire.UserGroupSubsystem.Interpreter qualified as UGS
import Wire.UserGroupSubsystem.InterpreterSpec qualified as UGS

type AllDependencies =
  [ ScimSubsystem,
    Input ScimSubsystemConfig,
    Error ScimSubsystemError,
    BrigAPIAccess,
    UGS.UserGroupSubsystem
  ]
    `Append` UGS.AllDependencies

runDependencies ::
  forall a.
  (HasCallStack) =>
  [StoredUser] ->
  Map TeamId [TeamMember] ->
  Sem AllDependencies a ->
  Either ScimSubsystemError a
runDependencies initialUsers initialTeams =
  either (error . show) Imports.id . runDependenciesSafe initialUsers initialTeams

runDependenciesSafe ::
  forall a.
  (HasCallStack) =>
  [StoredUser] ->
  Map TeamId [TeamMember] ->
  Sem AllDependencies a ->
  Either UGS.LocalErrors (Either ScimSubsystemError a)
runDependenciesSafe initialUsers initialTeams =
  run
    . UGS.runLocalErrors
    . UGS.interpretDependencies initialUsers initialTeams
    . UGS.interpretUserGroupSubsystem
    . mockBrigAPIAccess initialUsers
    . runError
    . runInputConst (ScimSubsystemConfig scimBaseUri)
    . interpretScimSubsystem
  where
    scimBaseUri :: Common.URI
    scimBaseUri = Common.URI . fromJust . parseURI $ "http://nowhere.net/scim/v2"

    -- Mock BrigAPIAccess interpreter for tests
    mockBrigAPIAccess :: (Member UGS.UserGroupSubsystem r) => [StoredUser] -> InterpreterFor BrigAPIAccess r
    mockBrigAPIAccess users = interpret $ \case
      CreateGroupInternal managedBy teamId creatorUserId newGroup -> do
        Right <$> UGS.createGroupInternal managedBy teamId creatorUserId newGroup
      GetAccountsBy getBy -> do
        pure . map (mkUserFromStored testDomain testLocale) $ filter (\u -> u.id `elem` getBy.getByUserId) users
      GetGroupInternal tid gid False -> do
        UGS.getGroupInternal tid gid False
      GetGroupsInternal tid nameFilter managedBy startIndex mbCount ->
        UGS.getGroupsInternal tid nameFilter managedBy startIndex mbCount
      DeleteGroupInternal managedBy teamId groupId ->
        UGS.deleteGroupManaged managedBy teamId groupId $> Right ()
      _ -> error "Unimplemented BrigAPIAccess operation in mock"

instance Arbitrary Group.Group where
  arbitrary = do
    name <- Text.pack . take 4000 <$> ((:) <$> arbitrary <*> arbitrary)
    pure
      Group.Group
        { schemas = ["urn:ietf:params:scim:schemas:core:2.0:Group"],
          displayName = name,
          members = []
        }

mkScimGroupMember :: StoredUser -> Group.Member
mkScimGroupMember (idToText . (.id) -> value) =
  let typ = "User"
      ref = "$schema://$host.$domain/scim/vs/Users/$uuid" -- not a real URI, just a string for testing.
   in Group.Member {..}

mkGroup :: Text -> Group.Group
mkGroup name = Group.Group {schemas = [], displayName = name, members = []}

-- | A group name and an @eq@ filter value that differ only in case.
caseVariants :: Gen (Text, Text)
caseVariants = do
  (name, filterName) <- elements [("İstanbul", "istanbul"), ("Équipe", "équipe"), ("ZÜRICH", "zürich"), ("ΟΜΆΔΑ", "ομάδα")]
  suffix <- Text.pack <$> listOf (arbitraryUnicodeChar `suchThat` isAlphaNum)
  pure (name <> suffix, filterName <> Text.map toLower suffix)

displayNameFilter :: Scim.CompareOp -> Text -> Scim.Filter
displayNameFilter compareOp =
  Scim.FilterAttrCompare
    (Scim.topLevelAttrPath "displayName")
    compareOp
    . Scim.ValString

-- | Simulate a brig that predates the @nameEquals@ query param (rolling
-- deploy): it ignores 'GroupNameEquals' and returns all groups.
-- ScimSubsystem is interpreted here so its brig calls can be rewritten,
-- then forwarded to the regular brig mock.
withLegacyBrig :: Sem AllDependencies a -> Sem AllDependencies a
withLegacyBrig =
  raise
    . subsume @BrigAPIAccess
    . rewrite dropNameEquals
    . interpretScimSubsystem
    . raiseUnder @BrigAPIAccess
  where
    dropNameEquals :: BrigAPIAccess m x -> BrigAPIAccess m x
    dropNameEquals = \case
      GetGroupsInternal tid (Just (GroupNameEquals _)) managedBy startIndex mbCount ->
        GetGroupsInternal tid Nothing managedBy startIndex mbCount
      other -> other

-- | Operators 'scimFilterToNameFilter' does not support.
unsupportedOp :: Gen Scim.CompareOp
unsupportedOp = elements $ filter (`notElem` [Scim.OpCo, Scim.OpEq]) [minBound ..]

spec :: Spec
spec = UGS.timeoutHook $ describe "ScimSubsystem.Interpreter" $ do
  describe "scimCreateUserGroup, scimGetUserGroup" $ do
    prop "creates a group returns it" $ \(team :: UGS.ArbitraryTeam) (newScimGroup_ :: Group.Group) ->
      let newScimGroup =
            newScimGroup_
              { Group.members =
                  let scimMembers = filter (\u -> u.managedBy == Just ManagedByScim) (UGS.allUsers team)
                   in mkScimGroupMember <$> scimMembers
              }
          resultOrError = do
            runDependencies (UGS.allUsers team) (UGS.galleyTeam team) $ do
              createdGroup :: Group.StoredGroup SparTag <- scimCreateUserGroup team.tid newScimGroup
              retrievedGroupScimAPI :: SCG.StoredGroup SparTag <- scimGetUserGroup team.tid createdGroup.thing.id
              retrievedGroupPublicAPI :: Maybe UserGroup <- UGS.getGroup (UGS.ownerId team) createdGroup.thing.id False
              pure (createdGroup, retrievedGroupScimAPI, retrievedGroupPublicAPI)
       in case resultOrError of
            Left err -> counterexample ("Left: " ++ show err) False
            Right (createdGroup, retrievedGroupScimAPI, retrievedGroupPublicAPI) ->
              createdGroup === retrievedGroupScimAPI
                .&&. case retrievedGroupPublicAPI of
                  Nothing -> counterexample "*** group not found over public api" False
                  Just grp ->
                    createdGroup.thing.id === grp.id_
                      .&&. createdGroup.thing.value.displayName === userGroupNameToText grp.name
                      .&&. Nothing === grp.channels
                      .&&. Nothing === grp.membersCount
                      .&&. Nothing === grp.channelsCount
                      .&&. ManagedByScim === grp.managedBy
                      .&&. toUTCTimeMillis createdGroup.meta.created === grp.createdAt
                      .&&. ( nub ((.typ) <$> createdGroup.thing.value.members)
                               === ["User" | not $ null createdGroup.thing.value.members]
                           )
                      .&&. ( sort ((.value) <$> createdGroup.thing.value.members)
                               === sort (toList $ idToText <$> runIdentity grp.members)
                           )

    prop "does not allow non-scim members" $ \team newScimGroup_ -> do
      let newScimGroup = newScimGroup_ {Group.members = mkScimGroupMember <$> groupMembers}
          groupMembers = take 2 (UGS.allUsers team)
          have =
            runDependencies (UGS.allUsers team) (UGS.galleyTeam team) $ do
              scimCreateUserGroup team.tid newScimGroup

          want =
            if all (\u -> u.managedBy == Just ManagedByScim) groupMembers
              then isRight
              else isLeft
      unless (want have) do
        expectationFailure . show $ ((.managedBy) <$> UGS.allUsers team)

  describe "scimFilterToNameFilter" $ do
    prop "accepts displayName co" $ \(name :: Text) ->
      scimFilterToNameFilter (displayNameFilter Scim.OpCo name) === Right (GroupNameContains name)
    prop "accepts displayName eq" $ \(name :: Text) ->
      scimFilterToNameFilter (displayNameFilter Scim.OpEq name) === Right (GroupNameEquals name)
    prop "rejects other operators" $ \(name :: Text) ->
      forAll unsupportedOp $ \compareOp ->
        isLeft (scimFilterToNameFilter (displayNameFilter compareOp name))
    prop "rejects other attributes" $ \(name :: Text) ->
      isLeft . scimFilterToNameFilter $
        Scim.FilterAttrCompare (Scim.topLevelAttrPath "externalId") Scim.OpCo (Scim.ValString name)
    prop "accepts the Group schema" $ \(name :: Text) ->
      scimFilterToNameFilter
        (Scim.FilterAttrCompare (Scim.AttrPath (Just Scim.Group20) "displayName" Nothing) Scim.OpEq (Scim.ValString name))
        === Right (GroupNameEquals name)
    prop "rejects the User schema" $ \(name :: Text) ->
      isLeft . scimFilterToNameFilter $
        Scim.FilterAttrCompare (Scim.AttrPath (Just Scim.User20) "displayName" Nothing) Scim.OpEq (Scim.ValString name)
    prop "rejects sub-attributes of displayName" $ \(name :: Text) ->
      forAll (elements [Scim.OpCo, Scim.OpEq]) $ \compareOp ->
        isLeft . scimFilterToNameFilter $
          Scim.FilterAttrCompare
            (Scim.AttrPath Nothing "displayName" (Just (Scim.SubAttr "value")))
            compareOp
            (Scim.ValString name)

  describe "scimGetUserGroups" $ do
    -- 3996: leave room for the decoy suffix within the 4000-char name limit
    prop "finds groups by displayName eq" $
      \(team :: UGS.ArbitraryTeam) ((fromRange -> name) :: Range 1 3996 Text) ->
        let eqFilter = displayNameFilter Scim.OpEq name
            have =
              runDependencies (UGS.allUsers team) (UGS.galleyTeam team) $ do
                target :: SCG.StoredGroup SparTag <- scimCreateUserGroup team.tid (mkGroup name)
                -- Decoy: would match if `eq` were treated as substring (`co`) search.
                _decoy <- scimCreateUserGroup team.tid (mkGroup (name <> "-old"))
                found :: Scim.ListResponse (SCG.StoredGroup SparTag) <-
                  scimGetUserGroups team.tid (Just eqFilter) Nothing Nothing
                pure ((.thing.id) <$> found.resources, [target.thing.id])
         in case have of
              Left err -> counterexample ("Left: " <> show err) False
              Right (found, want) -> found === want

    prop "eq fails if a legacy brig ignores nameEquals and returns non-matching groups" $
      \(team :: UGS.ArbitraryTeam) ((fromRange -> name) :: Range 1 3996 Text) ->
        let have =
              runDependencies (UGS.allUsers team) (UGS.galleyTeam team) . withLegacyBrig $ do
                _target :: SCG.StoredGroup SparTag <- scimCreateUserGroup team.tid (mkGroup name)
                _decoy :: SCG.StoredGroup SparTag <- scimCreateUserGroup team.tid (mkGroup (name <> "-old"))
                scimGetUserGroups team.tid (Just (displayNameFilter Scim.OpEq name)) Nothing Nothing
            want =
              ScimSubsystemInternal $
                Wai.mkError internalServerError500 "server-error" "Group name filter was not applied, please retry"
         in void have === Left want

    prop "finds groups by displayName eq when names differ only in case" $
      \(team :: UGS.ArbitraryTeam) ->
        forAll caseVariants $ \(name, filterName) ->
          let have =
                runDependencies (UGS.allUsers team) (UGS.galleyTeam team) $ do
                  target :: SCG.StoredGroup SparTag <- scimCreateUserGroup team.tid (mkGroup name)
                  found :: Scim.ListResponse (SCG.StoredGroup SparTag) <-
                    scimGetUserGroups team.tid (Just (displayNameFilter Scim.OpEq filterName)) Nothing Nothing
                  pure ((.thing.id) <$> found.resources, [target.thing.id])
           in case have of
                Left err -> counterexample ("Left: " <> show err) False
                Right (found, want) -> found === want

    prop "rejects unsupported filters with ScimSubsystemInvalidFilter" $
      \(team :: UGS.ArbitraryTeam) (name :: Text) ->
        forAll unsupportedOp $ \compareOp ->
          let filter' = displayNameFilter compareOp name
              have =
                runDependencies (UGS.allUsers team) (UGS.galleyTeam team) $
                  scimGetUserGroups team.tid (Just filter') Nothing Nothing
           in void have === Left (ScimSubsystemInvalidFilter (Scim.renderFilter filter'))

  describe "scimDeleteUserGroup" $ do
    prop "deletes a SCIM-managed group" $ \(team :: UGS.ArbitraryTeam) (newScimGroup_ :: Group.Group) ->
      let newScimGroup =
            newScimGroup_
              { Group.members =
                  let scimUsers = filter (\u -> u.managedBy == Just ManagedByScim) (UGS.allUsers team)
                   in mkScimGroupMember <$> scimUsers
              }
          resultOrError = do
            runDependencies (UGS.allUsers team) (UGS.galleyTeam team) $ do
              -- Create a SCIM group
              createdGroup :: Group.StoredGroup SparTag <- scimCreateUserGroup team.tid newScimGroup
              -- Delete it
              scimDeleteUserGroup team.tid createdGroup.thing.id
              -- Verify it's gone
              retrievedGroup :: Maybe UserGroup <- UGS.getGroup (UGS.ownerId team) createdGroup.thing.id False
              pure retrievedGroup
       in case resultOrError of
            Left err -> counterexample ("Left: " ++ show err) False
            Right retrievedGroup -> retrievedGroup === Nothing

    it "fails to delete non-SCIM-managed groups" $ do
      team :: UGS.ArbitraryTeam <- generate arbitrary
      let ugName = either (error . show) Imports.id $ userGroupNameFromText "test-group"
      let newGroup = NewUserGroup {name = ugName, members = mempty}
      let have =
            runDependenciesSafe (UGS.allUsers team) (UGS.galleyTeam team) $ do
              -- Create non-SCIM group
              group' <- UGS.createGroup (UGS.ownerId team) newGroup
              -- Try to delete via SCIM (should fail)
              scimDeleteUserGroup team.tid group'.id_
      have `shouldSatisfy` isLeft

    it "works to delete non-existent groups" $ do
      team :: UGS.ArbitraryTeam <- generate arbitrary
      randomGroupId <- generate arbitrary
      let have =
            runDependenciesSafe (UGS.allUsers team) (UGS.galleyTeam team) $ do
              scimDeleteUserGroup team.tid randomGroupId
      have `shouldSatisfy` isRight
