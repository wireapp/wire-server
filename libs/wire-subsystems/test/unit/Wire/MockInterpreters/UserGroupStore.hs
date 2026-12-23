{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- FUTUREWORK: move this next to Postgres interpreter; write integration tests that run random,
-- valid command sequences against both and compare.

module Wire.MockInterpreters.UserGroupStore where

import Control.Lens ((%~), _2)
import Data.Domain (Domain (Domain))
import Data.Id
import Data.Json.Util
import Data.Map qualified as Map
import Data.Qualified
import Data.Text qualified as T
import Data.Time.Clock
import Data.Vector (Vector, fromList)
import GHC.Stack
import Imports
import Polysemy
import Polysemy.Input
import Polysemy.Internal (Append)
import Polysemy.State
import System.Random (StdGen, mkStdGen)
import Wire.API.Pagination
import Wire.API.User
import Wire.API.UserGroup hiding (UpdateUserGroupChannels)
import Wire.API.UserGroup.Pagination
import Wire.MockInterpreters.Now
import Wire.MockInterpreters.Random
import Wire.Sem.Random qualified as Rnd
import Wire.UserGroupStore

type UserGroupInMemState = Map (TeamId, UserGroupId) UserGroup

type UserGroupStoreInMemEffectConstraints r =
  ( Member (State UserGroupInMemState) r,
    Member Rnd.Random r,
    Member MockNow r,
    HasCallStack
  )

type UserGroupStoreInMemEffectStack =
  '[ UserGroupStore,
     State UserGroupInMemState,
     Input (Local ()),
     Rnd.Random,
     State StdGen
   ]

runInMemoryUserGroupStore :: (Member MockNow r) => UserGroupInMemState -> Sem (UserGroupStoreInMemEffectStack `Append` r) a -> Sem r a
runInMemoryUserGroupStore state =
  evalState (mkStdGen 3)
    . randomToStatefulStdGen
    . runInputConst (toLocalUnsafe (Domain "my-domain") ())
    . evalState state
    . userGroupStoreTestInterpreter

userGroupStoreTestInterpreter :: (UserGroupStoreInMemEffectConstraints r, Member (Input (Local ())) r) => InterpreterFor UserGroupStore r
userGroupStoreTestInterpreter =
  interpret $ \case
    CreateUserGroup tid ng mb -> createUserGroupImpl tid ng mb
    GetUserGroup tid gid includeChannels -> getUserGroupImpl tid gid includeChannels
    GetUserGroups tid req -> getUserGroupsImpl tid req
    GetUserGroupsWithMembers tid req -> getUserGroupsWithMembersImpl tid req
    GetUserGroupsForConv cid -> getUserGroupsForConvImpl cid
    UpdateUserGroup tid gid gup -> updateUserGroupImpl tid gid gup
    DeleteUserGroup tid gid -> deleteUserGroupImpl tid gid
    AddUser gid uid -> addUserImpl gid uid
    UpdateUsers gid uids -> updateUsersImpl gid uids
    RemoveUser gid uid -> removeUserImpl gid uid
    AddUserGroupChannels gid convIds -> updateUserGroupChannelsImpl True gid convIds
    UpdateUserGroupChannels gid convIds -> updateUserGroupChannelsImpl False gid convIds
    GetUserGroupChannels tid gid -> getUserGroupChannelsImpl tid gid
    GetUserGroupIdsForUsers uids -> getUserGroupIdsForUsersImpl uids

getUserGroupsForConvImpl :: (UserGroupStoreInMemEffectConstraints r) => ConvId -> Sem r (Vector UserGroup)
getUserGroupsForConvImpl cid = do
  st <- get @UserGroupInMemState
  let belongs ug = maybe False (elem cid . fmap Data.Qualified.qUnqualified) ug.channels
      groups = filter belongs (snd <$> Map.toList st)
  pure (fromList groups)

getUserGroupIdsForUsersImpl :: (UserGroupStoreInMemEffectConstraints r) => [UserId] -> Sem r (Map UserId [UserGroupId])
getUserGroupIdsForUsersImpl uids = do
  st <- get @UserGroupInMemState
  let ugs = snd <$> Map.assocs st
  pure $ Map.fromList $ (\uid -> (uid, id_ <$> filter (\ug -> uid `elem` ug.members.runIdentity) ugs)) <$> uids

updateUsersImpl :: (UserGroupStoreInMemEffectConstraints r) => UserGroupId -> Vector UserId -> Sem r ()
updateUsersImpl gid uids = do
  let f :: Maybe UserGroup -> Maybe UserGroup
      f Nothing = Nothing
      f (Just g) = Just (g {members = Identity . fromList . nub $ toList uids} :: UserGroup)

  modifyUserGroupsGidOnly gid (Map.alter f)

createUserGroupImpl :: (UserGroupStoreInMemEffectConstraints r) => TeamId -> NewUserGroup -> ManagedBy -> Sem r UserGroup
createUserGroupImpl tid nug managedBy = do
  now <- get @UTCTime
  gid <- Id <$> Rnd.uuid
  let ug =
        UserGroup_
          { id_ = gid,
            name = nug.name,
            members = Identity nug.members,
            channels = mempty,
            membersCount = Nothing,
            channelsCount = Nothing,
            managedBy = managedBy,
            createdAt = toUTCTimeMillis now
          }

  modify (Map.insert (tid, gid) ug)
  pure ug

getUserGroupImpl :: (UserGroupStoreInMemEffectConstraints r) => TeamId -> UserGroupId -> Bool -> Sem r (Maybe UserGroup)
getUserGroupImpl tid gid includeChannels = fmap (filterChannels includeChannels) . Map.lookup (tid, gid) <$> get @UserGroupInMemState

filterChannels :: Bool -> UserGroup -> UserGroup
filterChannels includeChannels ug =
  if includeChannels
    then (ug :: UserGroup) {channelsCount = Just $ maybe 0 length ug.channels}
    else (ug :: UserGroup) {channels = mempty}

getUserGroupsImpl :: (UserGroupStoreInMemEffectConstraints r) => TeamId -> UserGroupPageRequest -> Sem r UserGroupPage
getUserGroupsImpl tid req = do
  UserGroupPage pages count <- getUserGroupsWithMembersImpl tid req
  pure $ UserGroupPage (map removeMembers pages) count
  where
    removeMembers :: UserGroup -> UserGroupMeta
    removeMembers UserGroup_ {..} = UserGroup_ {members = Const (), ..}

getUserGroupsWithMembersImpl :: (UserGroupStoreInMemEffectConstraints r) => TeamId -> UserGroupPageRequest -> Sem r UserGroupPageWithMembers
getUserGroupsWithMembersImpl tid UserGroupPageRequest {..} = do
  meta <- ((snd <$>) . sieve . fmap (_2 %~ (filterChannels includeChannels)) . Map.toList) <$> get @UserGroupInMemState
  pure $ UserGroupPage meta (length meta)
  where
    sieve,
      dropAfterPageSize,
      dropBeforeStart,
      orderByKeys,
      narrowToName,
      narrowToManagedBy,
      narrowToTeam ::
        [((TeamId, UserGroupId), UserGroup)] -> [((TeamId, UserGroupId), UserGroup)]

    sieve =
      dropAfterPageSize
        . dropBeforeStart
        . orderByKeys
        . narrowToName
        . narrowToManagedBy
        . narrowToTeam

    narrowToTeam = filter (\((thisTid, _), _) -> thisTid == tid)

    narrowToManagedBy =
      filter (\(_, ug) -> maybe True (== ug.managedBy) managedByFilter)

    narrowToName = case nameFilter of
      Nothing -> Imports.id
      -- Approximates Postgres `ILIKE` with a libc locale: lowercases per character
      -- (unlike `T.toLower`). Postgres folds by DB locale (`C` locale: ASCII only).
      Just (GroupNameContains needle) -> filter ((lower needle `T.isInfixOf`) . lowerName)
      Just (GroupNameEquals name) -> filter ((lower name ==) . lowerName)
      where
        lower = T.map toLower
        lowerName (_, grp) = lower (userGroupNameToText grp.name)

    orderByKeys = Imports.sortBy cmp
      where
        cmp (_, ug) (_, ug') = case (paginationState, sortOrder) of
          (PaginationSortByName _, Asc) -> (n, i) `compare` (n', i')
          (PaginationSortByName _, Desc) -> (n', i') `compare` (n, i)
          (PaginationSortByCreatedAt _, Asc) -> (c, i) `compare` (c', i')
          (PaginationSortByCreatedAt _, Desc) -> (c', i') `compare` (c, i)
          (PaginationOffset _, Asc) -> i `compare` i'
          (PaginationOffset _, Desc) -> i' `compare` i
          where
            n = ug.name
            n' = ug'.name
            i = ug.id_
            i' = ug'.id_
            c = ug.createdAt
            c' = ug'.createdAt

    dropBeforeStart = do
      case paginationState of
        PaginationOffset n -> drop (fromIntegral n)
        _ -> dropWhile sqlConds
      where
        sqlConds :: ((TeamId, UserGroupId), UserGroup) -> Bool
        sqlConds ((_, _), row) =
          case (paginationState, sortOrder) of
            (PaginationSortByName (Just (name, tieBreaker)), Asc) ->
              (name, tieBreaker) >= (userGroupNameToText row.name, row.id_)
            (PaginationSortByName (Just (name, tieBreaker)), Desc) ->
              (name, tieBreaker) <= (userGroupNameToText row.name, row.id_)
            (PaginationSortByCreatedAt (Just (ts, tieBreaker)), Asc) ->
              (ts, tieBreaker) >= (fromUTCTimeMillis row.createdAt, row.id_)
            (PaginationSortByCreatedAt (Just (ts, tieBreaker)), Desc) ->
              (ts, tieBreaker) <= (fromUTCTimeMillis row.createdAt, row.id_)
            (_, _) -> False

    dropAfterPageSize = take (pageSizeToInt pageSize)

updateUserGroupImpl :: (UserGroupStoreInMemEffectConstraints r) => TeamId -> UserGroupId -> UserGroupUpdate -> Sem r (Maybe ())
updateUserGroupImpl tid gid (UserGroupUpdate newName) = do
  exists <- getUserGroupImpl tid gid False
  let f :: Maybe UserGroup -> Maybe UserGroup
      f Nothing = Nothing
      f (Just g) = Just (g {name = newName} :: UserGroup)

  modify (Map.alter f (tid, gid))
  pure $ exists $> ()

deleteUserGroupImpl :: (UserGroupStoreInMemEffectConstraints r) => TeamId -> UserGroupId -> Sem r (Maybe ())
deleteUserGroupImpl tid gid = do
  exists <- getUserGroupImpl tid gid False
  modify (Map.delete (tid, gid))
  pure $ exists $> ()

addUserImpl :: (UserGroupStoreInMemEffectConstraints r) => UserGroupId -> UserId -> Sem r ()
addUserImpl gid uid = do
  let f :: Maybe UserGroup -> Maybe UserGroup
      f Nothing = Nothing
      f (Just g) = Just (g {members = Identity . fromList . nub $ uid : toList (runIdentity g.members)} :: UserGroup)

  modifyUserGroupsGidOnly gid (Map.alter f)

removeUserImpl :: (UserGroupStoreInMemEffectConstraints r) => UserGroupId -> UserId -> Sem r ()
removeUserImpl gid uid = do
  let f :: Maybe UserGroup -> Maybe UserGroup
      f Nothing = Nothing
      f (Just g) = Just (g {members = Identity . fromList $ toList (runIdentity g.members) \\ [uid]} :: UserGroup)

  modifyUserGroupsGidOnly gid (Map.alter f)

updateUserGroupChannelsImpl ::
  (UserGroupStoreInMemEffectConstraints r, Member (Input (Local ())) r) =>
  Bool ->
  UserGroupId ->
  Vector ConvId ->
  Sem r ()
updateUserGroupChannelsImpl appendOnly gid convIds = do
  qualifyLocal <- qualifyAs <$> input
  let f :: UserGroup -> UserGroup
      f g =
        g
          { channels =
              Just $
                newQualifiedConvIds <> if appendOnly then fromMaybe mempty g.channels else mempty,
            channelsCount = Just $ length convIds
          } ::
          UserGroup
      newQualifiedConvIds = tUntagged . qualifyLocal <$> convIds

  modifyUserGroupsGidOnly gid (Map.alter $ fmap f)

listUserGroupChannelsImpl ::
  (UserGroupStoreInMemEffectConstraints r) =>
  UserGroupId ->
  Sem r (Vector ConvId)
listUserGroupChannelsImpl gid =
  foldMap (fmap qUnqualified) . ((.channels) . snd <=< find ((== gid) . snd . fst) . Map.toList)
    <$> get @(Map (TeamId, UserGroupId) UserGroup)

getUserGroupChannelsImpl ::
  (UserGroupStoreInMemEffectConstraints r) =>
  TeamId ->
  UserGroupId ->
  Sem r (Maybe (Vector ConvId))
getUserGroupChannelsImpl tid gid = do
  st <- get @UserGroupInMemState
  pure $ case st Map.!? (tid, gid) of
    Nothing -> Nothing
    Just ug -> fmap (fmap qUnqualified) ug.channels

----------------------------------------------------------------------

modifyUserGroupsGidOnly ::
  forall r m.
  (UserGroupStoreInMemEffectConstraints r, m ~ Map (TeamId, UserGroupId) UserGroup) =>
  UserGroupId ->
  ((TeamId, UserGroupId) -> m -> m) ->
  Sem r ()
modifyUserGroupsGidOnly gid u = do
  modify $ \ms -> case filter (\(_, gid') -> gid' == gid) (Map.keys ms) of
    [] -> ms
    [fullKey] -> u fullKey ms
    bad -> error $ "uuid clash: " <> show bad
