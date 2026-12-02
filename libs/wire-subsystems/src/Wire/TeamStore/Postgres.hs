-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option) any
-- later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
-- FOR A PARTICULAR PURPOSE.  See the GNU Affero General Public License for more
-- details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program.  If not, see <https://www.gnu.org/licenses/>.

-- | PostgreSQL interpreter for 'TeamStore'.
--
-- Mirrors the Cassandra interpreter (Wire.TeamStore.Cassandra) over the two
-- tables @team@ and @team_member@ (see
-- @postgres-migrations/20261130100700-team-store.sql@). User -> team lookups
-- (kept in their own table in Cassandra) use the @team_member_user_idx@ index;
-- billing members and team admins (own tables in Cassandra as well) are
-- permission queries on @team_member@.
--
-- Cassandra writetimes that are consumed by the API are replaced by
-- explicitly maintained @*_time@ columns: @team.status_time@ (set whenever the
-- status is written) is served as @TeamData.tdStatusTime@, @team.binding_time@
-- (set on team creation) as 'TeamCreationTime', and
-- @team_member.perms_write_time@ (set whenever the permissions are written) as
-- 'Info.permissionsWriteTime'.
--
-- Rows that fail to decode are dropped silently (absent) instead of failing the
-- request — rows are only written through this interpreter, so a decode
-- failure indicates schema drift.
module Wire.TeamStore.Postgres
  ( interpretTeamStoreToPostgres,
    setUserLegalHoldStatus,
    teamMemberKeysetPage,
  )
where

import Control.Error (lastMay)
import Control.Lens ((.~), (^.), (^?), _1, _2, _Just)
import Data.Id
import Data.Json.Util (UTCTimeMillis (..), toUTCTimeMillis)
import Data.LegalHold
  ( UserLegalHoldStatus (..),
    defUserLegalHoldStatus,
  )
import Data.Map.Strict qualified as Map
import Data.Range
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time.Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.UUID (UUID)
import Data.UUID.V4 (nextRandom)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Hasql.Session (Session)
import Hasql.Session qualified as Session
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Hasql.Transaction qualified as Transaction
import Hasql.Transaction.Sessions (IsolationLevel (ReadCommitted), Mode (Write))
import Imports
import Polysemy
import Polysemy.TinyLog
import Wire.API.PostgresMarshall (PostgresMarshall (..), PostgresUnmarshall (..))
import Wire.API.Routes.Internal.Galley.TeamsIntra
import Wire.API.Team
import Wire.API.Team.Member
import Wire.API.Team.Member.Info qualified as Info
import Wire.API.Team.Permission (Perm (SetBilling), Permissions, permsToInt, self)
import Wire.API.Team.Role (Role (RoleAdmin))
import Wire.API.Team.SearchVisibility
import Wire.ConversationStore (ConversationStore)
import Wire.ConversationStore qualified as E
import Wire.Postgres
import Wire.TeamStore (TeamStore (..))
import Wire.Util (logEffect)

userLegalHoldStatusToInt32 :: UserLegalHoldStatus -> Int32
userLegalHoldStatusToInt32 = \case
  UserLegalHoldDisabled -> 0
  UserLegalHoldPending -> 1
  UserLegalHoldEnabled -> 2
  UserLegalHoldNoConsent -> 3

userLegalHoldStatusFromInt32 :: Int32 -> Either Text UserLegalHoldStatus
userLegalHoldStatusFromInt32 = \case
  0 -> Right UserLegalHoldDisabled
  1 -> Right UserLegalHoldPending
  2 -> Right UserLegalHoldEnabled
  3 -> Right UserLegalHoldNoConsent
  n -> Left ("invalid user legal hold status: " <> Text.pack (show n))

permissionsToPair :: Permissions -> (Int64, Int64)
permissionsToPair = postgresMarshall

pairToPermissions :: (Int64, Int64) -> Either Text Permissions
pairToPermissions = postgresUnmarshall

iconToText :: Icon -> Text
iconToText = postgresMarshall

iconFromText :: Text -> Either Text Icon
iconFromText = postgresUnmarshall

--------------------------------------------------------------------------------
-- interpreter

interpretTeamStoreToPostgres ::
  ( PGConstraints r,
    Member TinyLog r,
    Member ConversationStore r
  ) =>
  Sem (TeamStore ': r) a ->
  Sem r a
interpretTeamStoreToPostgres = interpret $ \case
  CreateTeamMember tid mem -> do
    logEffect "TeamStore.CreateTeamMember"
    addTeamMember tid mem
  SetTeamMemberPermissions perm0 tid uid perm1 -> do
    logEffect "TeamStore.SetTeamMemberPermissions"
    updateTeamMember perm0 tid uid perm1
  CreateTeam t uid n i k b -> do
    logEffect "TeamStore.CreateTeam"
    createTeam t uid n i k b
  DeleteTeamMember tid uid -> do
    logEffect "TeamStore.DeleteTeamMember"
    removeTeamMember tid uid
  GetBillingTeamMembers tid -> do
    logEffect "TeamStore.GetBillingTeamMembers"
    map Id . V.toList <$> runStatement (toUUID tid, setBillingMask) listBillingTeamMembersStatement
  GetTeamAdmins tid -> do
    logEffect "TeamStore.GetTeamAdmins"
    map Id . V.toList <$> runStatement (toUUID tid, adminMask, adminMask) listTeamAdminsStatement
  GetTeam tid -> do
    logEffect "TeamStore.GetTeam"
    getTeam tid
  GetTeamName tid -> do
    logEffect "TeamStore.GetTeamName"
    runStatement (toUUID tid) selectTeamNameStatement
  SelectTeams uid tids -> do
    logEffect "TeamStore.SelectTeams"
    teamIdsOf uid tids
  GetTeamMember tid uid -> do
    logEffect "TeamStore.GetTeamMember"
    teamMember tid uid
  GetTeamMembers tid -> do
    logEffect "TeamStore.GetTeamMembers"
    teamMembersCollected tid
  GetTeamMembersWithLimit tid n -> do
    logEffect "TeamStore.GetTeamMembersWithLimit"
    teamMembersWithLimit tid n
  SelectTeamMembers tid uids -> do
    logEffect "TeamStore.SelectTeamMembers"
    teamMembersLimited tid uids
  SelectTeamMemberInfos tid uids -> do
    logEffect "TeamStore.SelectTeamMemberInfos"
    teamMemberInfos tid uids
  GetUserTeams uid -> do
    logEffect "TeamStore.GetUserTeams"
    map Id . V.toList <$> runStatement (toUUID uid) selectUserTeamsStatement
  GetUsersTeams uids -> do
    logEffect "TeamStore.GetUsersTeams"
    usersTeams uids
  GetOneUserTeam uid -> do
    logEffect "TeamStore.GetOneUserTeam"
    fmap Id <$> runStatement (toUUID uid) selectOneUserTeamStatement
  GetTeamsBindings tids -> do
    logEffect "TeamStore.GetTeamsBindings"
    rows <- runStatement (V.fromList (toUUID <$> tids)) selectTeamBindingsInStatement
    -- Preserve the input order and the Cassandra semantics: teams without a
    -- row are skipped.
    let byId = Map.fromList (V.toList rows)
    pure $
      mapMaybe
        ( \tid -> do
            t <- Map.lookup (toUUID tid) byId
            either (const Nothing) Just (unmarshalTeamBinding t)
        )
        tids
  GetTeamBinding tid -> do
    logEffect "TeamStore.GetTeamBinding"
    getTeamBinding tid
  GetTeamCreationTime tid -> do
    logEffect "TeamStore.GetTeamCreationTime"
    mres <- runStatement (toUUID tid) selectTeamCreationTimeStatement
    -- Mirrors the Cassandra read: Nothing when the row is absent or when
    -- Cassandra had no writetime(binding) (NULL binding_time) — never
    -- fabricated.
    pure $
      do
        mt <- mres
        t <- mt
        pure (TeamCreationTime (round (utcTimeToPOSIXSeconds t * 1_000_000)))
  DeleteTeam tid -> do
    logEffect "TeamStore.DeleteTeam"
    deleteTeam tid
  SetTeamData tid upd -> do
    logEffect "TeamStore.SetTeamData"
    updateTeam tid upd
  SetTeamStatus tid st -> do
    logEffect "TeamStore.SetTeamStatus"
    runStatement (marshalTeamStatus st, toUUID tid) updateTeamStatusStatement
  GetSearchVisibility tid -> do
    logEffect "TeamStore.GetSearchVisibility"
    getSearchVisibility tid
  SetSearchVisibility tid value -> do
    logEffect "TeamStore.SetSearchVisibility"
    runStatement (marshalSearchVisibility value, toUUID tid) updateSearchVisibilityStatement
  ResetSearchVisibility tid -> do
    logEffect "TeamStore.ResetSearchVisibility"
    runStatement (marshalSearchVisibility SearchVisibilityStandard, toUUID tid) updateSearchVisibilityStatement

--------------------------------------------------------------------------------
-- shared conversions

-- | The enums are stored as @int4@ with the Cassandra values ('PostgresMarshall Int32').
marshalTeamStatus :: TeamStatus -> Int32
marshalTeamStatus = postgresMarshall

unmarshalTeamStatus :: Int32 -> Either Text TeamStatus
unmarshalTeamStatus = postgresUnmarshall

marshalTeamBinding :: TeamBinding -> Int32
marshalTeamBinding = postgresMarshall

unmarshalTeamBinding :: Int32 -> Either Text TeamBinding
unmarshalTeamBinding = postgresUnmarshall

marshalSearchVisibility :: TeamSearchVisibility -> Int32
marshalSearchVisibility = postgresMarshall

unmarshalSearchVisibility :: Int32 -> Either Text TeamSearchVisibility
unmarshalSearchVisibility = postgresUnmarshall

--------------------------------------------------------------------------------
-- team

createTeam ::
  (PGConstraints r) =>
  Maybe TeamId ->
  UserId ->
  Range 1 256 Text ->
  Icon ->
  Maybe (Range 1 256 Text) ->
  TeamBinding ->
  Sem r Team
createTeam mtid uid n i k b = do
  tid <- embed @IO (maybe (Id <$> liftIO nextRandom) pure mtid)
  runStatement
    ( toUUID tid,
      toUUID uid,
      fromRange n,
      iconToText i,
      fromRange <$> k,
      marshalTeamStatus (initialStatus b),
      marshalTeamBinding b
    )
    insertTeamStatement
  pure (newTeam tid uid (fromRange n) i b & teamIconKey .~ (fromRange <$> k))
  where
    initialStatus Binding = PendingActive
    initialStatus NonBinding = Active

-- | The @team@ row as decoded from Postgres.
data TeamRow = TeamRow
  { trCreator :: UUID,
    trName :: Text,
    trIcon :: Text,
    trIconKey :: Maybe Text,
    trStatus :: Maybe Int32,
    trStatusTime :: Maybe UTCTime,
    trBinding :: Maybe Int32,
    trSplashScreen :: Maybe Text
  }

toTeamData :: UUID -> TeamRow -> Either Text TeamData
toTeamData tid tr = do
  statusTxt <- maybe (Left "team row: missing status") Right tr.trStatus
  status <- unmarshalTeamStatus statusTxt
  bindingTxt <- maybe (Left "team row: missing binding") Right tr.trBinding
  binding <- unmarshalTeamBinding bindingTxt
  icon <- iconFromText tr.trIcon
  splash <- traverse iconFromText tr.trSplashScreen
  let team =
        newTeam (Id tid) (Id tr.trCreator) tr.trName icon binding
          & teamId .~ Id tid
          & teamIconKey .~ tr.trIconKey
          & teamSplashScreen .~ fromMaybe DefaultIcon splash
  pure (TeamData team status tr.trStatusTime)

getTeam :: (PGConstraints r) => TeamId -> Sem r (Maybe TeamData)
getTeam tid = do
  mrow <- runStatement (toUUID tid) selectTeamStatement
  pure $ case mrow of
    Just (creator, name, icon, iconKey, status, statusTime, binding, splashScreen) ->
      either (const Nothing) Just $
        toTeamData
          (toUUID tid)
          TeamRow
            { trCreator = creator,
              trName = name,
              trIcon = icon,
              trIconKey = iconKey,
              trStatus = status,
              trStatusTime = statusTime,
              trBinding = binding,
              trSplashScreen = splashScreen
            }
    Nothing -> Nothing

updateTeam :: (PGConstraints r) => TeamId -> TeamUpdateData -> Sem r ()
updateTeam tid u =
  runTransactionWithRetry ReadCommitted Write $ do
    for_ (u ^. nameUpdate) $ \n ->
      Transaction.statement (fromRange n, toUUID tid) updateTeamNameStatement
    for_ (u ^. iconUpdate) $ \i ->
      Transaction.statement (iconToText i, toUUID tid) updateTeamIconStatement
    for_ (u ^. iconKeyUpdate) $ \k ->
      Transaction.statement (fromRange k, toUUID tid) updateTeamIconKeyStatement
    for_ (u ^. splashScreenUpdate) $ \ss ->
      Transaction.statement (iconToText ss, toUUID tid) updateTeamSplashScreenStatement

getSearchVisibility :: (PGConstraints r) => TeamId -> Sem r TeamSearchVisibility
getSearchVisibility tid = do
  mres <- runStatement (toUUID tid) selectSearchVisibilityStatement
  let mv = join mres
  pure $ fromMaybe SearchVisibilityStandard (mv >>= either (const Nothing) Just . unmarshalSearchVisibility)

-- | Mirrors the Cassandra interpreter: the team is marked 'PendingDelete'
-- first and only marked 'Deleted' once its members and conversations are
-- gone, so a failure in between leaves it 'PendingDelete' and the deletion is
-- retried.
deleteTeam :: (PGConstraints r, Member ConversationStore r) => TeamId -> Sem r ()
deleteTeam tid = do
  markTeamDeletedAndRemoveTeamMembers tid
  E.deleteTeamConversations tid
  runStatement (marshalTeamStatus Deleted, toUUID tid) deleteTeamStatement

markTeamDeletedAndRemoveTeamMembers :: (PGConstraints r) => TeamId -> Sem r ()
markTeamDeletedAndRemoveTeamMembers tid = do
  runStatement (marshalTeamStatus PendingDelete, toUUID tid) markTeamDeletedStatement
  -- Set-based removal of every member row: one statement instead of a
  -- per-member round trip per page.
  runStatement (toUUID tid) deleteTeamMembersByTeamStatement

--------------------------------------------------------------------------------
-- team_member

utcmToUTC :: UTCTimeMillis -> UTCTime
utcmToUTC = fromUTCTimeMillis

-- | Raw team_member row as stored: user, perms (int8 pair), invited_by,
-- invited_at, legalhold status, perms write time.
type RawTeamMemberRow =
  ( UUID,
    Int64,
    Int64,
    Maybe UUID,
    Maybe UTCTime,
    Maybe Int32,
    UTCTime
  )

userIdOf :: RawTeamMemberRow -> UserId
userIdOf (u, _, _, _, _, _, _) = Id u

data RawTeamMember = RawTeamMember
  { rtmUser :: UserId,
    rtmPermissions :: Permissions,
    rtmInvitedBy :: Maybe UserId,
    rtmInvitedAt :: Maybe UTCTimeMillis,
    rtmLegalHoldStatus :: Maybe UserLegalHoldStatus,
    -- | Cassandra's @writetime(perms)@ carried in the maintained @perms_write_time@
    -- column; served as 'Info.permissionsWriteTime'.
    rtmPermsTime :: UTCTime
  }

decodeRawTeamMemberRow :: RawTeamMemberRow -> Either Text RawTeamMember
decodeRawTeamMemberRow (u, permsSelf, permsCopy, minvu, minvt, mlh, permsTime) = do
  perms' <- pairToPermissions (permsSelf, permsCopy)
  mlh' <- traverse userLegalHoldStatusFromInt32 mlh
  pure (RawTeamMember (Id u) perms' (Id <$> minvu) (toUTCTimeMillis <$> minvt) mlh' permsTime)

rawTeamMemberRowToTeamMember :: RawTeamMemberRow -> Maybe TeamMember
rawTeamMemberRowToTeamMember row = do
  rtm <- either (const Nothing) Just (decodeRawTeamMemberRow row)
  pure $
    mkTeamMember
      rtm.rtmUser
      rtm.rtmPermissions
      ((,) <$> rtm.rtmInvitedBy <*> rtm.rtmInvitedAt)
      (fromMaybe defUserLegalHoldStatus rtm.rtmLegalHoldStatus)

addTeamMember :: (PGConstraints r) => TeamId -> TeamMember -> Sem r ()
addTeamMember t m = do
  let (ps, pc) = permissionsToPair (m ^. permissions)
  runTransactionWithRetry ReadCommitted Write $ do
    Transaction.statement
      ( toUUID t,
        toUUID (m ^. userId),
        ps,
        pc,
        toUUID <$> (m ^? invitation . _Just . _1),
        fmap utcmToUTC (m ^? invitation . _Just . _2)
      )
      insertTeamMemberStatement

updateTeamMember :: (PGConstraints r) => Permissions -> TeamId -> UserId -> Permissions -> Sem r ()
updateTeamMember _oldPerms tid uid newPerms = do
  let (nps, npc) = permissionsToPair newPerms
  runTransactionWithRetry ReadCommitted Write $ do
    Transaction.statement (nps, npc, toUUID tid, toUUID uid) updatePermissionsStatement

-- | Mirrors the Cassandra logged batch: removing the member row also removes
-- the user's membership in the user -> team index.
removeTeamMember :: (PGConstraints r) => TeamId -> UserId -> Sem r ()
removeTeamMember tid uid =
  runTransactionWithRetry ReadCommitted Write $ do
    Transaction.statement (toUUID tid, toUUID uid) deleteTeamMemberStatement

teamMember :: (PGConstraints r) => TeamId -> UserId -> Sem r (Maybe TeamMember)
teamMember t u = do
  mres <- runStatement (toUUID t, toUUID u) selectTeamMemberStatement
  pure $ case mres of
    Just (ps, pc, minvu, minvt, mlh, permsTime) ->
      rawTeamMemberRowToTeamMember (toUUID u, ps, pc, minvu, minvt, mlh, permsTime)
    Nothing -> Nothing

-- | Up to @size@ raw rows of a team's members with a user id greater than
-- @start@ (if given), ordered by user id.
teamMemberRowsSession :: TeamId -> Maybe UserId -> Int32 -> Session [RawTeamMemberRow]
teamMemberRowsSession tid start size =
  V.toList <$> case start of
    Just u -> Session.statement (toUUID tid, toUUID u, size) selectTeamMembersFromStatement
    Nothing -> Session.statement (toUUID tid, size) selectTeamMembersStatement

teamMemberPage :: (PGConstraints r) => TeamId -> Maybe UserId -> Int32 -> Sem r [RawTeamMemberRow]
teamMemberPage tid start size = runSessionWithRetry (teamMemberRowsSession tid start size)

-- | One page of a team's members, keyset-paginated by user id: the members
-- with a user id greater than @start@ (if given), at most @size@ of them, and
-- the keyset cursor of the next page if there are more members.  One extra
-- row is fetched to decide whether there are more members.
teamMemberKeysetPage :: TeamId -> Maybe UserId -> Int32 -> Session ([TeamMember], Maybe UserId)
teamMemberKeysetPage tid start size = do
  rows <- teamMemberRowsSession tid start (size + 1)
  let pageRows = take (fromIntegral size) rows
      next
        | length rows > fromIntegral size = userIdOf <$> lastMay pageRows
        | otherwise = Nothing
  pure (mapMaybe rawTeamMemberRowToTeamMember pageRows, next)

teamMembersCollected :: (PGConstraints r) => TeamId -> Sem r [TeamMember]
teamMembersCollected tid = go Nothing []
  where
    pageSize :: Int32
    pageSize = 2000

    -- Pages are accumulated in reverse order and concatenated once at the end.
    go start acc = do
      page <- teamMemberPage tid start pageSize
      let acc' = mapMaybe rawTeamMemberRowToTeamMember page : acc
      case lastMay page of
        Just lastRow | length page >= fromIntegral pageSize -> go (Just (userIdOf lastRow)) acc'
        _ -> pure (concat (reverse acc'))

teamMembersWithLimit :: (PGConstraints r) => TeamId -> Range 1 HardTruncationLimit Int32 -> Sem r TeamMemberList
teamMembersWithLimit t maxMembers = do
  -- Fetch one extra row to detect truncation, mirroring the Cassandra
  -- implementation (limit + 1, then take limit).
  page <- teamMemberPage t Nothing (fromRange maxMembers + 1)
  let ms = mapMaybe rawTeamMemberRowToTeamMember (take (fromIntegral (fromRange maxMembers)) page)
  pure $
    if length page > fromIntegral (fromRange maxMembers)
      then newTeamMemberList ms ListTruncated
      else newTeamMemberList ms ListComplete

teamMembersLimited :: (PGConstraints r) => TeamId -> [UserId] -> Sem r [TeamMember]
teamMembersLimited t u = do
  rows <- runStatement (toUUID t, V.fromList (toUUID <$> u)) selectTeamMembersInStatement
  pure (mapMaybe rawTeamMemberRowToTeamMember (V.toList rows))

-- | Mirrors the Cassandra @selectTeamMembers'@ row: the permissions write time
-- (Cassandra's @writetime(perms)@) is the @perms_write_time@ column, set
-- whenever the permissions are written.
teamMemberInfos :: (PGConstraints r) => TeamId -> [UserId] -> Sem r [Info.TeamMemberInfo]
teamMemberInfos t u = do
  rows <- runStatement (toUUID t, V.fromList (toUUID <$> u)) selectTeamMembersInStatement
  pure $
    mapMaybe
      ( \row -> do
          rtm <- either (const Nothing) Just (decodeRawTeamMemberRow row)
          pure $
            Info.TeamMemberInfo
              { Info.userId = rtm.rtmUser,
                Info.permissions = rtm.rtmPermissions,
                Info.permissionsWriteTime = toUTCTimeMillis rtm.rtmPermsTime
              }
      )
      (V.toList rows)

-- | Mirrors the Cassandra @updateUserLegalHoldStatus@ write.
setUserLegalHoldStatus :: (PGConstraints r) => TeamId -> UserId -> UserLegalHoldStatus -> Sem r ()
setUserLegalHoldStatus tid uid st =
  runStatement (userLegalHoldStatusToInt32 st, toUUID tid, toUUID uid) updateLegalHoldStatusStatement

--------------------------------------------------------------------------------
-- user -> team lookups

teamIdsOf :: (PGConstraints r) => UserId -> [TeamId] -> Sem r [TeamId]
teamIdsOf uid tids = map Id . V.toList <$> runStatement (toUUID uid, V.fromList (toUUID <$> tids)) selectUserTeamsInStatement

usersTeams :: (PGConstraints r) => [UserId] -> Sem r (Map UserId TeamId)
usersTeams uids = do
  pairs <-
    V.toList
      <$> runStatement (V.fromList (toUUID <$> uids)) selectUserTeamsForUsersStatement
  pure $
    foldl'
      (\m (uid, tid) -> Map.insert (Id uid) (Id tid) m)
      Map.empty
      pairs

--------------------------------------------------------------------------------
-- statements

selectTeamStatement ::
  Hasql.Statement
    UUID
    (Maybe (UUID, Text, Text, Maybe Text, Maybe Int32, Maybe UTCTime, Maybe Int32, Maybe Text))
selectTeamStatement =
  [maybeStatement|
    select creator :: uuid, name :: text, icon :: text, icon_key :: text?,
           status :: int4?, status_time :: timestamptz?, binding :: int4?,
           splash_screen :: text?
      from team
     where team = $1 :: uuid
  |]

selectTeamNameStatement :: Hasql.Statement UUID (Maybe Text)
selectTeamNameStatement =
  [maybeStatement|
    select name :: text from team where team = $1 :: uuid
  |]

selectTeamBindingStatement :: Hasql.Statement UUID (Maybe Int32)
selectTeamBindingStatement =
  [maybeStatement|
    select binding :: int4 from team where team = $1 :: uuid
  |]

getTeamBinding :: (PGConstraints r) => TeamId -> Sem r (Maybe TeamBinding)
getTeamBinding tid = do
  mres <- runStatement (toUUID tid) selectTeamBindingStatement
  pure $ case mres of
    Just t -> either (const Nothing) Just (unmarshalTeamBinding t)
    Nothing -> Nothing

selectTeamCreationTimeStatement :: Hasql.Statement UUID (Maybe (Maybe UTCTime))
selectTeamCreationTimeStatement =
  [maybeStatement|
    select binding_time :: timestamptz? from team where team = $1 :: uuid
  |]

selectSearchVisibilityStatement :: Hasql.Statement UUID (Maybe (Maybe Int32))
selectSearchVisibilityStatement =
  [maybeStatement|
    select search_visibility :: int4? from team where team = $1 :: uuid
  |]

insertTeamStatement ::
  Hasql.Statement
    (UUID, UUID, Text, Text, Maybe Text, Int32, Int32)
    ()
insertTeamStatement =
  [resultlessStatement|
    insert into team (team, creator, name, icon, icon_key, status, binding, status_time, binding_time)
    values ($1 :: uuid, $2 :: uuid, $3 :: text, $4 :: text, $5 :: text?, $6 :: int4, $7 :: int4, now(), now())
    on conflict (team) do update
      set creator = ($2 :: uuid),
          name = ($3 :: text),
          icon = ($4 :: text),
          icon_key = ($5 :: text?),
          status = ($6 :: int4),
          binding = ($7 :: int4),
          status_time = now(),
          binding_time = now()
  |]

updateTeamNameStatement :: Hasql.Statement (Text, UUID) ()
updateTeamNameStatement =
  [resultlessStatement|
    update team set name = ($1 :: text) where team = ($2 :: uuid)
  |]

updateTeamIconStatement :: Hasql.Statement (Text, UUID) ()
updateTeamIconStatement =
  [resultlessStatement|
    update team set icon = ($1 :: text) where team = ($2 :: uuid)
  |]

updateTeamIconKeyStatement :: Hasql.Statement (Text, UUID) ()
updateTeamIconKeyStatement =
  [resultlessStatement|
    update team set icon_key = ($1 :: text) where team = ($2 :: uuid)
  |]

updateTeamSplashScreenStatement :: Hasql.Statement (Text, UUID) ()
updateTeamSplashScreenStatement =
  [resultlessStatement|
    update team set splash_screen = ($1 :: text) where team = ($2 :: uuid)
  |]

updateTeamStatusStatement :: Hasql.Statement (Int32, UUID) ()
updateTeamStatusStatement =
  [resultlessStatement|
    update team set status = ($1 :: int4), status_time = now() where team = ($2 :: uuid)
  |]

markTeamDeletedStatement :: Hasql.Statement (Int32, UUID) ()
markTeamDeletedStatement =
  [resultlessStatement|
    update team set status = ($1 :: int4), status_time = now() where team = ($2 :: uuid)
  |]

-- | Mirrors the Cassandra @deleteTeam@ write (name/icon reset + Deleted
-- status); the far-future tombstone timestamp has no Postgres equivalent.
deleteTeamStatement :: Hasql.Statement (Int32, UUID) ()
deleteTeamStatement =
  [resultlessStatement|
    update team
       set name = 'default', icon = 'default', status = ($1 :: int4), status_time = now()
     where team = ($2 :: uuid)
  |]

updateSearchVisibilityStatement :: Hasql.Statement (Int32, UUID) ()
updateSearchVisibilityStatement =
  [resultlessStatement|
    update team set search_visibility = ($1 :: int4) where team = ($2 :: uuid)
  |]

selectTeamMemberStatement ::
  Hasql.Statement
    (UUID, UUID)
    (Maybe (Int64, Int64, Maybe UUID, Maybe UTCTime, Maybe Int32, UTCTime))
selectTeamMemberStatement =
  [maybeStatement|
    select perms_self :: int8, perms_copy :: int8, invited_by :: uuid?,
           invited_at :: timestamptz?, legalhold_status :: int4?, perms_write_time :: timestamptz
      from team_member
     where team = $1 :: uuid and user_id = $2 :: uuid
  |]

selectTeamMembersStatement ::
  Hasql.Statement (UUID, Int32) (Vector RawTeamMemberRow)
selectTeamMembersStatement =
  [vectorStatement|
    select user_id :: uuid, perms_self :: int8, perms_copy :: int8, invited_by :: uuid?,
           invited_at :: timestamptz?, legalhold_status :: int4?, perms_write_time :: timestamptz
      from team_member
     where team = $1 :: uuid
     order by user_id
     limit $2 :: int4
  |]

selectTeamMembersFromStatement ::
  Hasql.Statement (UUID, UUID, Int32) (Vector RawTeamMemberRow)
selectTeamMembersFromStatement =
  [vectorStatement|
    select user_id :: uuid, perms_self :: int8, perms_copy :: int8, invited_by :: uuid?,
           invited_at :: timestamptz?, legalhold_status :: int4?, perms_write_time :: timestamptz
      from team_member
     where team = $1 :: uuid and user_id > $2 :: uuid
     order by user_id
     limit $3 :: int4
  |]

selectTeamMembersInStatement ::
  Hasql.Statement (UUID, Vector UUID) (Vector RawTeamMemberRow)
selectTeamMembersInStatement =
  [vectorStatement|
    select user_id :: uuid, perms_self :: int8, perms_copy :: int8, invited_by :: uuid?,
           invited_at :: timestamptz?, legalhold_status :: int4?, perms_write_time :: timestamptz
      from team_member
     where team = $1 :: uuid and user_id = any ($2 :: uuid[])
     order by user_id
  |]

insertTeamMemberStatement ::
  Hasql.Statement
    (UUID, UUID, Int64, Int64, Maybe UUID, Maybe UTCTime)
    ()
insertTeamMemberStatement =
  [resultlessStatement|
    insert into team_member (team, user_id, perms_self, perms_copy, invited_by, invited_at, perms_write_time)
    values ($1 :: uuid, $2 :: uuid, $3 :: int8, $4 :: int8, $5 :: uuid?, $6 :: timestamptz?, now())
    on conflict (team, user_id) do update
      set perms_self = ($3 :: int8),
          perms_copy = ($4 :: int8),
          invited_by = ($5 :: uuid?),
          invited_at = ($6 :: timestamptz?),
          perms_write_time = now()
  |]

updatePermissionsStatement :: Hasql.Statement (Int64, Int64, UUID, UUID) ()
updatePermissionsStatement =
  [resultlessStatement|
    update team_member
       set perms_self = ($1 :: int8), perms_copy = ($2 :: int8), perms_write_time = now()
     where team = ($3 :: uuid) and user_id = ($4 :: uuid)
  |]

updateLegalHoldStatusStatement :: Hasql.Statement (Int32, UUID, UUID) ()
updateLegalHoldStatusStatement =
  [resultlessStatement|
    update team_member
       set legalhold_status = ($1 :: int4)
     where team = ($2 :: uuid) and user_id = ($3 :: uuid)
  |]

deleteTeamMemberStatement :: Hasql.Statement (UUID, UUID) ()
deleteTeamMemberStatement =
  [resultlessStatement|
    delete from team_member where team = $1 :: uuid and user_id = $2 :: uuid
  |]

-- | Set-based deletes used by 'markTeamDeletedAndRemoveTeamMembers'.
deleteTeamMembersByTeamStatement :: Hasql.Statement UUID ()
deleteTeamMembersByTeamStatement =
  [resultlessStatement|
    delete from team_member where team = $1 :: uuid
  |]

selectUserTeamsStatement :: Hasql.Statement UUID (Vector UUID)
selectUserTeamsStatement =
  [vectorStatement|
    select team :: uuid from team_member where user_id = $1 :: uuid order by team
  |]

-- | Batched @usersTeams@: one round trip for many users.
selectUserTeamsForUsersStatement :: Hasql.Statement (Vector UUID) (Vector (UUID, UUID))
selectUserTeamsForUsersStatement =
  [vectorStatement|
    select user_id :: uuid, team :: uuid from team_member where user_id = any ($1 :: uuid[]) order by user_id, team
  |]

selectOneUserTeamStatement :: Hasql.Statement UUID (Maybe UUID)
selectOneUserTeamStatement =
  [maybeStatement|
    select team :: uuid from team_member where user_id = $1 :: uuid limit 1
  |]

-- | Batched @GetTeamsBindings@: one round trip for many teams.
selectTeamBindingsInStatement :: Hasql.Statement (Vector UUID) (Vector (UUID, Int32))
selectTeamBindingsInStatement =
  [vectorStatement|
    select team :: uuid, binding :: int4 from team where team = any ($1 :: uuid[])
  |]

selectUserTeamsInStatement :: Hasql.Statement (UUID, Vector UUID) (Vector UUID)
selectUserTeamsInStatement =
  [vectorStatement|
    select team :: uuid from team_member
     where user_id = $1 :: uuid and team = any ($2 :: uuid[])
     order by team
  |]

-- | The 'SetBilling' bit in @perms_self@ (mirrors @hasPermission m SetBilling@).
setBillingMask :: Int64
setBillingMask = fromIntegral (permsToInt (Set.singleton SetBilling))

-- | The admin role's permission mask. A member is an admin or an owner iff
-- @perms_self@ and @perms_copy@ both contain it (mirrors @isAdminOrOwner@:
-- 'permissionsRole' intersects the two sides, and the owner permissions
-- include the admin permissions).
adminMask :: Int64
adminMask = fromIntegral (permsToInt (self (rolePermissions RoleAdmin)))

listBillingTeamMembersStatement :: Hasql.Statement (UUID, Int64) (Vector UUID)
listBillingTeamMembersStatement =
  [vectorStatement|
    select user_id :: uuid
      from team_member
     where team = $1 :: uuid and (perms_self & $2 :: int8) <> 0
  |]

listTeamAdminsStatement :: Hasql.Statement (UUID, Int64, Int64) (Vector UUID)
listTeamAdminsStatement =
  [vectorStatement|
    select user_id :: uuid
      from team_member
     where team = $1 :: uuid and (perms_self & perms_copy & $2 :: int8) = ($3 :: int8)
  |]
