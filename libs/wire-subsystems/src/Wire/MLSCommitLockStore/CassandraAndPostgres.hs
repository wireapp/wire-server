{-# OPTIONS_GHC -Wno-orphans #-}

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
-- FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
-- details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.MLSCommitLockStore.CassandraAndPostgres
  ( CommitLockSlots,
    newCommitLockSlots,
    interpretMLSCommitLockStoreToCassandraAndPostgres,
  )
where

import Cassandra
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Hex (hex)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time.Clock (NominalDiffTime)
import Database.CQL.Protocol (SerialConsistency (..), fromRow, serialConsistency)
import Hasql.Pool qualified as Hasql
import Hasql.Pool.Extended qualified as HasqlPoolExt
import Imports
import Polysemy
import Polysemy.Error (Error, throw)
import Polysemy.Resource (Resource, finally, onException)
import Polysemy.TinyLog (TinyLog)
import Wire.API.MLS.Epoch
import Wire.API.MLS.Group
import Wire.ConversationStore (CommitLockToken (..), LockAcquired (..), MLSCommitLockStore (..))
import Wire.ConversationStore.Cassandra.Queries qualified as Cql
import Wire.MigrationLock
import Wire.Util (embedClient, logEffect)

-- | Commit locks for the release that moves them from cassandra to pg advisory
-- locks: takes both, so old pods (cassandra only) and new pods exclude each
-- other during the rolling upgrade, and rolling back is safe. The cassandra
-- lock is dropped in the next release.
--
-- The advisory lock occupies a connection of the service's main pool for the
-- whole commit while the commit itself needs connections from the same pool,
-- so at most as many locks are held per process as the given 'CommitLockSlots'
-- allows ('tryTakeCommitLockSlot' is non-blocking; no free slot answers
-- 'Nothing' like contention).
interpretMLSCommitLockStoreToCassandraAndPostgres ::
  ( Member (Embed IO) r,
    Member TinyLog r,
    Member (Error Hasql.UsageError) r,
    Member Resource r
  ) =>
  ClientState ->
  HasqlPoolExt.Pool ->
  CommitLockSlots ->
  InterpreterFor MLSCommitLockStore r
interpretMLSCommitLockStoreToCassandraAndPostgres client pool holders = interpret $ \case
  AcquireCommitLock gId epoch ttl -> do
    logEffect "MLSCommitLockStore.AcquireCommitLock"
    gotSlot <- embed (tryTakeCommitLockSlot holders)
    if not gotSlot
      then pure Nothing
      else
        acquireBoth gId epoch ttl
          `onException` embed (releaseCommitLockSlot holders)
  ReleaseCommitLock tok -> do
    logEffect "MLSCommitLockStore.ReleaseCommitLock"
    ( releaseMigrationLock (tok.cltGroupId, tok.cltEpoch) tok.cltAdvisoryLock
        >> embedClient client (releaseCommitLock tok.cltGroupId tok.cltEpoch)
      )
      `finally` embed (releaseCommitLockSlot holders)
  where
    -- Called with a slot held. The 'Nothing' outcomes return the slot themselves;
    -- when anything here throws (including the cassandra delete below), the
    -- caller's 'onException' returns it.
    acquireBoth ::
      ( Member (Embed IO) r',
        Member (Error Hasql.UsageError) r'
      ) =>
      GroupId ->
      Epoch ->
      NominalDiffTime ->
      Sem r' (Maybe CommitLockToken)
    acquireBoth gId epoch ttl = do
      cas <- embedClient client $ acquireCommitLock gId epoch ttl
      if cas == NotAcquired
        then Nothing <$ embed (releaseCommitLockSlot holders)
        else do
          r <- embed (tryAcquireMigrationLock pool (scopedLockKey (gId, epoch)))
          case r of
            Left e -> do
              embedClient client $ releaseCommitLock gId epoch
              throw e
            Right Nothing -> do
              embedClient client $ releaseCommitLock gId epoch
              embed (releaseCommitLockSlot holders)
              pure Nothing
            Right (Just tok) -> pure (Just CommitLockToken {cltGroupId = gId, cltEpoch = epoch, cltAdvisoryLock = tok})

-- | Non-blocking counting semaphore bounding the commit locks held by this
-- process.
newtype CommitLockSlots = CommitLockSlots (IORef Int)

newCommitLockSlots :: Int -> IO CommitLockSlots
newCommitLockSlots n = CommitLockSlots <$> newIORef n

tryTakeCommitLockSlot :: CommitLockSlots -> IO Bool
tryTakeCommitLockSlot (CommitLockSlots v) =
  atomicModifyIORef' v (\c -> if c > 0 then (c - 1, True) else (c, False))

releaseCommitLockSlot :: CommitLockSlots -> IO ()
releaseCommitLockSlot (CommitLockSlots v) = atomicModifyIORef' v (\c -> (c + 1, ()))

acquireCommitLock :: GroupId -> Epoch -> NominalDiffTime -> Client LockAcquired
acquireCommitLock groupId epoch ttl = do
  rows <-
    retry x5 $
      trans
        Cql.acquireCommitLock
        ( params
            LocalQuorum
            (groupId, epoch, round ttl)
        )
          { serialConsistency = Just LocalSerialConsistency
          }
  pure $
    if checkTransSuccess rows
      then Acquired
      else NotAcquired

releaseCommitLock :: GroupId -> Epoch -> Client ()
releaseCommitLock groupId epoch =
  retry x5 $
    write
      Cql.releaseCommitLock
      ( params
          LocalQuorum
          (groupId, epoch)
      )

checkTransSuccess :: [Row] -> Bool
checkTransSuccess [] = False
checkTransSuccess (row : _) = either (const False) (fromMaybe False) $ fromRow 0 row

-- | Lock key for a group at an epoch: a stable (SHA-256 based) hash of the
-- group id and the epoch number.
instance MigrationLockable (GroupId, Epoch) where
  lockScope = "mls_commit_lock"
  lockKey (gId, epoch) =
    stableHash64 $
      unGroupId gId
        <> LBS.toStrict (Builder.toLazyByteString (Builder.word64BE (epochNumber epoch)))
  toText (gId, epoch) =
    "0x"
      <> decodeUtf8 (hex (unGroupId gId))
      <> ":"
      <> Text.pack (show (epochNumber epoch))
