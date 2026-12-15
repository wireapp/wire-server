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

module Test.Wire.PendingActivationCleanupSpec where

import Data.Id
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Time.Clock
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.State
import Test.Hspec
import Wire.API.User (AccountStatus (..))
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.BrigAPIAccess qualified as BrigAPIAccess
import Wire.PendingActivationCleanup
import Wire.Sem.Paging.Cassandra (InternalPaging)
import Wire.UserPendingActivationStore (UserPendingActivation (..), UserPendingActivationStore)
import Wire.UserPendingActivationStore qualified as UserPendingActivationStore
import Wire.UserStore (UserStore)
import Wire.UserStore qualified as UserStore

data World = World
  { accountStatuses :: Map UserId AccountStatus,
    pendingRows :: Set UserId,
    -- | Users for which brig's @DELETE /i/users/{uid}@ fails.
    brigFailures :: Set UserId,
    brigDeletions :: [UserId]
  }
  deriving (Eq, Show)

runCleanup ::
  World ->
  Sem '[UserPendingActivationStore InternalPaging, UserStore, BrigAPIAccess, Error Text, State World] a ->
  (World, Either Text a)
runCleanup world =
  run
    . runState world
    . runError @Text
    . interpret
      ( \case
          BrigAPIAccess.DeleteUser uid -> do
            failing <- gets @World (Set.member uid . (.brigFailures))
            when failing $ throw @Text "brig unavailable"
            modify (\w -> w {brigDeletions = uid : w.brigDeletions})
          _ -> error "BrigAPIAccess: unexpected call"
      )
    . interpret
      ( \case
          UserStore.LookupStatus uid -> gets @World (Map.lookup uid . (.accountStatuses))
          _ -> error "UserStore: unexpected call"
      )
    . interpret
      ( \case
          UserPendingActivationStore.RemoveMultiple uids ->
            modify (\w -> w {pendingRows = w.pendingRows `Set.difference` Set.fromList uids})
          _ -> error "UserPendingActivationStore: unexpected call"
      )

spec :: Spec
spec = describe "cleanupEntry" $ do
  let now = posixSecondsToUTCTime 1_800_000_000
      expired uid = UserPendingActivation uid (addUTCTime (-1) now)
      world uid status =
        World
          { accountStatuses = foldMap (Map.singleton uid) status,
            pendingRows = Set.singleton uid,
            brigFailures = mempty,
            brigDeletions = []
          }

  it "ignores entries that have not expired yet" $ do
    uid <- randomId
    let w = world uid (Just PendingInvitation)
    runCleanup w (cleanupEntry now (UserPendingActivation uid (addUTCTime 1 now)))
      `shouldBe` (w, Right NotExpired)

  -- 'Deleted': brig flips the status before calling galley etc., so a failed
  -- deletion leaves a 'Deleted' user with a row; deleting again completes it.
  let userGone = [PendingInvitation, Deleted]
      userInvitationComplete = [Just Active, Just Suspended, Just Ephemeral, Nothing]

  for_ userGone $ \status -> do
    it ("deletes the user and removes the row if the account status is " <> show status) $ do
      uid <- randomId
      let (w', res) = runCleanup (world uid (Just status)) (cleanupEntry now (expired uid))
      res `shouldBe` Right UserDeleted
      w'.brigDeletions `shouldBe` [uid]
      w'.pendingRows `shouldBe` mempty

    it ("keeps the row if the deletion fails and the account status is " <> show status) $ do
      uid <- randomId
      let w = (world uid (Just status)) {brigFailures = Set.singleton uid}
          (w', res) = runCleanup w (cleanupEntry now (expired uid))
      res `shouldBe` Left "brig unavailable"
      w'.pendingRows `shouldBe` Set.singleton uid

  for_ userInvitationComplete $ \status -> do
    it ("only removes the row if the account status is " <> show status) $ do
      uid <- randomId
      let (w', res) = runCleanup (world uid status) (cleanupEntry now (expired uid))
      res `shouldBe` Right NotPending
      w'.brigDeletions `shouldBe` []
      w'.pendingRows `shouldBe` mempty

  it "All AccountStatus values have been accounted for (pun intended)." $ do
    sort (userGone <> catMaybes userInvitationComplete)
      `shouldBe` sort [minBound ..]
