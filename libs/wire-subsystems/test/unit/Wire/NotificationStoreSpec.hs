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

module Wire.NotificationStoreSpec (spec) where

import Data.Id
import Data.Time
import Data.UUID.V4 qualified as UUID
import Imports
import Polysemy
import Polysemy.State
import Test.Hspec
import Test.QuickCheck
import Wire.API.Notification qualified as API
import Wire.NotificationStore
import Wire.NotificationStore.Postgres (notificationIdTime)

-- | Fake store holding expired notification and payload rows; the state also
-- counts delete rounds.
runExpiredStore :: (Int64, Int64) -> Sem '[NotificationStore, State ((Int64, Int64), Int)] a -> ((Int64, Int64), Int, a)
runExpiredStore expired action =
  let ((remaining, rounds), a) =
        run
          . runState (expired, 0)
          . interpret
            ( \case
                DeleteExpiredNotifications batch -> do
                  ((n, p), r) <- get
                  let dn = min n (fromIntegral batch)
                      dp = min p (fromIntegral batch)
                  put ((n - dn, p - dp), r + 1)
                  pure (dn, dp)
                _ -> error "unexpected NotificationStore operation"
            )
          $ action
   in (remaining, rounds, a)

spec :: Spec
spec = do
  now <- runIO getCurrentTime
  freshNotificationId <- runIO (API.mkNotificationId @IO)
  describe "notificationIdTime" $ do
    it "decodes the v1 timestamp of a freshly generated notification id" $ do
      let t = notificationIdTime freshNotificationId
      fmap (abs . diffUTCTime now) t `shouldSatisfy` maybe False (< 300)
    it "returns Nothing for a v4 (random) UUID" $ do
      v4 <- UUID.nextRandom
      notificationIdTime (Id v4) `shouldBe` Nothing
  describe "cleanupExpiredNotifications" $ do
    let rowsGen = (,) <$> chooseInt64 (0, 10000) <*> chooseInt64 (0, 10000)
    it "deletes every expired row of both tables and reports the total" $
      property $
        forAll ((,) <$> rowsGen <*> (fromIntegral <$> chooseInt (20, 500))) $ \((n, p), batch) ->
          let (remaining, rounds, deletedTotal) = runExpiredStore (n, p) (cleanupExpiredNotifications batch)
              b = fromIntegral batch
           in remaining === (0, 0)
                .&&. deletedTotal === n + p
                .&&. rounds === fromIntegral (max (n `div` b) (p `div` b) + 1)
    it "stops after maxCleanupBatches rounds" $
      let (remaining, rounds, deletedTotal) = runExpiredStore (10 ^ (9 :: Int), 0) (cleanupExpiredNotifications 1)
       in do
            rounds `shouldBe` maxCleanupBatches
            deletedTotal `shouldBe` fromIntegral maxCleanupBatches
            fst remaining `shouldBe` 10 ^ (9 :: Int) - fromIntegral maxCleanupBatches
    it "does nothing for a non-positive batch size" $
      property $
        forAll ((,) <$> rowsGen <*> (fromIntegral <$> chooseInt (0, 500))) $ \(rows, b) ->
          let (remaining, rounds, deletedTotal) = runExpiredStore rows (cleanupExpiredNotifications (negate b))
           in remaining === rows .&&. rounds === 0 .&&. deletedTotal === 0
