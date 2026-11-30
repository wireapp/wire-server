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

module Wire.ScimExternalIdStore.DeleteMirroringSpec (spec) where

import Data.Id
import Data.Map qualified as Map
import Imports
import Polysemy
import Polysemy.State
import Polysemy.Tagged
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Wire.API.User.Scim (ScimUserCreationStatus, ValidScimId (..))
import Wire.ScimExternalIdStore qualified as E
import Wire.ScimExternalIdStore.DeleteMirroring
import Wire.ScimExternalIdStore.Mem (scimExternalIdStoreToMemState)

type Mappings = Map (TeamId, Text) (UserId, Maybe ScimUserCreationStatus)

type MirrorEffs = '[Tagged "primary" (State Mappings), Tagged "secondary" (State Mappings)]

-- | Run the mirroring interpreter on two in-memory stores, returning the final
-- primary and secondary contents together with the result.
runMirroring :: Mappings -> Mappings -> Sem (E.ScimExternalIdStore ': MirrorEffs) a -> (Mappings, Mappings, a)
runMirroring primary0 secondary0 action =
  let (secondary, (primary, a)) =
        run
          . runState secondary0
          . untag @"secondary"
          . runState primary0
          . untag @"primary"
          $ interpretScimExternalIdStoreMirroringDeletes (store @"primary") (store @"secondary") action
   in (primary, secondary, a)
  where
    store :: forall k r x. (Member (Tagged k (State Mappings)) r) => Sem (E.ScimExternalIdStore ': r) x -> Sem r x
    store = tag @k @(State Mappings) . scimExternalIdStoreToMemState . raiseUnder

-- | Two mapping sets that both contain the returned target key, plus mappings
-- that only exist on either side.
genStores :: Gen (Mappings, Mappings, (TeamId, Text))
genStores = do
  (key, value) <- arbitrary
  shared <- arbitrary
  onlyPrimary <- arbitrary
  onlySecondary <- arbitrary
  let mk extra = Map.insert key value (Map.fromList (shared <> extra))
  pure (mk onlyPrimary, mk onlySecondary, key)

spec :: Spec
spec = describe "interpretScimExternalIdStoreMirroringDeletes" $ do
  prop "delete removes the mapping from both stores" $
    forAll genStores $ \(primary0, secondary0, key@(tid, eid)) ->
      let (primary, secondary, ()) = runMirroring primary0 secondary0 (E.delete tid eid)
       in (Map.lookup key primary === Nothing)
            .&&. (Map.lookup key secondary === Nothing)
            .&&. (primary === Map.delete key primary0)
            .&&. (secondary === Map.delete key secondary0)

  prop "insert and insertStatus only touch the primary store" $
    \(primary0 :: Mappings) (secondary0 :: Mappings) tid eid uid veid uid' status ->
      let (primary, secondary, ()) =
            runMirroring primary0 secondary0 $ do
              E.insert tid eid uid
              E.insertStatus tid veid uid' status
       in (secondary === secondary0)
            .&&. (Map.lookup (tid, veid.validScimIdExternal) primary === Just (uid', Just status))

  prop "lookups only read the primary store" $
    \(primary0 :: Mappings) (secondary0 :: Mappings) tid eid veid ->
      let (_, _, (found, foundStatus)) =
            runMirroring primary0 secondary0 $
              (,) <$> E.lookup tid eid <*> E.lookupStatus tid veid
       in (found === fmap fst (Map.lookup (tid, eid) primary0))
            .&&. ( foundStatus
                     === ( Map.lookup (tid, veid.validScimIdExternal) primary0
                             >>= \(uid, mStatus) -> (uid,) <$> mStatus
                         )
                 )
