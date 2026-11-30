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

module Wire.ScimTokenStore.DeleteMirroringSpec (spec) where

import Data.Map qualified as Map
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.State
import Polysemy.Tagged
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Wire.API.User.Scim
import Wire.ScimTokenStore qualified as E
import Wire.ScimTokenStore.DeleteMirroring
import Wire.ScimTokenStore.Mem (scimTokenStoreToMemState)

type Tokens = Map ScimToken ScimTokenInfo

type MirrorEffs = '[Tagged "primary" (State Tokens), Tagged "secondary" (State Tokens)]

-- | Run the mirroring interpreter on two in-memory stores, returning the final
-- primary and secondary contents together with the result.
runMirroring :: Tokens -> Tokens -> Sem (E.ScimTokenStore ': MirrorEffs) a -> (Tokens, Tokens, a)
runMirroring primary0 secondary0 action =
  let (secondary, (primary, a)) =
        run
          . runState secondary0
          . untag @"secondary"
          . runState primary0
          . untag @"primary"
          $ interpretScimTokenStoreMirroringDeletes (store @"primary") (store @"secondary") action
   in (primary, secondary, a)

-- | Run the mirroring interpreter with a secondary store on which every
-- deletion fails, returning the final primary contents and the outcome.
runWithFailingSecondary :: Tokens -> Sem '[E.ScimTokenStore, Error (), Tagged "primary" (State Tokens)] a -> (Tokens, Either () a)
runWithFailingSecondary primary0 =
  run
    . runState primary0
    . untag @"primary"
    . runError
    . interpretScimTokenStoreMirroringDeletes (store @"primary") failingSecondary
  where
    failingSecondary :: (Member (Error ()) r) => Sem (E.ScimTokenStore ': r) x -> Sem r x
    failingSecondary = interpret $ \case
      E.Delete {} -> throw ()
      E.DeleteByTeam {} -> throw ()
      E.Insert {} -> pure ()
      E.Lookup {} -> pure Nothing
      E.LookupByTeam {} -> pure []
      E.UpdateName {} -> pure ()

-- | An in-memory store whose state is tagged with @k@.
store :: forall k r x. (Member (Tagged k (State Tokens)) r) => Sem (E.ScimTokenStore ': r) x -> Sem r x
store = tag @k @(State Tokens) . scimTokenStoreToMemState . raiseUnder

-- | Two token sets that both contain the returned target token, plus tokens
-- that only exist on either side.
genStores :: Gen (Tokens, Tokens, ScimTokenInfo)
genStores = do
  (targetToken, target) <- arbitrary
  shared <- arbitrary
  onlyPrimary <- arbitrary
  onlySecondary <- arbitrary
  let mk extra = Map.insert targetToken target (Map.fromList (shared <> extra))
  pure (mk onlyPrimary, mk onlySecondary, target)

spec :: Spec
spec = describe "interpretScimTokenStoreMirroringDeletes" $ do
  prop "delete removes the token from both stores" $
    forAll genStores $ \(primary0, secondary0, target) ->
      let (primary, secondary, ()) = runMirroring primary0 secondary0 (E.delete target.stiTeam target.stiId)
          remaining = Map.filter (\sti -> not (sti.stiTeam == target.stiTeam && sti.stiId == target.stiId))
       in (primary === remaining primary0) .&&. (secondary === remaining secondary0)

  prop "deleteByTeam removes the team's tokens from both stores" $
    forAll genStores $ \(primary0, secondary0, target) ->
      let (primary, secondary, ()) = runMirroring primary0 secondary0 (E.deleteByTeam target.stiTeam)
          remaining = Map.filter ((/= target.stiTeam) . (.stiTeam))
       in (primary === remaining primary0) .&&. (secondary === remaining secondary0)

  prop "a failing secondary deletion leaves the primary store untouched" $
    forAll genStores $ \(primary0, _, target) ->
      let check action = runWithFailingSecondary primary0 action === (primary0, Left ())
       in check (E.delete target.stiTeam target.stiId)
            .&&. check (E.deleteByTeam target.stiTeam)

  prop "insert and updateName only touch the primary store" $
    \(primary0 :: Tokens) (secondary0 :: Tokens) token info name ->
      let (primary, secondary, ()) =
            runMirroring primary0 secondary0 $ do
              E.insert token info
              E.updateName info.stiTeam info.stiId name
       in (secondary === secondary0)
            .&&. (Map.lookup token primary === Just info {stiName = name})

  prop "lookups only read the primary store" $
    \(primary0 :: Tokens) (secondary0 :: Tokens) token team ->
      let (_, _, (found, byTeam)) =
            runMirroring primary0 secondary0 $
              (,) <$> E.lookup token <*> E.lookupByTeam team
       in (found === Map.lookup token primary0)
            .&&. (byTeam === filter ((== team) . (.stiTeam)) (Map.elems primary0))
