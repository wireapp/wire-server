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

module Wire.HandleVisibilitySpec where

import Data.Bifunctor (first)
import Data.Id (TeamId)
import Data.Id qualified as Id
import Data.Set qualified as Set
import Imports
import Polysemy
import Polysemy.State
import Test.Hspec
import Type.Reflection (eqTypeRep, typeRep, type (:~~:) (HRefl))
import Wire.API.Team.Feature
import Wire.GalleyAPIAccess (GalleyAPIAccess (..))
import Wire.HandleVisibility

spec :: Spec
spec = do
  describe "crossTeamHandleBlocked"
    $
    -- the full blocking matrix; see docs/src/understand/searchability.md
    forM_
      [ -- intra-team is never blocked
        (Just tidA, Just tidA, False, False),
        (Just tidA, Just tidA, True, False),
        -- cross-team: the owner's team does not block
        (Just tidA, Just tidB, False, False),
        -- cross-team: the owner's team blocks (inbound)
        (Just tidA, Just tidB, True, True),
        -- a teamless searcher is restricted by the owner's team
        (Nothing, Just tidB, True, True),
        (Nothing, Just tidB, False, False),
        -- a teamless owner has no feature, so it never blocks
        (Just tidA, Nothing, False, False),
        -- teamless <-> teamless is never blocked
        (Nothing, Nothing, True, False)
      ]
    $ \(searcher, owner, ownerBlocks, blocked) ->
      it (show searcher <> " -> " <> show owner <> " (owner blocks: " <> show ownerBlocks <> ")") $
        crossTeamHandleBlocked searcher owner ownerBlocks
          `shouldBe` blocked

  describe "inboundBlocksHandles / effectiveInboundVisibility"
    $ forM_
      [ -- disabled: historic behaviour, handles resolve
        (FeatureStatusDisabled, InboundVisibilityNone, False),
        (FeatureStatusDisabled, InboundVisibilityHandleOnly, False),
        (FeatureStatusDisabled, InboundVisibilityHandleAndName, False),
        -- enabled: only visibility = none blocks
        (FeatureStatusEnabled, InboundVisibilityNone, True),
        (FeatureStatusEnabled, InboundVisibilityHandleOnly, False),
        (FeatureStatusEnabled, InboundVisibilityHandleAndName, False)
      ]
    $ \(status, vis, blocks) ->
      it (show status <> " + " <> show vis) $ do
        let feat =
              LockableFeature
                { status = status,
                  lockStatus = LockStatusUnlocked,
                  config = SearchVisibilityInboundConfig vis
                }
        inboundBlocksHandles feat `shouldBe` blocks
        blocks `shouldBe` (effectiveInboundVisibility feat == InboundVisibilityNone)

  describe "handleHiddenFrom" $ do
    it "same team: not hidden, without asking galley, even if the team blocks" $
      runFakeGalley [tidA] (handleHiddenFrom (Just tidA) (Just tidA)) `shouldBe` ([], False)
    it "other team that blocks: hidden" $
      runFakeGalley [tidB] (handleHiddenFrom (Just tidA) (Just tidB)) `shouldBe` ([tidB], True)
    it "other team that does not block: not hidden" $
      runFakeGalley [] (handleHiddenFrom (Just tidA) (Just tidB)) `shouldBe` ([tidB], False)
    it "only the owner's team counts (inbound only)" $
      runFakeGalley [tidA] (handleHiddenFrom (Just tidA) (Just tidB)) `shouldBe` ([tidB], False)
    it "owner team unknown to galley (404): hidden (fails closed)" $
      runFakeGalley [] (handleHiddenFrom (Just tidA) (Just tidGone)) `shouldBe` ([tidGone], True)
    it "teamless owner: not hidden, without asking galley" $
      runFakeGalley [tidA] (handleHiddenFrom (Just tidA) Nothing) `shouldBe` ([], False)

  describe "filterHandleResolvable" $ do
    let results :: [(String, Maybe TeamId)]
        results = [("a", Just tidA), ("b1", Just tidB), ("c", Just tidC), ("b2", Just tidB), ("none", Nothing)]
    it "keeps same-team results without asking galley, even if the team blocks" $ do
      let (queried, kept) = runFakeGalley [tidA] $ filterHandleResolvable (Just tidA) snd ([("a1", Just tidA), ("a2", Just tidA)] :: [(String, Maybe TeamId)])
      map fst kept `shouldBe` ["a1", "a2"]
      queried `shouldBe` []
    it "drops results whose team blocks, fetching each owner team at most once" $ do
      let (queried, kept) = runFakeGalley [tidB] $ filterHandleResolvable (Just tidA) snd results
      map fst kept `shouldBe` ["a", "c", "none"]
      sort queried `shouldBe` sort [tidB, tidC]
    it "does not restrict the searcher if the searcher's own team blocks (inbound only)" $ do
      let (queried, kept) = runFakeGalley [tidA] $ filterHandleResolvable (Just tidA) snd results
      map fst kept `shouldBe` ["a", "b1", "c", "b2", "none"]
      tidA `shouldNotSatisfy` (`elem` queried)
    it "a teamless searcher is blocked only by the owner's team" $ do
      let (_, kept) = runFakeGalley [tidB] $ filterHandleResolvable Nothing snd results
      map fst kept `shouldBe` ["a", "c", "none"]

-- | Galley stub: the teams in the list have searchVisibilityInbound enabled
-- with visibility none, 'tidGone' is unknown (404), all others have it
-- disabled.  Records which teams were queried.
runFakeGalley :: [TeamId] -> Sem '[GalleyAPIAccess] a -> ([TeamId], a)
runFakeGalley blocking =
  first reverse
    . run
    . runState []
    . reinterpret
      ( \case
          LookupFeatureConfigForTeam tid -> do
            modify (tid :)
            -- tidGone: galley does not know the team (404)
            pure $ if tid == tidGone then Nothing else Just (fakeFeature tid)
          _ -> error "runFakeGalley: unexpected galley call"
      )
  where
    fakeFeature :: forall cfg. (Typeable cfg) => TeamId -> LockableFeature cfg
    fakeFeature tid = case typeRep @cfg `eqTypeRep` typeRep @SearchVisibilityInboundConfig of
      Just HRefl ->
        LockableFeature
          { status = if tid `Set.member` Set.fromList blocking then FeatureStatusEnabled else FeatureStatusDisabled,
            lockStatus = LockStatusUnlocked,
            config = SearchVisibilityInboundConfig InboundVisibilityNone
          }
      Nothing -> error "runFakeGalley: unexpected feature"

tidA :: TeamId
tidA = either error id . Id.parseIdFromText $ "17c59b18-57d6-11ea-9220-8bbf5eee961a"

tidB :: TeamId
tidB = either error id . Id.parseIdFromText $ "27c59b18-57d6-11ea-9220-8bbf5eee961a"

-- | A team galley does not know (404), e.g. one that was just deleted.
tidGone :: TeamId
tidGone = either error id . Id.parseIdFromText $ "47c59b18-57d6-11ea-9220-8bbf5eee961a"

tidC :: TeamId
tidC = either error id . Id.parseIdFromText $ "37c59b18-57d6-11ea-9220-8bbf5eee961a"
