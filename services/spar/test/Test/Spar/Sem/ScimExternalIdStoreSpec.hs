{-# OPTIONS_GHC -fplugin=Polysemy.Plugin #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

module Test.Spar.Sem.ScimExternalIdStoreSpec where

import Arbitrary ()
import Imports
import Polysemy
import Spar.Scim.Types (ScimUserCreationStatus (..))
import qualified Spar.Sem.ScimExternalIdStore as E
import Spar.Sem.ScimExternalIdStore.Mem
import Spar.Sem.ScimExternalIdStore.Spec
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

spec :: Spec
spec = modifyMaxSuccess (const 1000) $ do
  prop "only the owner of an externalId reservation can complete it" $ \tid veid owner contender ->
    owner /= contender ==>
      let (_, actual) = run . scimExternalIdStoreToMem $ do
            reserved <- E.reserveCreation tid veid Nothing owner
            competed <- E.reserveCreation tid veid Nothing contender
            wrongOwnerCompleted <- E.completeCreation tid veid contender
            completed <- E.completeCreation tid veid owner
            status <- E.lookupStatus tid veid
            pure (reserved, competed, wrongOwnerCompleted, completed, status)
       in actual === (True, False, False, True, Just (owner, ScimUserCreated))
  prop "a completed externalId can only be replaced by naming its current owner" $ \tid veid stale contender other ->
    stale /= contender && stale /= other ==>
      let (_, actual) = run . scimExternalIdStoreToMem $ do
            void $ E.reserveCreation tid veid Nothing stale
            void $ E.completeCreation tid veid stale
            withoutPrevious <- E.reserveCreation tid veid Nothing contender
            withWrongPrevious <- E.reserveCreation tid veid (Just other) contender
            replaced <- E.reserveCreation tid veid (Just stale) contender
            -- the in-progress reservation must not be stolen with the old owner either
            stolen <- E.reserveCreation tid veid (Just stale) other
            status <- E.lookupStatus tid veid
            pure (withoutPrevious, withWrongPrevious, replaced, stolen, status)
       in actual === (False, False, True, False, Just (contender, ScimUserCreating))
  prop "only cancels an externalId reservation that is still in progress for that user" $ \tid veid owner contender ->
    owner /= contender ==>
      let (_, actual) = run . scimExternalIdStoreToMem $ do
            void $ E.reserveCreation tid veid Nothing owner
            E.cancelCreation tid veid contender
            blocked <- E.reserveCreation tid veid Nothing contender
            E.cancelCreation tid veid owner
            reserved <- E.reserveCreation tid veid Nothing contender
            void $ E.completeCreation tid veid contender
            E.cancelCreation tid veid contender
            status <- E.lookupStatus tid veid
            pure (blocked, reserved, status)
       in actual === (False, True, Just (contender, ScimUserCreated))
  propsForInterpreter "scimExternalIdStoreToMem" snd $ pure . run . scimExternalIdStoreToMem
