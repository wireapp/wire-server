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

module Wire.MockInterpreters.CallGuestStore
  ( CallGuestStoreState,
    inMemoryCallGuestStoreInterpreter,
    runInMemoryCallGuestStore,
  )
where

import Data.Id
import Data.Map qualified as Map
import Imports
import Polysemy
import Polysemy.State
import Wire.API.MLS.SubConversation
import Wire.CallGuestStore

type CallGuestStoreState = Map (ConvId, SubConvId) (Map UserId StoredCallGuest)

runInMemoryCallGuestStore :: CallGuestStoreState -> InterpreterFor CallGuestStore r
runInMemoryCallGuestStore initial =
  evalState initial
    . inMemoryCallGuestStoreInterpreter
    . raiseUnder

inMemoryCallGuestStoreInterpreter ::
  (Member (State CallGuestStoreState) r) =>
  InterpreterFor CallGuestStore r
inMemoryCallGuestStoreInterpreter = interpret $ \case
  UpsertCallGuests cid sub now cap keep guests -> do
    let new = Map.fromList [(g.user, g) | g <- guests]
        kept g = g.expiresAt > now || g.user `elem` keep
        others g = g.expiresAt > now && Map.notMember g.user new
    modify $ Map.adjust (Map.filter kept) (cid, sub)
    active <- gets $ maybe 0 (Map.size . Map.filter others) . Map.lookup (cid, sub)
    let fits = active + Map.size new <= cap
    when fits $ modify $ Map.insertWith Map.union (cid, sub) new
    pure fits
  GetCallGuests cid sub ->
    gets $ maybe [] Map.elems . Map.lookup (cid, sub)
  DeleteCallGuest cid sub uid ->
    modify $ Map.adjust (Map.delete uid) (cid, sub)
  DeleteCallGuests cid sub ->
    modify $ Map.delete (cid, sub)
  GetCallGuestSubConversations uid ->
    gets $ Map.keys . Map.filter (Map.member uid)
