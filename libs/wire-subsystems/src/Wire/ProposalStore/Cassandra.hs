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

module Wire.ProposalStore.Cassandra
  ( interpretProposalStoreToCassandra,
    ProposalOrigin (..),
  )
where

import Cassandra
import Data.Timeout
import Imports
import Polysemy
import Polysemy.Input
import Wire.API.MLS.Epoch
import Wire.API.MLS.Group
import Wire.API.MLS.Proposal
import Wire.API.MLS.Serialisation
import Wire.ConversationStore.Cassandra.Instances ()
import Wire.ProposalStore
import Wire.Util (embedClient)

type ProposalRow = (ProposalRef, Maybe ProposalOrigin, RawMLS Proposal)

-- | The @origin@ column is nullable for historical reasons: rows written before
-- it existed carry no origin. The backend cannot act on those, so they are
-- skipped.
mkStoredProposal :: ProposalRow -> Maybe StoredProposal
mkStoredProposal (ref, origin, proposal) = (\o -> StoredProposal ref o proposal) <$> origin

-- | Proposals in the database expire after this timeout
defaultTTL :: Timeout
defaultTTL = 28 # Day

interpretProposalStoreToCassandra ::
  ( Member (Embed IO) r,
    Member (Input ClientState) r
  ) =>
  Sem (ProposalStore ': r) a ->
  Sem r a
interpretProposalStoreToCassandra = interpret $ \case
  StoreProposal groupId epoch proposal -> do
    client <- input
    embedClient client . retry x5 $
      write (storeQuery defaultTTL) (params LocalQuorum (groupId, epoch, proposal.ref, Just proposal.origin, proposal.proposal))
  StoreProposals groupId epoch sps -> do
    client <- input
    embedClient client . for_ sps $ \sp ->
      retry x5 $ write (storeQuery defaultTTL) (params LocalQuorum (groupId, epoch, sp.ref, Just sp.origin, sp.proposal))
  GetAllPendingProposals groupId epoch -> do
    client <- input
    embedClient client $ mapMaybe mkStoredProposal <$> retry x1 (query getAllPending (params LocalQuorum (groupId, epoch)))
  DeleteAllProposals groupId -> do
    client <- input
    embedClient client $ retry x5 (write deleteAllProposalsForGroup (params LocalQuorum (Identity groupId)))

storeQuery :: Timeout -> PrepQuery W (GroupId, Epoch, ProposalRef, Maybe ProposalOrigin, RawMLS Proposal) ()
storeQuery ttl =
  fromString $
    "insert into mls_proposal_refs (group_id, epoch, ref, origin, proposal)\
    \ values (?, ?, ?, ?, ?) using ttl "
      <> show (ttl #> Second)

getAllPending :: PrepQuery R (GroupId, Epoch) ProposalRow
getAllPending = "select ref, origin, proposal from mls_proposal_refs where group_id = ? and epoch = ?"

deleteAllProposalsForGroup :: PrepQuery W (Identity GroupId) ()
deleteAllProposalsForGroup = "delete from mls_proposal_refs where group_id = ?"
