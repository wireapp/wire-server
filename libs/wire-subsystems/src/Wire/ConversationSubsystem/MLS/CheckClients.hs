-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.ConversationSubsystem.MLS.CheckClients
  ( checkClients,
    checkAddedClients,
  )
where

import Control.Comonad
import Data.Id
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Data.Tuple.Extra
import Galley.Types.Error (InternalError (..))
import Imports
import Polysemy
import Polysemy.Async (Async)
import Polysemy.Async qualified as P
import Polysemy.Error
import Polysemy.TinyLog (TinyLog)
import Wire.API.Error.Galley
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Epoch
import Wire.API.MLS.Group (GroupId)
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.LeafNode
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.ConversationSubsystem.MLS.ClientInfo
import Wire.ConversationSubsystem.MLS.Util (logMLSClientMismatch)
import Wire.FederationAPIAccess (FederationAPIAccess)

checkClients ::
  forall r.
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error MLSProtocolError) r,
    Member (Error InternalError) r,
    Member TinyLog r,
    Member Async r
  ) =>
  Local ConvOrSubConv ->
  CipherSuiteTag ->
  GroupId ->
  Epoch ->
  ClientMap (LeafIndex, Maybe KeyPackage) ->
  Sem r [Qualified UserId]
checkClients lConvOrSub ciphersuite gid epoch newCM = do
  let convOrSub = tUnqualified lConvOrSub
      cm = convOrSub.members
  added <- fetchClientDatas lConvOrSub ciphersuite newCM
  fmap catMaybes . forM added $
    \(qtarget, newClients, mClientData) -> do
      unreachable <- case (mClientData, cmLookup qtarget cm) of
        -- Existing user, client data available.
        (Just clientData, Just existingClients) -> do
          -- An existing user may only add clients registered in Brig.
          -- make sure none of the new clients already exist in the group
          checkNoDuplicate existingClients newClients
          -- Every added client must be registered for the existing user.
          unless
            (Set.isSubsetOf (Map.keysSet newClients) clientData.allClients)
            $ do
              logMLSClientMismatch
                "add"
                qtarget
                (Map.keysSet newClients)
                (Map.keysSet existingClients)
                gid
                epoch
              throw ConversationSubsystemErrorMLSClientMismatch
          -- The client data was successfully fetched and validated.
          pure False
        -- Existing user, client data unavailable.
        (Nothing, Just existingClients) -> do
          -- make sure none of the new clients already exist in the group
          checkNoDuplicate existingClients newClients
          -- The user's backend could not validate the added clients.
          pure True
        -- New user, client data available.
        (Just clientData, Nothing) -> do
          -- final set of clients in the conversation
          let clients =
                Map.keysSet
                  ( fmap fst newClients
                      <> fold (cmLookup qtarget cm)
                  )

          -- We check the following condition:
          --   allMLSClients ⊆ clients ⊆ allClients
          -- i.e.
          -- - if a client has at least 1 key package, it has to be added
          -- - if a client is being added, it has to still exist
          --
          -- The reason why we can't simply check that clients == allMLSClients is
          -- that a client with no remaining key packages might be added by a user
          -- who just fetched its last key package.
          unless
            ( Set.isSubsetOf clientData.allMLSClients clients
                && Set.isSubsetOf clients clientData.allClients
            )
            $ do
              logMLSClientMismatch
                "add"
                qtarget
                (Map.keysSet newClients)
                (foldMap Map.keysSet (cmLookup qtarget cm))
                gid
                epoch
              throw ConversationSubsystemErrorMLSClientMismatch

          pure False
        -- New user, client data unavailable.
        (Nothing, Nothing) -> pure True

      -- Check that new leaf nodes are using the registered signature keys.
      for_ mClientData $ \clientData -> checkSignatureKeys clientData newClients

      pure $ guard unreachable $> qtarget
  where
    checkNoDuplicate :: (Ord a) => Map a b -> Map a c -> Sem r ()
    checkNoDuplicate existingClients newClients =
      when
        ( any
            (`Map.member` existingClients)
            (Map.keys newClients)
        )
        $ throw
          (mlsProtocolError "Cannot add a client that is already part of the group")

-- | Concurrently fetch the client data of all users in the given map. The result
-- contains 'Nothing' for users whose backend is unreachable.
--
-- 'P.sequenceConcurrently' itself returns 'Nothing' for a crashed child, because
-- in galley's effect stack (cf. Galley.App) an 'Error'-effect thrown in a child
-- does not cross the async boundary. That must abort the commit instead of being
-- conflated with the unreachable case.
--
-- Callers validate the results serially, so that errors abort the whole commit.
fetchClientDatas ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error InternalError) r,
    Member Async r
  ) =>
  Local x ->
  CipherSuiteTag ->
  ClientMap a ->
  Sem r [(Qualified UserId, Map ClientId a, Maybe ClientData)]
fetchClientDatas loc ciphersuite cm = do
  let assocs = Map.assocs (unClientMap cm)
  results <- P.sequenceConcurrently $ map (getClientData loc ciphersuite . fst) assocs
  for (zip assocs results) $ \((qusr, clients), result) ->
    maybe
      (throw (InternalErrorWithDescription "Concurrent brig client-data fetch failed while processing commit"))
      (pure . (qusr,clients,))
      result

-- | Validate the clients added to a conversation in the mixed migration state.
--
-- Every added client must be registered for its user and its leaf node must
-- use the registered signature key. Unlike 'checkClients', this does not
-- require all MLS clients of a new user to be added: during the migration,
-- membership is governed by Proteus and the MLS group catches up with it client
-- by client. Users whose client data could not be fetched are returned, so that
-- the caller can reject the commit as in 'checkClients'.
checkAddedClients ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error ConversationSubsystemError) r,
    Member (Error InternalError) r,
    Member TinyLog r,
    Member Async r
  ) =>
  Local x ->
  CipherSuiteTag ->
  GroupId ->
  Epoch ->
  ClientMap (LeafIndex, Maybe KeyPackage) ->
  Sem r [Qualified UserId]
checkAddedClients loc ciphersuite gid epoch newCM = do
  added <- fetchClientDatas loc ciphersuite newCM
  fmap catMaybes . forM added $
    \(qtarget, newClients, mClientData) ->
      case mClientData of
        Nothing -> pure (Just qtarget)
        Just clientData -> do
          unless (Set.isSubsetOf (Map.keysSet newClients) clientData.allClients) $ do
            logMLSClientMismatch
              "add"
              qtarget
              (Map.keysSet newClients)
              clientData.allClients
              gid
              epoch
            throw ConversationSubsystemErrorMLSClientMismatch
          checkSignatureKeys clientData newClients
          pure Nothing
