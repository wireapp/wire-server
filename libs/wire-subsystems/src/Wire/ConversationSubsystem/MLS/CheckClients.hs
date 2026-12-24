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
    getClientData,
    ClientData (..),
  )
where

import Control.Comonad
import Control.Error.Util (hush)
import Data.Id
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Data.Tuple.Extra
import Imports
import Polysemy
import Polysemy.Error
import Wire.API.Error
import Wire.API.Error.Galley
import Wire.API.Federation.Client (FederatorClient)
import Wire.API.Federation.Error
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.LeafNode
import Wire.API.User.Client
import Wire.BrigAPIAccess (BrigAPIAccess)
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.MLS.Commit.Core
import Wire.FederationAPIAccess (FederationAPIAccess)

checkClients ::
  forall r.
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (ErrorS MLSClientMismatch) r,
    Member (ErrorS MLSIdentityMismatch) r,
    Member (Error MLSProtocolError) r
  ) =>
  Local ConvOrSubConv ->
  CipherSuiteTag ->
  ClientMap (LeafIndex, Maybe KeyPackage) ->
  Sem r [Qualified UserId]
checkClients lConvOrSub ciphersuite newCM = do
  let convOrSub = tUnqualified lConvOrSub
      cm = convOrSub.members
  fmap catMaybes . forM (Map.assocs (unClientMap newCM)) $
    \(qtarget, newclients) -> do
      mClientData <- getClientData lConvOrSub ciphersuite qtarget
      unreachable <- case (mClientData, cmLookup qtarget cm) of
        -- Existing user, client data available.
        (Just clientData, Just existingClients) -> do
          -- An existing user may only add clients registered in Brig.
          -- make sure none of the new clients already exist in the group
          checkNoDuplicate existingClients newclients
          -- Every added client must be registered for the existing user.
          unless
            (Set.isSubsetOf (Map.keysSet newclients) clientData.allClients)
            $ throwS @'MLSClientMismatch
          -- The client data was successfully fetched and validated.
          pure False
        -- Existing user, client data unavailable.
        (Nothing, Just existingClients) -> do
          -- make sure none of the new clients already exist in the group
          checkNoDuplicate existingClients newclients
          -- The user's backend could not validate the added clients.
          pure True
        -- New user, client data available.
        (Just clientData, Nothing) -> do
          -- final set of clients in the conversation
          let clients =
                Map.keysSet
                  ( fmap fst newclients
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
            $
            -- FUTUREWORK: turn this error into a proper response
            throwS @'MLSClientMismatch

          pure False
        -- New user, client data unavailable.
        (Nothing, Nothing) -> pure True

      -- Check that new leaf nodes are using the registered signature keys.
      for_ mClientData $ \clientData -> checkSignatureKeys clientData newclients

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

data ClientData = ClientData
  { allClients :: Set (ClientId),
    allMLSClients :: Set (ClientId),
    infoMap :: Map ClientId ByteString,
    keyPolicy :: SignatureKeyPolicy
  }

mkClientData :: (SignatureKeyPolicy, Set ClientInfo) -> ClientData
mkClientData (keyPolicy, clientInfo) =
  ClientData
    { keyPolicy,
      allClients = Set.map (.clientId) clientInfo,
      allMLSClients =
        Set.map
          (.clientId)
          (Set.filter (.hasKeyPackages) clientInfo),
      infoMap =
        Map.fromList
          [ (info.clientId, key)
          | info <- toList clientInfo,
            key <- toList info.mlsSignatureKey
          ]
    }

-- | Get list of mls clients from Brig (local or remote).
getClientData ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r
  ) =>
  Local x ->
  CipherSuiteTag ->
  Qualified UserId ->
  Sem r (Maybe ClientData)
getClientData loc ciphersuite qtarget =
  fmap mkClientData . hush
    <$> runError @FederationError (getClientInfo loc qtarget ciphersuite)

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
    Member (ErrorS MLSClientMismatch) r,
    Member (ErrorS MLSIdentityMismatch) r
  ) =>
  Local x ->
  CipherSuiteTag ->
  ClientMap (LeafIndex, Maybe KeyPackage) ->
  Sem r [Qualified UserId]
checkAddedClients loc ciphersuite newCM =
  fmap catMaybes . forM (Map.assocs (unClientMap newCM)) $
    \(qtarget, newClients) ->
      getClientData loc ciphersuite qtarget >>= \case
        Nothing -> pure (Just qtarget)
        Just clientData -> do
          checkRegistered clientData newClients
          checkSignatureKeys clientData newClients
          pure Nothing

-- | Check that all added clients are registered for their user.
checkRegistered ::
  (Member (ErrorS MLSClientMismatch) r) =>
  ClientData ->
  Map ClientId a ->
  Sem r ()
checkRegistered clientData newClients =
  unless (Set.isSubsetOf (Map.keysSet newClients) clientData.allClients) $
    throwS @'MLSClientMismatch

-- | Check that the leaf nodes of added clients use their registered signature
-- keys.
checkSignatureKeys ::
  (Member (ErrorS MLSIdentityMismatch) r) =>
  ClientData ->
  Map ClientId (LeafIndex, Maybe KeyPackage) ->
  Sem r ()
checkSignatureKeys clientData newClients =
  for_ (Map.assocs newClients) $ \(cid, (_, mKp)) ->
    checkSignatureKey
      clientData.keyPolicy
      (fmap (.leafNode) mKp)
      (Map.lookup cid clientData.infoMap)
