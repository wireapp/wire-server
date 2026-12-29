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

-- | Client information obtained from brig (local or remote), and the checks of
-- MLS leaf nodes against it, for both commits and external proposals.
module Wire.ConversationSubsystem.MLS.ClientInfo
  ( getSingleClientInfo,
    ClientData (..),
    getClientData,
    fetchClientData,
    SignatureKeyPolicy (..),
    policyForVersion,
    checkSignatureKey,
    checkSignatureKeys,
    signatureKeyMismatch,
  )
where

import Control.Error.Util (hush)
import Data.Id
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Imports
import Polysemy
import Polysemy.Error
import Wire.API.Federation.API
import Wire.API.Federation.API.Brig
import Wire.API.Federation.Client (FederatorClient, getNegotiatedVersion)
import Wire.API.Federation.Endpoint
import Wire.API.Federation.Error
import Wire.API.Federation.Version
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.LeafNode
import Wire.API.User.Client
import Wire.BrigAPIAccess
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError (..))
import Wire.FederationAPIAccess

getClientInfo ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error FederationError) r
  ) =>
  Local x ->
  Qualified UserId ->
  CipherSuiteTag ->
  Sem r (SignatureKeyPolicy, Set ClientInfo)
getClientInfo loc =
  foldQualified
    loc
    (\lusr -> fmap (SignatureKeyRequired,) . getLocalMLSClients lusr)
    getRemoteMLSClients

getRemoteMLSClients ::
  ( Member (FederationAPIAccess FederatorClient) r,
    Member (Error FederationError) r
  ) =>
  Remote UserId ->
  CipherSuiteTag ->
  Sem r (SignatureKeyPolicy, Set ClientInfo)
getRemoteMLSClients rusr suite = do
  let mcr =
        MLSClientsRequest
          { userId = tUnqualified rusr,
            cipherSuite = tagCipherSuite suite
          }
  (either throw pure <=< runFederatedEither rusr) $ do
    policy <- policyForVersion <$> getNegotiatedVersion
    fmap (policy,) $
      fedClient @'Brig @"get-mls-clients" mcr
        <|> fedClient @'Brig @(Versioned 'V0 "get-mls-clients") (mlsClientsRequestToV0 mcr)

getSingleClientInfo ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error FederationError) r
  ) =>
  Local x ->
  Qualified UserId ->
  ClientId ->
  CipherSuiteTag ->
  Sem r ClientInfo
getSingleClientInfo loc = foldQualified loc getLocalMLSClient getRemoteMLSClient

getRemoteMLSClient ::
  ( Member (FederationAPIAccess FederatorClient) r,
    Member (Error FederationError) r
  ) =>
  Remote UserId ->
  ClientId ->
  CipherSuiteTag ->
  Sem r ClientInfo
getRemoteMLSClient rusr cid suite = do
  let mcr =
        MLSClientsRequest
          { userId = tUnqualified rusr,
            cipherSuite = tagCipherSuite suite
          }
      mcr1 =
        MLSClientRequest
          { userId = tUnqualified rusr,
            clientId = cid,
            cipherSuite = tagCipherSuite suite
          }
      extractClient :: Set ClientInfo -> ClientInfo
      extractClient infos = case filter ((== cid) . (.clientId)) (toList infos) of
        (x : _) -> x
        _ ->
          ClientInfo
            { clientId = cid,
              hasKeyPackages = False,
              mlsSignatureKey = Nothing
            }
  -- get single client if the API is available, otherwise get all clients and find the correct one
  (either throw pure <=< runFederatedEither rusr) $
    fedClient @'Brig @"get-mls-client" mcr1
      <|> fmap extractClient (fedClient @'Brig @"get-mls-clients" mcr)
      <|> fmap extractClient (fedClient @'Brig @(Versioned 'V0 "get-mls-clients") (mlsClientsRequestToV0 mcr))

-- | Whether a client must have a registered signature key for its leaf node to
-- be accepted.
data SignatureKeyPolicy
  = -- | The client data comes from a source that reports signature keys, so a
    -- client without a registered key for the ciphersuite is rejected.
    SignatureKeyRequired
  | -- | Registered keys may be unavailable; only present keys are compared.
    SignatureKeyOptional
  deriving stock (Eq, Show, Bounded, Enum)

-- | The signature key policy for client data obtained from a remote backend,
-- given the negotiated federation version. Remote backends below federation V3
-- do not report signature keys. A missing version only occurs for unversioned
-- requests, which use the latest endpoint, so keys are required.
policyForVersion :: Maybe Version -> SignatureKeyPolicy
policyForVersion = \case
  Just v | v < V3 -> SignatureKeyOptional
  _ -> SignatureKeyRequired

checkSignatureKey ::
  (Member (Error ConversationSubsystemError) r) =>
  SignatureKeyPolicy ->
  Maybe LeafNode ->
  Maybe ByteString ->
  Sem r ()
checkSignatureKey policy mLeaf mKey =
  for_ mLeaf $ \leaf ->
    when (signatureKeyMismatch policy leaf.signatureKey mKey) $
      throw ConversationSubsystemErrorMLSIdentityMismatch

-- | Whether the signature key of a leaf node is not acceptable, given the
-- signature key registered for the client.
signatureKeyMismatch :: SignatureKeyPolicy -> ByteString -> Maybe ByteString -> Bool
signatureKeyMismatch policy leafKey = \case
  Just key -> key /= leafKey
  Nothing -> policy == SignatureKeyRequired

-- | Check that the leaf nodes of added clients use their registered signature
-- keys.
checkSignatureKeys ::
  (Member (Error ConversationSubsystemError) r) =>
  ClientData ->
  Map ClientId (LeafIndex, Maybe KeyPackage) ->
  Sem r ()
checkSignatureKeys clientData newClients =
  for_ (Map.assocs newClients) $ \(cid, (_, mKp)) ->
    checkSignatureKey
      clientData.keyPolicy
      (fmap (.leafNode) mKp)
      (Map.lookup cid clientData.infoMap)

data ClientData = ClientData
  { allClients :: Set ClientId,
    allMLSClients :: Set ClientId,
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

-- | Get list of mls clients from Brig (local or remote). The result is
-- 'Nothing' if the user's backend cannot be reached.
getClientData ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r
  ) =>
  Local x ->
  CipherSuiteTag ->
  Qualified UserId ->
  Sem r (Maybe ClientData)
getClientData loc ciphersuite qtarget =
  hush <$> runError @FederationError (fetchClientData loc ciphersuite qtarget)

-- | Like 'getClientData', but fail if the user's backend cannot be reached.
fetchClientData ::
  ( Member BrigAPIAccess r,
    Member (FederationAPIAccess FederatorClient) r,
    Member (Error FederationError) r
  ) =>
  Local x ->
  CipherSuiteTag ->
  Qualified UserId ->
  Sem r ClientData
fetchClientData loc ciphersuite qtarget =
  mkClientData <$> getClientInfo loc qtarget ciphersuite
