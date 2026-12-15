{-# LANGUAGE TemplateHaskell #-}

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

module Wire.ClientStore where

import Data.Id
import Data.Json.Util (UTCTimeMillis)
import Data.Map.Strict qualified as Map
import Data.Time
import Imports
import Polysemy
import Wire.API.MLS.CipherSuite
import Wire.API.User.Client
import Wire.API.User.Client.Prekey
import Wire.API.UserMap

data DuplicateMLSPublicKey = DuplicateMLSPublicKey

-- | Keys and their package revision read from the same storage snapshot.
-- Clients whose keys predate revision tracking have no revision.
data MLSKeySnapshot = MLSKeySnapshot
  { revision :: Maybe MLSKeyRevision,
    keys :: Map SignatureSchemeTag ByteString
  }
  deriving stock (Eq, Show)

toMLSKeySnapshot :: [(Maybe MLSKeyRevision, SignatureSchemeTag, ByteString)] -> MLSKeySnapshot
toMLSKeySnapshot rows =
  MLSKeySnapshot
    { revision = listToMaybe rows >>= \(revision, _, _) -> revision,
      keys = Map.fromList [(scheme, key) | (_, scheme, key) <- rows]
    }

data ClientStore m a where
  -- Lifecycle
  Upsert :: UserId -> ClientId -> UTCTimeMillis -> NewClient -> ClientStore m (Maybe DuplicateMLSPublicKey)
  Delete :: UserId -> ClientId -> ClientStore m ()
  UpdateLabel :: UserId -> ClientId -> Maybe Text -> ClientStore m ()
  UpdateCapabilities :: UserId -> ClientId -> Maybe ClientCapabilityList -> ClientStore m ()
  UpdateLastActive :: UserId -> ClientId -> UTCTime -> ClientStore m ()
  -- Lookups
  LookupClient :: UserId -> ClientId -> ClientStore m (Maybe Client)
  LookupClients :: UserId -> ClientStore m [Client]
  LookupClientIds :: UserId -> ClientStore m [ClientId]
  LookupClientIdsBulk :: [UserId] -> ClientStore m UserClients
  LookupClientsBulk :: [UserId] -> ClientStore m (UserMap (Set Client))
  LookupPubClientsBulk :: [UserId] -> ClientStore m (UserMap (Set PubClient))
  LookupPrekeyIds :: UserId -> ClientId -> ClientStore m [PrekeyId]
  LookupPrekeyPresenceBulk :: [(UserId, ClientId)] -> ClientStore m (Set (UserId, ClientId))
  GetActivityTimestamps :: UserId -> ClientStore m [Maybe UTCTime]
  -- Proteus
  UpdatePrekeys :: UserId -> ClientId -> [UncheckedPrekeyBundle] -> ClientStore m ()
  ClaimPrekey :: UserId -> ClientId -> ClientStore m (Maybe ClientPrekey)
  -- MLS
  AddMLSPublicKeys :: UserId -> ClientId -> [(SignatureSchemeTag, ByteString)] -> ClientStore m (Maybe DuplicateMLSPublicKey)
  LookupMLSPublicKey :: UserId -> ClientId -> SignatureSchemeTag -> ClientStore m (Maybe LByteString)
  LookupMLSKeySnapshot :: UserId -> ClientId -> ClientStore m MLSKeySnapshot
  -- | Return snapshots only for requested clients with usable snapshot keys.
  LookupMLSKeySnapshotsBulk :: [(UserId, ClientId)] -> ClientStore m (Map (UserId, ClientId) MLSKeySnapshot)
  -- | Publish a fresh revision together with all changed signature keys.
  -- False means the write was rejected. Storage errors can leave its outcome
  -- unknown, so a caller must not discard staged packages on an exception.
  PublishMLSKeyRevision ::
    UserId ->
    ClientId ->
    Maybe MLSKeyRevision ->
    MLSKeyRevision ->
    -- | Expected and replacement keys, indexed by signature scheme.
    Map SignatureSchemeTag (ByteString, ByteString) ->
    ClientStore m Bool
  -- | Replace an expected MLS public key on the legacy path. A client
  -- that has published a package revision must use 'PublishMLSKeyRevision'.
  ReplaceMLSPublicKey ::
    UserId ->
    ClientId ->
    SignatureSchemeTag ->
    -- | expected key
    ByteString ->
    -- | new key
    ByteString ->
    ClientStore m (Either (Maybe ByteString) ())

makeSem ''ClientStore

canPublishMLSKeyRevision :: Maybe MLSKeyRevision -> MLSKeyRevision -> Map SignatureSchemeTag (ByteString, ByteString) -> Bool
canPublishMLSKeyRevision expected fresh changes =
  expected /= Just fresh && any (uncurry (/=)) changes
