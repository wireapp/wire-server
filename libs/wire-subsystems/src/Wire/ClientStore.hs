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
import Data.Time
import Imports
import Polysemy
import Wire.API.MLS.CipherSuite
import Wire.API.User.Client
import Wire.API.User.Client.Prekey
import Wire.API.UserMap

-- | A conditional change of the key of a signature scheme.
data MLSPublicKeyChange = MLSPublicKeyChange
  { scheme :: SignatureSchemeTag,
    -- | the current key, 'Nothing' if there is none
    expected :: Maybe ByteString,
    new :: ByteString
  }
  deriving stock (Eq, Show)

-- | Whether a change is applied, given the current key of its scheme.
changeApplied :: MLSPublicKeyChange -> Maybe ByteString -> Bool
changeApplied change current = current == Just change.new

data DuplicateMLSPublicKey = DuplicateMLSPublicKey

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
  LookupMLSPublicKey :: UserId -> ClientId -> SignatureSchemeTag -> ClientStore m (Maybe LByteString)
  -- | Set the keys of several signature schemes atomically, each only if its
  -- current key is still the expected one ('Nothing' for no key). Returns
  -- whether the keys were set: either all of them are, or none.
  SetMLSPublicKeys :: UserId -> ClientId -> [MLSPublicKeyChange] -> ClientStore m Bool

makeSem ''ClientStore
