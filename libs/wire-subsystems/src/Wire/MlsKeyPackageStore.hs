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

module Wire.MlsKeyPackageStore where

import Data.Id
import Data.Map qualified as Map
import Imports
import Polysemy
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage

-- | 'Nothing' addresses the packages that predate key revision tracking.
-- A revision scopes every operation, including deletion and consumption.
type KeyPackageScope = (Maybe MLSKeyRevision, UserId, ClientId, CipherSuiteTag)

data MlsKeyPackageStore m a where
  InsertKeyPackages :: Maybe MLSKeyRevision -> UserId -> ClientId -> [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] -> MlsKeyPackageStore m ()
  LookupKeyPackages :: Maybe MLSKeyRevision -> UserId -> ClientId -> CipherSuiteTag -> MlsKeyPackageStore m [(KeyPackageRef, KeyPackageData)]
  LookupKeyPackagesBulk :: [KeyPackageScope] -> MlsKeyPackageStore m (Map.Map KeyPackageScope [(KeyPackageRef, KeyPackageData)])
  DeleteKeyPackages :: Maybe MLSKeyRevision -> UserId -> ClientId -> CipherSuiteTag -> [KeyPackageRef] -> MlsKeyPackageStore m ()
  DeleteAllKeyPackages :: Maybe MLSKeyRevision -> UserId -> ClientId -> [CipherSuiteTag] -> MlsKeyPackageStore m ()
  -- | Best-effort cleanup of a revision that can no longer be published.
  DeleteObsoleteKeyPackages :: UserId -> ClientId -> MLSKeyRevision -> MlsKeyPackageStore m ()
  -- | Remove and return one of the previously read, validated candidates.
  -- Return a package only if it was consumed by this claim. PostgreSQL tries
  -- all supplied refs, while Cassandra attempts a conditional delete of one.
  ClaimKeyPackage :: Maybe MLSKeyRevision -> UserId -> ClientId -> CipherSuiteTag -> [(KeyPackageRef, KeyPackageData)] -> MlsKeyPackageStore m (Maybe (KeyPackageRef, KeyPackageData))

makeSem ''MlsKeyPackageStore
