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

module Wire.MlsKeyRotationSubsystem where

import Data.Id
import Data.Set qualified as Set
import Imports
import Polysemy
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage (KeyPackageData, KeyPackageRef)
import Wire.ClientStore qualified as Client
import Wire.MlsKeyPackageStore qualified as Package
import Wire.Sem.Random qualified as Random

data MlsKeyRotationSubsystem m a where
  -- | Stage validated packages and publish a new revision. 'Nothing' means
  -- publication was rejected or there were no key changes.
  PublishMLSKeyRotation ::
    UserId ->
    ClientId ->
    Maybe MLSKeyRevision ->
    Map SignatureSchemeTag (ByteString, ByteString) ->
    [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] ->
    MlsKeyRotationSubsystem m (Maybe MLSKeyRevision)

makeSem ''MlsKeyRotationSubsystem

interpretMlsKeyRotationSubsystem ::
  (Members '[Client.ClientStore, Package.MlsKeyPackageStore, Random.Random] r) =>
  InterpreterFor MlsKeyRotationSubsystem r
interpretMlsKeyRotationSubsystem = interpret $ \case
  PublishMLSKeyRotation user client expected changes packages -> do
    fresh <- Random.newId
    if Client.canPublishMLSKeyRevision expected fresh changes
      then do
        Package.insertKeyPackages (Just fresh) user client packages
        published <- Client.publishMLSKeyRevision user client expected fresh changes
        if published
          then do
            for_ expected (Package.deleteObsoleteKeyPackages user client)
            pure (Just fresh)
          else do
            -- A storage error exits before this branch. Only a definite
            -- rejection makes it safe to remove packages from this attempt.
            let suites = Set.toList $ Set.fromList [suite | (_, suite, _) <- packages]
            Package.deleteAllKeyPackages (Just fresh) user client suites
            pure Nothing
      else pure Nothing
