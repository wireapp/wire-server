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

module Wire.MlsKeyPackageSubsystem.Interpreter
  ( interpretMlsKeyPackageSubsystem,
    deleteMlsKeyPackagesNotSignedBy,
  )
where

import Control.Concurrent qualified as C
import Control.Error (hush)
import Data.Id
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Time.Clock (NominalDiffTime)
import Data.Time.Clock.POSIX
import Imports
import Polysemy
import Polysemy.Resource (Resource, bracket)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage
import Wire.API.MLS.LeafNode
import Wire.API.MLS.Serialisation
import Wire.MlsKeyPackageStore qualified as Store
import Wire.MlsKeyPackageSubsystem (MlsKeyPackageSubsystem (..), validateKeyPackageLifetime)

-- FUTUREWORK: This should not depend on IO as this forces all unit-tests into IO as well.
interpretMlsKeyPackageSubsystem :: (Member Store.MlsKeyPackageStore r, Member (Embed IO) r, Member Resource r) => Maybe NominalDiffTime -> C.MVar () -> InterpreterFor MlsKeyPackageSubsystem r
interpretMlsKeyPackageSubsystem configuredLifetime lock = interpret $ \case
  InsertMlsKeyPackages u c ps -> insertMlsKeyPackages u c ps
  ClaimMlsKeyPackage u c s -> claimMlsKeyPackage configuredLifetime lock u c s
  HasMlsKeyPackages u c s -> hasMlsKeyPackages configuredLifetime u c s
  HasMlsKeyPackagesBulk requests -> hasMlsKeyPackagesBulk configuredLifetime requests
  CountMlsKeyPackages u c s -> countMlsKeyPackages configuredLifetime u c s
  DeleteMlsKeyPackages u c s rs -> deleteMlsKeyPackages u c s rs
  DeleteAllMlsKeyPackages u c ss -> deleteAllMlsKeyPackages u c ss
  DeleteMlsKeyPackagesNotSignedBy u c scheme key -> deleteMlsKeyPackagesNotSignedBy u c scheme key

insertMlsKeyPackages :: (Member Store.MlsKeyPackageStore r) => UserId -> ClientId -> [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] -> Sem r ()
insertMlsKeyPackages u c ps = Store.insertKeyPackages Nothing u c ps

hasMlsKeyPackages :: (Member Store.MlsKeyPackageStore r, Member (Embed IO) r) => Maybe NominalDiffTime -> UserId -> ClientId -> CipherSuiteTag -> Sem r Bool
hasMlsKeyPackages maxLifetime u c s = do
  rows <- Store.lookupKeyPackages Nothing u c s
  now <- embed getPOSIXTime
  pure . any (isUsable now maxLifetime) $ mapMaybe (decodeKeyPackage . snd) rows
  where
    isUsable now configuredLifetime package =
      case package.leafNode.source of
        LeafNodeSourceKeyPackage lifetime -> isRight (validateKeyPackageLifetime now configuredLifetime lifetime)
        _ -> False

hasMlsKeyPackagesBulk :: (Member Store.MlsKeyPackageStore r, Member (Embed IO) r) => Maybe NominalDiffTime -> [(UserId, ClientId, CipherSuiteTag)] -> Sem r (Set (UserId, ClientId, CipherSuiteTag))
hasMlsKeyPackagesBulk maxLifetime requests = do
  rows <- Store.lookupKeyPackagesBulk [(Nothing, u, c, s) | (u, c, s) <- requests]
  now <- embed getPOSIXTime
  pure . Set.fromList . map (\((_, u, c, s), _) -> (u, c, s)) . filter (any (isUsable now maxLifetime) . mapMaybe (decodeKeyPackage . snd) . snd) $ Map.toList rows
  where
    isUsable now configuredLifetime package =
      case package.leafNode.source of
        LeafNodeSourceKeyPackage lifetime -> isRight (validateKeyPackageLifetime now configuredLifetime lifetime)
        _ -> False

claimMlsKeyPackage ::
  (Member Store.MlsKeyPackageStore r, Member (Embed IO) r, Member Resource r) =>
  Maybe NominalDiffTime ->
  C.MVar () ->
  UserId ->
  ClientId ->
  CipherSuiteTag ->
  Sem r (Maybe (KeyPackageRef, KeyPackageData))
claimMlsKeyPackage maxLifetime lock u c s =
  bracket (embed $ C.takeMVar lock) (embed . C.putMVar lock) (const claim)
  where
    claim :: (Member Store.MlsKeyPackageStore r, Member (Embed IO) r) => Sem r (Maybe (KeyPackageRef, KeyPackageData))
    claim = claimWithRetries (3 :: Int)

    -- Candidates taken by concurrent claims can no longer be returned.
    -- Refresh the candidate list if none could be claimed.
    claimWithRetries :: (Member Store.MlsKeyPackageStore r, Member (Embed IO) r) => Int -> Sem r (Maybe (KeyPackageRef, KeyPackageData))
    claimWithRetries retries = do
      candidates <- getNonClaimedKeyPackages maxLifetime u c s
      case candidates of
        [] -> pure Nothing
        _ ->
          Store.claimKeyPackage Nothing u c s candidates >>= \case
            Nothing | retries > 0 -> claimWithRetries (retries - 1)
            claimed -> pure claimed

countMlsKeyPackages ::
  ( Member Store.MlsKeyPackageStore r,
    Member (Embed IO) r
  ) =>
  Maybe NominalDiffTime ->
  UserId ->
  ClientId ->
  CipherSuiteTag ->
  Sem r Int64
countMlsKeyPackages configuredLifetime u c s = fromIntegral . length <$> getNonClaimedKeyPackages configuredLifetime u c s

deleteMlsKeyPackages ::
  (Member Store.MlsKeyPackageStore r) =>
  UserId ->
  ClientId ->
  CipherSuiteTag ->
  [KeyPackageRef] ->
  Sem r ()
deleteMlsKeyPackages u c s rs = Store.deleteKeyPackages Nothing u c s rs

deleteAllMlsKeyPackages :: (Member Store.MlsKeyPackageStore r) => UserId -> ClientId -> [CipherSuiteTag] -> Sem r ()
deleteAllMlsKeyPackages u c ss = Store.deleteAllKeyPackages Nothing u c ss

deleteMlsKeyPackagesNotSignedBy :: (Member Store.MlsKeyPackageStore r) => UserId -> ClientId -> SignatureSchemeTag -> ByteString -> Sem r ()
deleteMlsKeyPackagesNotSignedBy u c scheme key =
  for_ (filter ((== scheme) . csSignatureScheme) [minBound .. maxBound]) $ \suite -> do
    rows <- Store.lookupKeyPackages Nothing u c suite
    -- key packages which cannot be decoded are deleted too
    let refs = [ref | (ref, packageData) <- rows, ((.leafNode.signatureKey) <$> decodeKeyPackage packageData) /= Just key]
    unless (null refs) $
      Store.deleteKeyPackages Nothing u c suite refs

-- | Fetch all unclaimed non-expired key packages for a given client and delete
-- from the database those that have expired.
getNonClaimedKeyPackages :: (Member Store.MlsKeyPackageStore r, Member (Embed IO) r) => Maybe NominalDiffTime -> UserId -> ClientId -> CipherSuiteTag -> Sem r [(KeyPackageRef, KeyPackageData)]
getNonClaimedKeyPackages maxLifetime u c s = do
  rows <- Store.lookupKeyPackages Nothing u c s
  now <- embed getPOSIXTime
  let decoded = mapMaybe (\row -> (,row) <$> decodeKeyPackage (snd row)) rows
      (expired, usable) = partition (isExpired now maxLifetime) decoded
  unless (null expired) $
    Store.deleteKeyPackages Nothing u c s (map (fst . snd) expired)
  pure (map snd usable)
  where
    isExpired now configuredLifetime (package, _) = case package.leafNode.source of
      LeafNodeSourceKeyPackage lifetime -> isLeft (validateKeyPackageLifetime now configuredLifetime lifetime)
      _ -> True

decodeKeyPackage :: KeyPackageData -> Maybe KeyPackage
decodeKeyPackage = fmap (.value) . hush . decodeMLS' @(RawMLS KeyPackage) . (.kpData)
