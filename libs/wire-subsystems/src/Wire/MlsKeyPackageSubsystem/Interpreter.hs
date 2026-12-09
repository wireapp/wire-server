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
import Wire.ClientStore (ClientStore, MLSKeySnapshot (..), lookupMLSKeySnapshot)
import Wire.MlsKeyPackageStore qualified as Store
import Wire.MlsKeyPackageSubsystem (MlsKeyPackageSubsystem (..), validateKeyPackageLifetime)

-- FUTUREWORK: This should not depend on IO as this forces all unit-tests into IO as well.
interpretMlsKeyPackageSubsystem :: (Members '[ClientStore, Store.MlsKeyPackageStore, Embed IO, Resource] r) => Maybe NominalDiffTime -> C.MVar () -> InterpreterFor MlsKeyPackageSubsystem r
interpretMlsKeyPackageSubsystem configuredLifetime lock = interpret $ \case
  InsertMlsKeyPackages u c ps -> insertMlsKeyPackages u c ps
  WriteValidatedMlsKeyPackages u c snapshot replaceSuites packages -> do
    current <- lookupMLSKeySnapshot u c
    if current /= snapshot
      then pure False
      else do
        unless (null replaceSuites) $ Store.deleteAllKeyPackages snapshot.revision u c replaceSuites
        Store.insertKeyPackages snapshot.revision u c packages
        (== snapshot) <$> lookupMLSKeySnapshot u c
  ClaimMlsKeyPackage u c s -> claimMlsKeyPackage configuredLifetime lock u c s
  HasMlsKeyPackages u c s -> hasMlsKeyPackages configuredLifetime u c s
  HasMlsKeyPackagesBulk requests -> hasMlsKeyPackagesBulk configuredLifetime requests
  CountMlsKeyPackages u c s -> countMlsKeyPackages configuredLifetime u c s
  DeleteMlsKeyPackages u c s rs -> do
    snapshot <- lookupMLSKeySnapshot u c
    Store.deleteKeyPackages snapshot.revision u c s rs
  DeleteAllMlsKeyPackages u c ss -> do
    snapshot <- lookupMLSKeySnapshot u c
    Store.deleteAllKeyPackages snapshot.revision u c ss
  DeleteMlsKeyPackagesNotSignedBy u c scheme key -> deleteMlsKeyPackagesNotSignedBy u c scheme key

insertMlsKeyPackages :: (Member Store.MlsKeyPackageStore r) => UserId -> ClientId -> [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] -> Sem r ()
insertMlsKeyPackages u c ps = Store.insertKeyPackages Nothing u c ps

hasMlsKeyPackages :: (Members '[ClientStore, Store.MlsKeyPackageStore, Embed IO] r) => Maybe NominalDiffTime -> UserId -> ClientId -> CipherSuiteTag -> Sem r Bool
hasMlsKeyPackages lifetime u c s =
  Set.member (u, c, s) <$> hasMlsKeyPackagesBulk lifetime [(u, c, s)]

hasMlsKeyPackagesBulk :: (Members '[ClientStore, Store.MlsKeyPackageStore, Embed IO] r) => Maybe NominalDiffTime -> [(UserId, ClientId, CipherSuiteTag)] -> Sem r (Set (UserId, ClientId, CipherSuiteTag))
hasMlsKeyPackagesBulk maxLifetime requests = do
  let clients = Set.toList $ Set.fromList [(u, c) | (u, c, _) <- requests]
  snapshots <- Map.fromList <$> for clients (\identity@(u, c) -> (identity,) <$> lookupMLSKeySnapshot u c)
  rows <-
    Store.lookupKeyPackagesBulk
      [(snapshot.revision, u, c, s) | (u, c, s) <- requests, Just snapshot <- [Map.lookup (u, c) snapshots]]
  now <- embed getPOSIXTime
  let available =
        [ (u, c, s)
        | ((_, u, c, s), packages) <- Map.toList rows,
          Just snapshot <- [Map.lookup (u, c) snapshots],
          any (isUsable now maxLifetime snapshot s) (mapMaybe (decodeKeyPackage . snd) packages)
        ]
  -- Recheck only clients for whom we found a usable package.
  let found = Set.toList $ Set.fromList [(u, c) | (u, c, _) <- available]
  stable <-
    fmap Set.fromList
      . filterM
        ( \identity@(u, c) -> do
            current <- lookupMLSKeySnapshot u c
            pure (Map.lookup identity snapshots == Just current)
        )
      $ found
  pure $ Set.fromList [entry | entry@(u, c, _) <- available, Set.member (u, c) stable]

claimMlsKeyPackage ::
  (Members '[ClientStore, Store.MlsKeyPackageStore, Embed IO, Resource] r) =>
  Maybe NominalDiffTime ->
  C.MVar () ->
  UserId ->
  ClientId ->
  CipherSuiteTag ->
  Sem r (Maybe (KeyPackageRef, KeyPackageData))
claimMlsKeyPackage maxLifetime lock u c s =
  bracket (embed $ C.takeMVar lock) (embed . C.putMVar lock) (const $ claimWithRetries maxRetries)
  where
    maxRetries = 3 :: Int

    -- Candidates taken by concurrent claims can no longer be returned.
    -- Refresh the candidate list if none could be claimed.
    claimWithRetries retries = do
      snapshot <- lookupMLSKeySnapshot u c
      candidates <- getNonClaimedKeyPackages maxLifetime snapshot u c s
      case candidates of
        [] -> pure Nothing
        _ ->
          Store.claimKeyPackage snapshot.revision u c s candidates >>= \case
            Nothing | retries > 0 -> retryClaim retries
            claimed -> do
              current <- lookupMLSKeySnapshot u c
              if current == snapshot
                then pure claimed
                else retryClaim retries

    retryClaim retries
      | retries > 0 = claimWithRetries (retries - 1)
      | otherwise = pure Nothing

countMlsKeyPackages ::
  (Members '[ClientStore, Store.MlsKeyPackageStore, Embed IO] r) =>
  Maybe NominalDiffTime ->
  UserId ->
  ClientId ->
  CipherSuiteTag ->
  Sem r Int64
countMlsKeyPackages configuredLifetime u c s = do
  snapshot <- lookupMLSKeySnapshot u c
  packages <- getNonClaimedKeyPackages configuredLifetime snapshot u c s
  current <- lookupMLSKeySnapshot u c
  pure $ if current == snapshot then fromIntegral (length packages) else 0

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
getNonClaimedKeyPackages :: (Members '[Store.MlsKeyPackageStore, Embed IO] r) => Maybe NominalDiffTime -> MLSKeySnapshot -> UserId -> ClientId -> CipherSuiteTag -> Sem r [(KeyPackageRef, KeyPackageData)]
getNonClaimedKeyPackages maxLifetime snapshot u c s = do
  rows <- Store.lookupKeyPackages snapshot.revision u c s
  now <- embed getPOSIXTime
  let decoded = mapMaybe (\row -> (,row) <$> decodeKeyPackage (snd row)) rows
      (usable, expired) = partition (hasValidLifetime now maxLifetime . fst) decoded
  unless (null expired) $
    Store.deleteKeyPackages snapshot.revision u c s (map (fst . snd) expired)
  pure [row | (package, row) <- usable, matchesKey snapshot s package]

isUsable :: POSIXTime -> Maybe NominalDiffTime -> MLSKeySnapshot -> CipherSuiteTag -> KeyPackage -> Bool
isUsable now maxLifetime snapshot suite package =
  hasValidLifetime now maxLifetime package && matchesKey snapshot suite package

hasValidLifetime :: POSIXTime -> Maybe NominalDiffTime -> KeyPackage -> Bool
hasValidLifetime now maxLifetime package = case package.leafNode.source of
  LeafNodeSourceKeyPackage lifetime -> isRight (validateKeyPackageLifetime now maxLifetime lifetime)
  _ -> False

matchesKey :: MLSKeySnapshot -> CipherSuiteTag -> KeyPackage -> Bool
matchesKey snapshot suite package =
  Map.lookup (csSignatureScheme suite) snapshot.keys == Just package.leafNode.signatureKey

decodeKeyPackage :: KeyPackageData -> Maybe KeyPackage
decodeKeyPackage = fmap (.value) . hush . decodeMLS' @(RawMLS KeyPackage) . (.kpData)
