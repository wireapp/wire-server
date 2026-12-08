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

module Wire.MlsKeyPackageStore.Cassandra (interpretMlsKeyPackageStoreWithCassandraLegacy) where

import Cassandra as C
import Cassandra.Settings as C (SerialConsistency (LocalSerialConsistency), fromRow, serialConsistency)
import Control.Error (atMay)
import Control.Monad.Random (randomRIO)
import Data.Id
import Data.List.Extra (chunksOf)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Imports
import Polysemy
import UnliftIO.Async (pooledForConcurrentlyN_, pooledMapConcurrentlyN)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage (KeyPackageData, KeyPackageRef)
import Wire.MlsKeyPackageStore (KeyPackageScope, MlsKeyPackageStore (..))
import Wire.MlsKeyPackageStore.Postgres (runMlsKeyPackageStorePostgres)
import Wire.Postgres (PGConstraints)

-- | Use Cassandra for legacy packages and PostgreSQL for every revision.
-- A failure in either backend propagates to the caller.
interpretMlsKeyPackageStoreWithCassandraLegacy :: forall r. (PGConstraints r) => ClientState -> InterpreterFor MlsKeyPackageStore r
interpretMlsKeyPackageStoreWithCassandraLegacy cas = interpret $ \case
  InsertKeyPackages Nothing u c ps -> runLegacy $ insertKeyPackages u c ps
  LookupKeyPackages Nothing u c s -> runLegacy $ lookupKeyPackages u c s
  DeleteKeyPackages Nothing u c s rs -> runLegacy $ deleteKeyPackages u c s rs
  DeleteAllKeyPackages Nothing u c ss -> runLegacy $ deleteAllKeyPackages u c ss
  ClaimKeyPackage Nothing u c s candidates -> runLegacy $ claimKeyPackage u c s candidates
  LookupKeyPackagesBulk requests -> do
    let (legacy, versioned) = partition (\(revision, _, _, _) -> isNothing revision) requests
    legacyRows <- if null legacy then pure mempty else runLegacy $ lookupKeyPackagesBulk legacy
    versionedRows <- runMlsKeyPackageStorePostgres (LookupKeyPackagesBulk versioned)
    pure (legacyRows <> versionedRows)
  request -> runMlsKeyPackageStorePostgres request
  where
    runLegacy :: C.Client a -> Sem r a
    runLegacy action = embed (runClient cas action)

insertKeyPackages :: (MonadClient m) => UserId -> ClientId -> [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] -> m ()
insertKeyPackages _ _ [] = pure ()
insertKeyPackages u c ps = retry x5 . batch $ do
  setType BatchLogged
  setConsistency LocalQuorum
  for_ ps $ \(r, s, p) -> addPrepQuery insertQuery (u, c, s, p, r)

lookupKeyPackages :: (MonadClient m) => UserId -> ClientId -> CipherSuiteTag -> m [(KeyPackageRef, KeyPackageData)]
lookupKeyPackages u c s = retry x1 $ query lookupQuery (params LocalQuorum (u, c, s))

lookupKeyPackagesBulk :: (MonadClient m, MonadUnliftIO m) => [KeyPackageScope] -> m (Map KeyPackageScope [(KeyPackageRef, KeyPackageData)])
lookupKeyPackagesBulk requests =
  Map.fromListWith (<>) . concat
    <$> pooledMapConcurrentlyN 16 lookupClient (Map.toList grouped)
  where
    grouped = Map.fromListWith Set.union [((u, c), Set.singleton s) | (_, u, c, s) <- requests]

    lookupClient ((u, c), suites) =
      fmap concat . for (chunksOf 8 (Set.toList suites)) $ \suiteChunk -> do
        rows <- retry x1 $ query lookupBulkQuery (params LocalQuorum (u, c, suiteChunk))
        pure [((Nothing, u, c, suite), [(ref, packageData)]) | (suite, ref, packageData) <- rows]

deleteKeyPackages :: (MonadClient m) => UserId -> ClientId -> CipherSuiteTag -> [KeyPackageRef] -> m ()
deleteKeyPackages u c s rs = unless (null rs) $ retry x5 $ write deleteQuery (params LocalQuorum (u, c, s, rs))

deleteAllKeyPackages :: (MonadClient m, MonadUnliftIO m, Foldable f) => UserId -> ClientId -> f CipherSuiteTag -> m ()
deleteAllKeyPackages u c ss = pooledForConcurrentlyN_ 16 ss $ \s -> retry x5 $ write deleteAllQuery (params LocalQuorum (u, c, s))

-- | Claim ownership with a conditional delete. The reference binds the package
-- data, so a successful delete can return the data from the supplied candidate.
claimKeyPackage :: (MonadClient m) => UserId -> ClientId -> CipherSuiteTag -> [(KeyPackageRef, KeyPackageData)] -> m (Maybe (KeyPackageRef, KeyPackageData))
claimKeyPackage u c s candidates =
  pick candidates >>= \case
    Nothing -> pure Nothing
    Just kp@(r, _) -> do
      rows <- trans claimKeyPackageQuery (claimParams (u, c, s, r))
      pure $ case rows of
        [row] | C.fromRow 0 row == Right (Just True) -> Just kp
        _ -> Nothing
  where
    claimParams args = (params LocalQuorum args) {serialConsistency = Just LocalSerialConsistency}
    pick [] = pure Nothing
    pick xs = do
      i <- liftIO $ randomRIO (0, length xs - 1)
      pure (atMay xs i)

insertQuery :: PrepQuery W (UserId, ClientId, CipherSuiteTag, KeyPackageData, KeyPackageRef) ()
insertQuery = "INSERT INTO mls_key_packages (user, client, cipher_suite, data, ref) VALUES (?, ?, ?, ?, ?)"

lookupQuery :: PrepQuery R (UserId, ClientId, CipherSuiteTag) (KeyPackageRef, KeyPackageData)
lookupQuery = "SELECT ref, data FROM mls_key_packages WHERE user = ? AND client = ? AND cipher_suite = ?"

lookupBulkQuery :: PrepQuery R (UserId, ClientId, [CipherSuiteTag]) (CipherSuiteTag, KeyPackageRef, KeyPackageData)
lookupBulkQuery = "SELECT cipher_suite, ref, data FROM mls_key_packages WHERE user = ? AND client = ? AND cipher_suite IN ?"

deleteQuery :: PrepQuery W (UserId, ClientId, CipherSuiteTag, [KeyPackageRef]) ()
deleteQuery = "DELETE FROM mls_key_packages WHERE user = ? AND client = ? AND cipher_suite = ? AND ref IN ?"

deleteAllQuery :: PrepQuery W (UserId, ClientId, CipherSuiteTag) ()
deleteAllQuery = "DELETE FROM mls_key_packages WHERE user = ? AND client = ? AND cipher_suite = ?"

claimKeyPackageQuery :: PrepQuery W (UserId, ClientId, CipherSuiteTag, KeyPackageRef) Row
claimKeyPackageQuery = "DELETE FROM mls_key_packages WHERE user = ? AND client = ? AND cipher_suite = ? AND ref = ? IF EXISTS"
