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

module Wire.MlsKeyPackageStore.Cassandra (interpretMlsKeyPackageStoreToCassandra) where

import Cassandra as C hiding (Client)
import Cassandra.Settings as C (SerialConsistency (LocalSerialConsistency), fromRow, serialConsistency)
import Control.Error (atMay)
import Control.Monad.Random (randomRIO)
import Data.Id
import Data.List.Extra (chunksOf)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Imports
import Polysemy
import Polysemy.Embed
import UnliftIO.Async (pooledForConcurrentlyN_, pooledMapConcurrentlyN)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage (KeyPackageData, KeyPackageRef)
import Wire.MlsKeyPackageStore (KeyPackageScope, MlsKeyPackageStore (..))

interpretMlsKeyPackageStoreToCassandra :: (Member (Embed IO) r) => ClientState -> InterpreterFor MlsKeyPackageStore r
interpretMlsKeyPackageStoreToCassandra cas =
  interpret $
    runEmbedded (runClient cas) . \case
      InsertKeyPackages revision u c ps -> embed $ insertKeyPackages revision u c ps
      LookupKeyPackages revision u c s -> embed $ lookupKeyPackages revision u c s
      LookupKeyPackagesBulk requests -> embed $ lookupKeyPackagesBulk requests
      DeleteKeyPackages revision u c s rs -> embed $ deleteKeyPackages revision u c s rs
      DeleteAllKeyPackages revision u c ss -> embed $ deleteAllKeyPackages revision u c ss
      ClaimKeyPackage revision u c s candidates -> embed $ claimKeyPackage revision u c s candidates

insertKeyPackages :: (MonadClient m) => Maybe MLSKeyRevision -> UserId -> ClientId -> [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] -> m ()
insertKeyPackages _ _ _ [] = pure ()
insertKeyPackages revision u c ps = retry x5 . batch $ do
  setType BatchLogged
  setConsistency LocalQuorum
  for_ ps $ \(r, s, p) -> case revision of
    Nothing -> addPrepQuery insertQuery (u, c, s, p, r)
    Just rev -> addPrepQuery insertRevisionQuery (u, c, rev, s, p, r)

lookupKeyPackages :: (MonadClient m) => Maybe MLSKeyRevision -> UserId -> ClientId -> CipherSuiteTag -> m [(KeyPackageRef, KeyPackageData)]
lookupKeyPackages revision u c s = retry x1 $ case revision of
  Nothing -> query lookupQuery (params LocalQuorum (u, c, s))
  Just rev -> query lookupRevisionQuery (params LocalQuorum (u, c, rev, s))

lookupKeyPackagesBulk :: (MonadClient m, MonadUnliftIO m) => [KeyPackageScope] -> m (Map KeyPackageScope [(KeyPackageRef, KeyPackageData)])
lookupKeyPackagesBulk requests =
  Map.fromListWith (<>) . concat
    <$> pooledMapConcurrentlyN 16 lookupClient (Map.toList grouped)
  where
    grouped = Map.fromListWith Set.union [((revision, u, c), Set.singleton s) | (revision, u, c, s) <- requests]

    lookupClient ((revision, u, c), suites) =
      fmap concat . for (chunksOf 8 (Set.toList suites)) $ \suiteChunk -> do
        rows <- retry x1 $ case revision of
          Nothing -> query lookupBulkQuery (params LocalQuorum (u, c, suiteChunk))
          Just rev -> query lookupRevisionBulkQuery (params LocalQuorum (u, c, rev, suiteChunk))
        pure [((revision, u, c, suite), [(ref, packageData)]) | (suite, ref, packageData) <- rows]

deleteKeyPackages :: (MonadClient m) => Maybe MLSKeyRevision -> UserId -> ClientId -> CipherSuiteTag -> [KeyPackageRef] -> m ()
deleteKeyPackages revision u c s rs = unless (null rs) $ retry x5 $ case revision of
  Nothing -> write deleteQuery (params LocalQuorum (u, c, s, rs))
  Just rev -> write deleteRevisionQuery (params LocalQuorum (u, c, rev, s, rs))

deleteAllKeyPackages :: (MonadClient m, MonadUnliftIO m, Foldable f) => Maybe MLSKeyRevision -> UserId -> ClientId -> f CipherSuiteTag -> m ()
deleteAllKeyPackages revision u c ss = pooledForConcurrentlyN_ 16 ss $ \s -> retry x5 $ case revision of
  Nothing -> write deleteAllQuery (params LocalQuorum (u, c, s))
  Just rev -> write deleteAllRevisionQuery (params LocalQuorum (u, c, rev, s))

-- | Claim ownership with a conditional delete. The reference binds the package
-- data, so a successful delete can return the data from the supplied candidate.
claimKeyPackage :: (MonadClient m) => Maybe MLSKeyRevision -> UserId -> ClientId -> CipherSuiteTag -> [(KeyPackageRef, KeyPackageData)] -> m (Maybe (KeyPackageRef, KeyPackageData))
claimKeyPackage revision u c s candidates =
  pick candidates >>= \case
    Nothing -> pure Nothing
    Just kp@(r, _) -> do
      rows <- case revision of
        Nothing -> trans claimKeyPackageQuery (claimParams (u, c, s, r))
        Just rev -> trans claimRevisionKeyPackageQuery (claimParams (u, c, rev, s, r))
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

insertRevisionQuery :: PrepQuery W (UserId, ClientId, MLSKeyRevision, CipherSuiteTag, KeyPackageData, KeyPackageRef) ()
insertRevisionQuery = "INSERT INTO mls_key_packages_by_revision (user, client, revision, cipher_suite, data, ref) VALUES (?, ?, ?, ?, ?, ?)"

lookupRevisionQuery :: PrepQuery R (UserId, ClientId, MLSKeyRevision, CipherSuiteTag) (KeyPackageRef, KeyPackageData)
lookupRevisionQuery = "SELECT ref, data FROM mls_key_packages_by_revision WHERE user = ? AND client = ? AND revision = ? AND cipher_suite = ?"

lookupRevisionBulkQuery :: PrepQuery R (UserId, ClientId, MLSKeyRevision, [CipherSuiteTag]) (CipherSuiteTag, KeyPackageRef, KeyPackageData)
lookupRevisionBulkQuery = "SELECT cipher_suite, ref, data FROM mls_key_packages_by_revision WHERE user = ? AND client = ? AND revision = ? AND cipher_suite IN ?"

deleteRevisionQuery :: PrepQuery W (UserId, ClientId, MLSKeyRevision, CipherSuiteTag, [KeyPackageRef]) ()
deleteRevisionQuery = "DELETE FROM mls_key_packages_by_revision WHERE user = ? AND client = ? AND revision = ? AND cipher_suite = ? AND ref IN ?"

deleteAllRevisionQuery :: PrepQuery W (UserId, ClientId, MLSKeyRevision, CipherSuiteTag) ()
deleteAllRevisionQuery = "DELETE FROM mls_key_packages_by_revision WHERE user = ? AND client = ? AND revision = ? AND cipher_suite = ?"

claimRevisionKeyPackageQuery :: PrepQuery W (UserId, ClientId, MLSKeyRevision, CipherSuiteTag, KeyPackageRef) Row
claimRevisionKeyPackageQuery = "DELETE FROM mls_key_packages_by_revision WHERE user = ? AND client = ? AND revision = ? AND cipher_suite = ? AND ref = ? IF EXISTS"
