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

module Wire.MlsKeyPackageStore.Postgres
  ( interpretMlsKeyPackageStoreToPostgres,
    runMlsKeyPackageStorePostgres,
    claimKeyPackageStatement,
  )
where

import Data.Id
import Data.Map qualified as Map
import Data.UUID (UUID)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Hasql.Pool qualified as HasqlPool
import Hasql.Statement qualified as Hasql
import Hasql.TH
import Imports
import Polysemy
import Polysemy.Error (catch)
import Polysemy.TinyLog (TinyLog)
import Polysemy.TinyLog qualified as TinyLog
import System.Logger.Message (field, msg)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.KeyPackage hiding (DeleteKeyPackages)
import Wire.API.PostgresMarshall
import Wire.MlsKeyPackageStore (KeyPackageScope, MlsKeyPackageStore (..))
import Wire.Postgres

interpretMlsKeyPackageStoreToPostgres ::
  (PGConstraints r, Member TinyLog r) =>
  InterpreterFor MlsKeyPackageStore r
interpretMlsKeyPackageStoreToPostgres = interpret runMlsKeyPackageStorePostgres

runMlsKeyPackageStorePostgres :: (PGConstraints r, Member TinyLog r) => MlsKeyPackageStore m a -> Sem r a
runMlsKeyPackageStorePostgres = \case
  InsertKeyPackages revision u c kps -> insertKeyPackagesPg revision u c kps
  LookupKeyPackages revision u c s ->
    toList <$> case revision of
      Nothing -> runStatement (u, c, s) lookupStatement
      Just rev -> runStatement (u, c, rev, s) lookupRevisionStatement
  LookupKeyPackagesBulk requests -> lookupKeyPackagesBulkPg requests
  DeleteKeyPackages revision u c s rs -> unless (null rs) $ case revision of
    Nothing -> runStatement (u, c, s, Vector.fromList rs) deleteKeyPackagesStatement
    Just rev -> runStatement (u, c, rev, s, Vector.fromList rs) deleteRevisionKeyPackagesStatement
  DeleteAllKeyPackages revision u c ss -> unless (null ss) $ case revision of
    Nothing -> runStatement (u, c, Vector.fromList ss) deleteAllKeyPackagesStatement
    Just rev -> runStatement (u, c, rev, Vector.fromList ss) deleteAllRevisionKeyPackagesStatement
  DeleteObsoleteKeyPackages u c revision ->
    catch @HasqlPool.UsageError
      (runStatement (u, c, revision) deleteObsoleteKeyPackagesStatement)
      ( \err ->
          TinyLog.warn $
            field "error" (show err :: String)
              . msg ("Could not delete obsolete MLS key packages" :: ByteString)
      )
  ClaimKeyPackage revision u c s candidates
    | null candidates -> pure Nothing
    | otherwise -> case revision of
        Nothing -> runStatement (u, c, s, Vector.fromList (map fst candidates)) claimKeyPackageStatement
        Just rev -> runStatement (u, c, rev, s, Vector.fromList (map fst candidates)) claimRevisionKeyPackageStatement

insertKeyPackagesPg :: (PGConstraints r) => Maybe MLSKeyRevision -> UserId -> ClientId -> [(KeyPackageRef, CipherSuiteTag, KeyPackageData)] -> Sem r ()
insertKeyPackagesPg _ _ _ [] = pure ()
insertKeyPackagesPg revision u c kps = case revision of
  Nothing -> runStatement (u, c, suites, refs, packages) insertStatement
  Just rev -> runStatement (u, c, rev, suites, refs, packages) insertRevisionStatement
  where
    suites = Vector.fromList [s | (_, s, _) <- kps]
    refs = Vector.fromList [r | (r, _, _) <- kps]
    packages = Vector.fromList [d | (_, _, d) <- kps]

-- | Bulk insert. A key package ref is a hash of the cipher suite and the key
-- package data, so a conflicting row already holds the same data and
-- @DO NOTHING@ is sufficient (it also tolerates duplicates within one batch).
insertStatement :: Hasql.Statement (UserId, ClientId, Vector CipherSuiteTag, Vector KeyPackageRef, Vector KeyPackageData) ()
insertStatement =
  lmapPG
    ( [resultlessStatement|INSERT INTO mls_key_packages (user_id, client, cipher_suite, ref, data)
                           SELECT $1 :: uuid, $2 :: text, s, r, d
                           FROM unnest ($3 :: int4[], $4 :: bytea[], $5 :: bytea[]) AS t(s, r, d)
                           ON CONFLICT (user_id, client, cipher_suite, ref) DO NOTHING
                          |] ::
        Hasql.Statement (UUID, Text, Vector Int32, Vector ByteString, Vector ByteString) ()
    )

-- | Atomically remove and return one random key package among the given
-- candidate refs. Rows that are locked by a concurrent claim are skipped, so
-- two concurrent claims (possibly on different brig instances) never hand out
-- the same key package.
claimKeyPackageStatement :: Hasql.Statement (UserId, ClientId, CipherSuiteTag, Vector KeyPackageRef) (Maybe (KeyPackageRef, KeyPackageData))
claimKeyPackageStatement =
  dimapPG
    ( [maybeStatement|DELETE FROM mls_key_packages
                      WHERE user_id = $1 :: uuid AND client = $2 :: text AND cipher_suite = $3 :: int4
                        AND ref = (SELECT ref FROM mls_key_packages
                                   WHERE user_id = $1 :: uuid AND client = $2 :: text AND cipher_suite = $3 :: int4
                                     AND ref = ANY ($4 :: bytea[])
                                   ORDER BY random()
                                   LIMIT 1
                                   FOR UPDATE SKIP LOCKED)
                      RETURNING ref :: bytea, data :: bytea
                     |] ::
        Hasql.Statement (UUID, Text, Int32, Vector ByteString) (Maybe (ByteString, ByteString))
    )

lookupStatement :: Hasql.Statement (UserId, ClientId, CipherSuiteTag) (Vector (KeyPackageRef, KeyPackageData))
lookupStatement =
  dimapPG
    [vectorStatement|SELECT ref :: bytea, data :: bytea
                     FROM mls_key_packages
                     WHERE user_id = $1 :: uuid AND client = $2 :: text AND cipher_suite = $3 :: int4
                    |]

-- | Look up key packages for many (user, client, cipher suite) triples with a
-- single unnest-join query. Keys without matching rows are absent from the
-- result (same contract as the Cassandra interpreter).
lookupKeyPackagesBulkPg ::
  (PGConstraints r) =>
  [KeyPackageScope] ->
  Sem r (Map.Map KeyPackageScope [(KeyPackageRef, KeyPackageData)])
lookupKeyPackagesBulkPg requests = do
  legacyRows <-
    if null legacy
      then pure []
      else
        runStatement
          (Vector.fromList [u | (u, _, _) <- legacy], Vector.fromList [c | (_, c, _) <- legacy], Vector.fromList [s | (_, _, s) <- legacy])
          lookupBulkStatement
  revisionRows <-
    if null versioned
      then pure []
      else
        toList
          <$> runStatement
            ( Vector.fromList [u | (_, u, _, _) <- versioned],
              Vector.fromList [c | (_, _, c, _) <- versioned],
              Vector.fromList [rev | (rev, _, _, _) <- versioned],
              Vector.fromList [s | (_, _, _, s) <- versioned]
            )
            lookupRevisionBulkStatement
  pure . Map.fromListWith (<>) $
    [((Nothing, u, c, s), [(ref, dat)]) | (u, c, s, ref, dat) <- legacyRows]
      <> [((Just rev, u, c, s), [(ref, dat)]) | (rev, u, c, s, ref, dat) <- revisionRows]
  where
    unique = Map.keys (Map.fromList [(scope, ()) | scope <- requests])
    legacy = [(u, c, s) | (Nothing, u, c, s) <- unique]
    versioned = [(rev, u, c, s) | (Just rev, u, c, s) <- unique]

lookupBulkStatement ::
  Hasql.Statement
    (Vector UserId, Vector ClientId, Vector CipherSuiteTag)
    [(UserId, ClientId, CipherSuiteTag, KeyPackageRef, KeyPackageData)]
lookupBulkStatement =
  dimapPG
    ( [vectorStatement|SELECT k.user_id :: uuid, k.client :: text, k.cipher_suite :: int4, k.ref :: bytea, k.data :: bytea
                       FROM mls_key_packages k
                       JOIN unnest ($1 :: uuid[], $2 :: text[], $3 :: int4[]) AS q(u, c, s)
                         ON k.user_id = q.u AND k.client = q.c AND k.cipher_suite = q.s
                      |] ::
        Hasql.Statement
          (Vector UUID, Vector Text, Vector Int32)
          (Vector (UUID, Text, Int32, ByteString, ByteString))
    )

deleteKeyPackagesStatement :: Hasql.Statement (UserId, ClientId, CipherSuiteTag, Vector KeyPackageRef) ()
deleteKeyPackagesStatement =
  lmapPG
    ( [resultlessStatement|DELETE FROM mls_key_packages
                           WHERE user_id = $1 :: uuid AND client = $2 :: text AND cipher_suite = $3 :: int4 AND ref = ANY ($4 :: bytea[])
                          |] ::
        Hasql.Statement (UUID, Text, Int32, Vector ByteString) ()
    )

deleteAllKeyPackagesStatement :: Hasql.Statement (UserId, ClientId, Vector CipherSuiteTag) ()
deleteAllKeyPackagesStatement =
  lmapPG
    ( [resultlessStatement|DELETE FROM mls_key_packages
                           WHERE user_id = $1 :: uuid AND client = $2 :: text AND cipher_suite = ANY ($3 :: int4[])
                          |] ::
        Hasql.Statement (UUID, Text, Vector Int32) ()
    )

insertRevisionStatement :: Hasql.Statement (UserId, ClientId, MLSKeyRevision, Vector CipherSuiteTag, Vector KeyPackageRef, Vector KeyPackageData) ()
insertRevisionStatement =
  lmapPG
    ( [resultlessStatement|INSERT INTO mls_key_packages_by_revision (user_id, client, revision, cipher_suite, ref, data)
                         SELECT $1 :: uuid, $2 :: text, $3 :: uuid, s, r, d
                         FROM unnest ($4 :: int4[], $5 :: bytea[], $6 :: bytea[]) AS t(s, r, d)
                         ON CONFLICT (user_id, client, revision, cipher_suite, ref) DO NOTHING
                        |] ::
        Hasql.Statement (UUID, Text, UUID, Vector Int32, Vector ByteString, Vector ByteString) ()
    )

lookupRevisionStatement :: Hasql.Statement (UserId, ClientId, MLSKeyRevision, CipherSuiteTag) (Vector (KeyPackageRef, KeyPackageData))
lookupRevisionStatement =
  dimapPG
    [vectorStatement|SELECT ref :: bytea, data :: bytea
                     FROM mls_key_packages_by_revision
                     WHERE user_id = $1 :: uuid AND client = $2 :: text AND revision = $3 :: uuid AND cipher_suite = $4 :: int4
                    |]

lookupRevisionBulkStatement ::
  Hasql.Statement
    (Vector UserId, Vector ClientId, Vector MLSKeyRevision, Vector CipherSuiteTag)
    (Vector (MLSKeyRevision, UserId, ClientId, CipherSuiteTag, KeyPackageRef, KeyPackageData))
lookupRevisionBulkStatement =
  dimapPG
    ( [vectorStatement|SELECT k.revision :: uuid, k.user_id :: uuid, k.client :: text, k.cipher_suite :: int4, k.ref :: bytea, k.data :: bytea
                     FROM mls_key_packages_by_revision k
                     JOIN unnest ($1 :: uuid[], $2 :: text[], $3 :: uuid[], $4 :: int4[]) AS q(u, c, r, s)
                       ON k.user_id = q.u AND k.client = q.c AND k.revision = q.r AND k.cipher_suite = q.s
                    |] ::
        Hasql.Statement (Vector UUID, Vector Text, Vector UUID, Vector Int32) (Vector (UUID, UUID, Text, Int32, ByteString, ByteString))
    )

deleteRevisionKeyPackagesStatement :: Hasql.Statement (UserId, ClientId, MLSKeyRevision, CipherSuiteTag, Vector KeyPackageRef) ()
deleteRevisionKeyPackagesStatement =
  lmapPG
    ( [resultlessStatement|DELETE FROM mls_key_packages_by_revision
                         WHERE user_id = $1 :: uuid AND client = $2 :: text AND revision = $3 :: uuid AND cipher_suite = $4 :: int4 AND ref = ANY ($5 :: bytea[])
                        |] ::
        Hasql.Statement (UUID, Text, UUID, Int32, Vector ByteString) ()
    )

deleteAllRevisionKeyPackagesStatement :: Hasql.Statement (UserId, ClientId, MLSKeyRevision, Vector CipherSuiteTag) ()
deleteAllRevisionKeyPackagesStatement =
  lmapPG
    ( [resultlessStatement|DELETE FROM mls_key_packages_by_revision
                         WHERE user_id = $1 :: uuid AND client = $2 :: text AND revision = $3 :: uuid AND cipher_suite = ANY ($4 :: int4[])
                        |] ::
        Hasql.Statement (UUID, Text, UUID, Vector Int32) ()
    )

deleteObsoleteKeyPackagesStatement :: Hasql.Statement (UserId, ClientId, MLSKeyRevision) ()
deleteObsoleteKeyPackagesStatement =
  lmapPG
    ( [resultlessStatement|DELETE FROM mls_key_packages_by_revision
                         WHERE user_id = $1 :: uuid AND client = $2 :: text AND revision = $3 :: uuid
                        |] ::
        Hasql.Statement (UUID, Text, UUID) ()
    )

claimRevisionKeyPackageStatement :: Hasql.Statement (UserId, ClientId, MLSKeyRevision, CipherSuiteTag, Vector KeyPackageRef) (Maybe (KeyPackageRef, KeyPackageData))
claimRevisionKeyPackageStatement =
  dimapPG
    ( [maybeStatement|DELETE FROM mls_key_packages_by_revision
                    WHERE user_id = $1 :: uuid AND client = $2 :: text AND revision = $3 :: uuid AND cipher_suite = $4 :: int4
                      AND ref = (SELECT ref FROM mls_key_packages_by_revision
                                 WHERE user_id = $1 :: uuid AND client = $2 :: text AND revision = $3 :: uuid AND cipher_suite = $4 :: int4
                                   AND ref = ANY ($5 :: bytea[])
                                 ORDER BY random()
                                 LIMIT 1
                                 FOR UPDATE SKIP LOCKED)
                    RETURNING ref :: bytea, data :: bytea
                   |] ::
        Hasql.Statement (UUID, Text, UUID, Int32, Vector ByteString) (Maybe (ByteString, ByteString))
    )
