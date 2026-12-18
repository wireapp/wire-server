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

module Test.Migration.ScimStores (testScimStoresMigration) where

import API.Common
import API.Spar
import Control.Monad.Codensity
import Control.Monad.Reader
import SetupHelpers (createTeam, randomScimUserWithEmail)
import Test.Migration.Util (waitForMigration)
import Testlib.Prelude
import Testlib.ResourcePool

-- | Migrate spar's @scim external id@ store from Cassandra to PostgreSQL.
--
-- A SCIM user (keyed by an external id) is created while Cassandra is the
-- source of truth. The background worker then backfills the store into
-- PostgreSQL, and after the cutover the SCIM user is still resolvable via its
-- external id and can be deleted. SCIM tokens stay in Cassandra throughout.
testScimStoresMigration :: (HasCallStack) => App ()
testScimStoresMigration = do
  resourcePool <- asks (.resourcePool)
  runCodensity (acquireResources 1 resourcePool) $ \[backend] -> do
    let domain = backend.berDomain

    -- Cassandra: create a team, a scim token and a scim user; the user must resolve.
    (bearer, scid, externalId) <- runCodensity (startDynamicBackend backend (conf "cassandra" False)) $ \_ -> do
      (owner, _tid, _) <- createTeam domain 1
      bearer <- createScimToken owner def >>= getJSON 200 >>= (%. "token") >>= asString
      externalId <- randomExternalId
      scimUser <- randomScimUserWithEmail externalId =<< randomEmail
      scid <- createScimUser domain bearer scimUser >>= getJSON 201 >>= (%. "id") >>= asString
      assertSuccess =<< findUsersByExternalId domain bearer externalId
      pure (bearer, scid, externalId)

    -- migration-to-postgresql with the worker running: backfill the store and
    -- confirm the mapping is still served (reads remain on Cassandra here).
    runCodensity (startDynamicBackend backend (conf "migration-to-postgresql" True)) $ \_ -> do
      waitForMigration domain externalIdsCounterName
      found <- findUsersByExternalId domain bearer externalId >>= getJSON 200
      foundByExtId <- found %. "Resources" >>= asList >>= assertOne
      (foundByExtId %. "id") `shouldMatch` scid

    -- PostgreSQL only: the external-id mapping must be served from PostgreSQL,
    -- and writes must work.
    runCodensity (startDynamicBackend backend (conf "postgresql" False)) $ \_ -> do
      found <- findUsersByExternalId domain bearer externalId >>= getJSON 200
      foundByExtId <- found %. "Resources" >>= asList >>= assertOne
      (foundByExtId %. "id") `shouldMatch` scid
      assertSuccess =<< deleteScimUser domain bearer scid
      -- the deleted user must no longer be served by the SCIM user listing
      deleted <- findUsersByExternalId domain bearer externalId >>= getJSON 200
      (deleted %. "Resources" >>= asList) `shouldMatch` ([] :: [Value])
  where
    conf :: String -> Bool -> ServiceOverrides
    conf db runMigration =
      def
        { sparCfg = setField "postgresMigration.scimExternalIds" db,
          backgroundWorkerCfg =
            setField "postgresMigration.scimExternalIds" db
              >=> setField "migrateScimExternalIds" runMigration
        }

    externalIdsCounterName :: String
    externalIdsCounterName = "^wire_scim_external_ids_migration_finished"
