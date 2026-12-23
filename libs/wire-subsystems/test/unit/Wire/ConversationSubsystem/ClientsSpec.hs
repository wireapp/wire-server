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

module Wire.ConversationSubsystem.ClientsSpec (spec) where

import Data.Domain (Domain (..))
import Data.Id (ClientId (..), Id (..), UserId)
import Data.Qualified (Local, toLocalUnsafe, toRemoteUnsafe)
import Data.Text qualified as Text
import Data.UUID qualified as UUID
import Galley.Types.Error (InternalError)
import Imports
import Polysemy (InterpreterFor, Member, interpret, interpretH, run)
import Polysemy.Error (runError)
import Polysemy.Input (runInputConst)
import Polysemy.State (State, get, modify, runState)
import Test.Hspec
import Wire.API.Conversation.Config (ConversationSubsystemConfig (..))
import Wire.API.Federation.Error (FederationError)
import Wire.API.MLS.Keys (MLSKeysByPurpose, MLSPrivateKeys)
import Wire.API.Team.FeatureFlags (FeatureDefaults (FeatureLegalHoldDisabledByDefault))
import Wire.BackendNotificationQueueAccess (BackendNotificationQueueAccess (..))
import Wire.ConversationStore (ConversationStore (..))
import Wire.ConversationSubsystem.Clients (rmClient)
import Wire.ExternalAccess (ExternalAccess)
import Wire.MockInterpreters.CallGuestStore (runInMemoryCallGuestStore)
import Wire.MockInterpreters.TinyLog (noopLogger)
import Wire.NotificationSubsystem (NotificationSubsystem)
import Wire.PostgresMigrationOpts (StorageLocation (..), migrationToPostgresqlUnsupported)
import Wire.ProposalStore (ProposalStore)
import Wire.Sem.Now (Now)
import Wire.Sem.Paging.Cassandra (ResultSet (..), ResultSetType (..))
import Wire.Sem.Random (Random)
import Wire.UserClientIndexStore (UserClientIndexStore (..))

data RmClientTrace = RmClientTrace
  { queriedConversations :: Bool,
    deletedClients :: [(UserId, ClientId)],
    remoteRemovals :: Int
  }
  deriving stock (Eq, Show)

runRmClientTest ::
  Bool ->
  UserId ->
  ClientId ->
  (RmClientTrace, Either InternalError (Either FederationError ()))
runRmClientTest shouldRemove uid cid =
  run
    . runState RmClientTrace {queriedConversations = False, deletedClients = [], remoteRemovals = 0}
    . runError @InternalError
    . runError @FederationError
    . runInputConst @(Local ()) (toLocalUnsafe (Domain "wire.com") ())
    . runInputConst @(Maybe (MLSKeysByPurpose MLSPrivateKeys)) Nothing
    . runInputConst @ConversationSubsystemConfig testConfig
    . noopLogger
    . interpretUserClientIndexStoreMock shouldRemove
    . interpretConversationStoreMock
    . interpretUnused @ExternalAccess "ExternalAccess"
    . interpretBackendNotificationQueueMock
    . interpretUnused @NotificationSubsystem "NotificationSubsystem"
    . interpretUnused @Now "Now"
    . interpretUnused @ProposalStore "ProposalStore"
    . interpretUnused @Random "Random"
    . runInMemoryCallGuestStore mempty
    $ replicateM_ 2 (rmClient uid cid)
  where
    testConfig :: ConversationSubsystemConfig
    testConfig =
      ConversationSubsystemConfig
        { mlsKeys = Nothing,
          federationProtocols = Nothing,
          legalholdDefaults = FeatureLegalHoldDisabledByDefault,
          maxConvSize = 128,
          listClientsUsingBrig = False
        }

    interpretUserClientIndexStoreMock ::
      (Member (State RmClientTrace) r) =>
      Bool ->
      InterpreterFor UserClientIndexStore r
    interpretUserClientIndexStoreMock removeFlag = interpret $ \case
      ShouldRemoveClient u c -> do
        trace <- get
        pure (removeFlag && (u, c) `notElem` trace.deletedClients)
      GetClients _ -> error "unexpected client listing during removal"
      DeleteClient u c ->
        modify (\t -> t {deletedClients = t.deletedClients <> [(u, c)]})
      CreateClient _ _ -> pure ()
      DeleteClients _ -> pure ()

    interpretConversationStoreMock ::
      (Member (State RmClientTrace) r) =>
      InterpreterFor ConversationStore r
    interpretConversationStoreMock = interpret $ \case
      GetLocalConversationIds {} -> do
        modify (\t -> t {queriedConversations = True})
        pure ResultSet {resultSetResult = [], resultSetType = ResultSetComplete}
      GetRemoteConversationIds {} -> do
        modify (\t -> t {queriedConversations = True})
        let remoteConv = toRemoteUnsafe (Domain "remote.example") (Id (UUID.fromWords 2 0 0 0))
        pure ResultSet {resultSetResult = [remoteConv], resultSetType = ResultSetComplete}
      _ -> error "unexpected ConversationStore call in ClientsSpec"

    interpretBackendNotificationQueueMock ::
      (Member (State RmClientTrace) r) =>
      InterpreterFor BackendNotificationQueueAccess r
    interpretBackendNotificationQueueMock = interpret $ \case
      EnqueueNotification {} -> do
        modify (\t -> t {remoteRemovals = t.remoteRemovals + 1})
        pure (Right (error "queued action result is ignored"))
      _ -> error "unexpected federation notification in ClientsSpec"

    interpretUnused :: forall e r. String -> InterpreterFor e r
    interpretUnused name = interpretH $ \_ ->
      error ("unexpected " <> name <> " call in ClientsSpec")

uid1 :: UserId
uid1 = Id (UUID.fromWords 1 0 0 0)

cid1 :: ClientId
cid1 = ClientId 42

expectSuccess :: Either InternalError (Either FederationError ()) -> Expectation
expectSuccess = \case
  Right (Right ()) -> pure ()
  Left err -> expectationFailure ("unexpected InternalError: " <> show err)
  Right (Left err) -> expectationFailure ("unexpected FederationError: " <> show err)

spec :: Spec
spec = do
  describe "rmClient" $ do
    it "queues a remote removal once when replaying a completed client removal" $ do
      let (trace, res) = runRmClientTest True uid1 cid1
      expectSuccess res
      trace
        `shouldBe` RmClientTrace
          { queriedConversations = True,
            deletedClients = [(uid1, cid1)],
            remoteRemovals = 1
          }

    it "short-circuits without querying conversations or invoking DeleteClient when ShouldRemoveClient returns False" $ do
      let (trace, res) = runRmClientTest False uid1 cid1
      expectSuccess res
      trace
        `shouldBe` RmClientTrace
          { queriedConversations = False,
            deletedClients = [],
            remoteRemovals = 0
          }

  describe "migrationToPostgresqlUnsupported for galley and background-worker clients" $ do
    for_
      [ "galley.yaml: postgresMigration.clients",
        "background-worker.yaml: postgresMigration.clients"
      ]
      $ \key -> do
        it ("rejects MigrationToPostgresql for " <> Text.unpack key) $
          case migrationToPostgresqlUnsupported key MigrationToPostgresql of
            Right () -> expectationFailure "expected Left error for MigrationToPostgresql"
            Left err -> err `shouldSatisfy` (Text.unpack key `isInfixOf`)

        it ("accepts CassandraStorage for " <> Text.unpack key) $
          migrationToPostgresqlUnsupported key CassandraStorage `shouldBe` Right ()

        it ("accepts PostgresqlStorage for " <> Text.unpack key) $
          migrationToPostgresqlUnsupported key PostgresqlStorage `shouldBe` Right ()
