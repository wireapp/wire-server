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

module Wire.ConversationSubsystem.CallGuestsSpec (spec) where

import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KM
import Data.Default (def)
import Data.Domain (Domain (..))
import Data.Id
import Data.LegalHold (UserLegalHoldStatus (..))
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Data.Time.Clock
import Data.UUID qualified as UUID
import Imports
import Polysemy
import Polysemy.Error
import Polysemy.Input
import Polysemy.State
import Polysemy.TinyLog (TinyLog)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (chooseInt, forAll)
import Wire.API.Connection (Relation (Accepted, Blocked))
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.CallGuest
import Wire.API.Conversation.Config (ConversationSubsystemConfig (..))
import Wire.API.Conversation.Protocol
import Wire.API.Error.Galley (GalleyError (..))
import Wire.API.Federation.Error (FederationError)
import Wire.API.MLS.CipherSuite
import Wire.API.MLS.Credential
import Wire.API.MLS.SubConversation
import Wire.API.Routes.Internal.Brig.Connection (ConnectionStatus (..))
import Wire.API.Team.Feature
import Wire.API.Team.Member (mkTeamMember)
import Wire.API.Team.Permission (fullPermissions)
import Wire.BackendNotificationQueueAccess (BackendNotificationQueueAccess)
import Wire.BrigAPIAccess (BrigAPIAccess (..))
import Wire.CallGuestStore
import Wire.ConversationStore (ConversationStore (..))
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.CallGuests
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError, cseToGalleyError)
import Wire.ExternalAccess (ExternalAccess (..))
import Wire.FeaturesConfigSubsystem (FeaturesConfigSubsystem (..))
import Wire.MockInterpreters.CallGuestStore (CallGuestStoreState, inMemoryCallGuestStoreInterpreter)
import Wire.MockInterpreters.NotificationSubsystem (inMemoryNotificationSubsystemInterpreter)
import Wire.MockInterpreters.Now (defaultTime, interpretNowConst)
import Wire.MockInterpreters.TinyLog (noopLogger)
import Wire.NotificationSubsystem (NotificationSubsystem, Push (..), Recipient (..))
import Wire.ProposalStore (ProposalStore)
import Wire.Sem.Now (Now)
import Wire.Sem.Random (Random)
import Wire.StoredConversation
import Wire.TeamCollaboratorsSubsystem (TeamCollaboratorsSubsystem (..))
import Wire.TeamStore (TeamStore (..))
import Wire.TeamSubsystem (TeamSubsystem (..))

spec :: Spec
spec = describe "ConversationSubsystem.CallGuests" $ do
  describe "addCallGuests" $ do
    it "rejects the invitation when call invitations are disabled" $
      runAdd (defaultWorld {callInvitationsStatus = FeatureStatusDisabled}) alice [charlie]
        `shouldFailWith` CallInvitationsDisabled

    it "rejects the invitation when call invitations are disabled for the other member" $
      runAdd (defaultWorld {peerCallInvitationsStatus = FeatureStatusDisabled}) alice [charlie]
        `shouldFailWith` CallInvitationsDisabled

    it "rejects the invitation when conference calling is disabled" $
      runAdd (defaultWorld {conferenceCallingStatus = FeatureStatusDisabled}) alice [charlie]
        `shouldFailWith` CallInvitationsDisabled

    it "only accepts the conference subconversation" $
      runWorld defaultWorld (addCallGuests alice (qualified one2OneId) (SubConvId "other") (request [charlie]))
        `shouldFailWith` InvalidCallGuestOperation

    it "only accepts 1:1 conversations" $
      runWorld defaultWorld (addCallGuests alice (qualified groupConvId) conferenceSubConvId (request [charlie]))
        `shouldFailWith` InvalidCallGuestOperation

    it "only accepts local conversations" $
      runWorld
        defaultWorld
        (addCallGuests alice (Qualified (tUnqualified one2OneId) remoteDomain) conferenceSubConvId (request [charlie]))
        `shouldFailWith` InvalidCallGuestOperation

    it "rejects an empty invitation" $
      runAdd defaultWorld alice []
        `shouldFailWith` InvalidCallGuestOperation

    prop "rejects an invitation larger than the maximum guest bound" $
      forAll (chooseInt (snd callInvitationsMaxGuestsBound + 1, snd callInvitationsMaxGuestsBound + 5)) $ \n ->
        runAdd defaultWorld alice [mkUser (100 + fromIntegral i) | i <- [1 .. n]]
          `shouldFailWith` InvalidCallGuestOperation

    it "rejects an inviter who is not a member" $
      runAdd defaultWorld dave [charlie]
        `shouldFailWith` ConvAccessDenied

    it "rejects invitees who are neither connected nor in the inviter's team" $
      runAdd defaultWorld alice [dave]
        `shouldFailWith` NotConnected

    it "accepts invitees connected to the inviter" $
      runAdd defaultWorld alice [erin] `shouldSucceedWith` \_ -> pure ()

    it "rejects invitees blocked by the other member" $
      runAdd defaultWorld alice [frank]
        `shouldFailWith` NotConnected

    it "rejects members of the conversation" $
      runAdd defaultWorld alice [bob]
        `shouldFailWith` InvalidCallGuestOperation

    it "rejects remote invitees" $
      runWorld
        defaultWorld
        (addCallGuests alice (qualified one2OneId) conferenceSubConvId (AddCallGuestsRequest [Qualified (tUnqualified charlie) remoteDomain]))
        `shouldFailWith` InvalidCallGuestOperation

    it "extends the invitation of an active guest without counting them twice" $ do
      let world = defaultWorld {guestCap = 1, initialGuests = storedGuests [activeGuest charlie]}
      runAdd world alice [charlie] `shouldSucceedWith` \outcome -> do
        list <- either (const (expectationFailure "expected success" $> CallGuestList [])) pure outcome.result
        map (.qualifiedId) list.guests `shouldBe` [tUntagged charlie]
        let stored = Map.findWithDefault mempty (tUnqualified one2OneId, conferenceSubConvId) outcome.finalGuests
        fmap (.expiresAt) (Map.lookup (tUnqualified charlie) stored)
          `shouldBe` Just (addUTCTime (2 * 60 * 60) defaultTime)

    it "enforces the maximum number of guests" $
      runAdd (defaultWorld {guestCap = 1, initialGuests = storedGuests [activeGuest charlie]}) alice [erin]
        `shouldFailWith` TooManyCallGuests

    it "applies the smaller guest cap of the other member" $
      runAdd (defaultWorld {peerGuestCap = 1, initialGuests = storedGuests [activeGuest charlie]}) alice [erin]
        `shouldFailWith` TooManyCallGuests

    it "stores the guests with a 2h expiry and returns all active guests" $ do
      let world = defaultWorld {initialGuests = storedGuests [activeGuest erin]}
      runAdd world alice [charlie, charlie] `shouldSucceedWith` \outcome -> do
        list <- either (const (expectationFailure "expected success" $> CallGuestList [])) pure outcome.result
        map (.qualifiedId) list.guests `shouldMatchList` map tUntagged [erin, charlie]
        let stored = Map.findWithDefault mempty (tUnqualified one2OneId, conferenceSubConvId) outcome.finalGuests
        fmap (.expiresAt) (Map.lookup (tUnqualified charlie) stored)
          `shouldBe` Just (addUTCTime (2 * 60 * 60) defaultTime)
        fmap (.inviter) (Map.lookup (tUnqualified charlie) stored) `shouldBe` Just (tUntagged alice)

    it "notifies the members and all active guests" $ do
      let world = defaultWorld {initialGuests = storedGuests [activeGuest erin]}
      runAdd world alice [charlie] `shouldSucceedWith` \outcome -> do
        push <- singlePush outcome
        eventType push `shouldBe` Just "conversation.call-guest-add"
        recipientUsers push `shouldBe` Set.fromList (map tUnqualified [alice, bob, erin, charlie])

    it "treats expired guests as absent" $ do
      let world = defaultWorld {guestCap = 1, initialGuests = storedGuests [expiredGuest charlie, expiredGuest erin]}
      runAdd world alice [charlie] `shouldSucceedWith` \outcome -> do
        list <- either (const (expectationFailure "expected success" $> CallGuestList [])) pure outcome.result
        map (.qualifiedId) list.guests `shouldBe` [tUntagged charlie]
        let stored = Map.findWithDefault mempty (tUnqualified one2OneId, conferenceSubConvId) outcome.finalGuests
        fmap (.expiresAt) (Map.lookup (tUnqualified charlie) stored)
          `shouldBe` Just (addUTCTime (2 * 60 * 60) defaultTime)
        guestUsers outcome `shouldBe` Set.fromList [tUnqualified charlie]
        push <- singlePush outcome
        recipientUsers push `shouldBe` Set.fromList (map tUnqualified [alice, bob, charlie])

    it "keeps expired guests whose clients are still in the call" $ do
      let world =
            defaultWorld
              { initialGuests = storedGuests [expiredGuest charlie],
                subConvs = Map.singleton (tUnqualified one2OneId, conferenceSubConvId) conferenceSubConv
              }
      runAdd world alice [erin] `shouldSucceedWith` \outcome -> do
        list <- either (const (expectationFailure "expected success" $> CallGuestList [])) pure outcome.result
        map (.qualifiedId) list.guests `shouldBe` [tUntagged erin]
        guestUsers outcome `shouldBe` Set.fromList (map tUnqualified [charlie, erin])

  describe "getCallGuestList" $ do
    let world = defaultWorld {initialGuests = storedGuests [activeGuest charlie, expiredGuest erin]}
    it "lists the active guests for members" $
      runWorld world (getCallGuestList alice (qualified one2OneId) conferenceSubConvId)
        `shouldSucceedWith` \outcome ->
          either (const Nothing) (Just . map (.qualifiedId) . (.guests)) outcome.result `shouldBe` Just [tUntagged charlie]

    it "lists the active guests for active guests" $
      runWorld world (getCallGuestList charlie (qualified one2OneId) conferenceSubConvId)
        `shouldSucceedWith` \_ -> pure ()

    it "rejects expired guests and strangers" $ do
      runWorld world (getCallGuestList erin (qualified one2OneId) conferenceSubConvId)
        `shouldFailWith` ConvAccessDenied
      runWorld world (getCallGuestList dave (qualified one2OneId) conferenceSubConvId)
        `shouldFailWith` ConvAccessDenied

  describe "removeCallGuest" $ do
    let world =
          defaultWorld
            { initialGuests = storedGuests [activeGuest charlie, activeGuest erin],
              subConvs = Map.singleton (tUnqualified one2OneId, conferenceSubConvId) conferenceSubConv
            }
    it "lets a member remove a guest, notifies everyone and removes the guest's clients" $
      runRemove world alice charlie `shouldSucceedWith` \outcome -> do
        guestUsers outcome `shouldBe` Set.fromList [tUnqualified erin]
        push <- singlePush outcome
        eventType push `shouldBe` Just "conversation.call-guest-remove"
        recipientUsers push `shouldBe` Set.fromList (map tUnqualified [alice, bob, charlie, erin])
        outcome.plannedRemovals `shouldBe` [charlieClient]

    it "lets a guest remove themself" $
      runRemove world charlie charlie `shouldSucceedWith` \outcome ->
        guestUsers outcome `shouldBe` Set.fromList [tUnqualified erin]

    it "lets a member remove an expired guest" $
      runRemove (world {initialGuests = storedGuests [expiredGuest charlie]}) alice charlie
        `shouldSucceedWith` \outcome -> guestUsers outcome `shouldBe` mempty

    it "rejects a guest removing another guest" $
      runRemove world erin charlie `shouldFailWith` ConvAccessDenied

    it "rejects a stranger" $
      runRemove world dave charlie `shouldFailWith` ConvAccessDenied

    it "rejects removing a user who is not a guest" $
      runRemove world alice dave `shouldFailWith` InvalidCallGuestOperation

    it "does not remove anything after a failed removal" $
      runRemove world dave charlie `shouldFailWithState` \outcome -> do
        guestUsers outcome `shouldBe` Set.fromList (map tUnqualified [charlie, erin])
        outcome.pushes `shouldBe` []
        outcome.plannedRemovals `shouldBe` []

  describe "removeCallGuestFromAllCalls" $ do
    it "removes a deleted guest from its calls, with its clients, and notifies the others" $ do
      let world =
            defaultWorld
              { initialGuests = storedGuests [expiredGuest charlie, activeGuest erin],
                subConvs = Map.singleton (tUnqualified one2OneId, conferenceSubConvId) conferenceSubConv
              }
      runWorld world (removeCallGuestFromAllCalls charlie) `shouldSucceedWith` \outcome -> do
        guestUsers outcome `shouldBe` Set.fromList [tUnqualified erin]
        outcome.plannedRemovals `shouldBe` [charlieClient]
        push <- singlePush outcome
        eventType push `shouldBe` Just "conversation.call-guest-remove"
        recipientUsers push `shouldBe` Set.fromList (map tUnqualified [alice, bob, erin])

    it "does nothing for a user who is no guest" $
      runWorld defaultWorld (removeCallGuestFromAllCalls dave) `shouldSucceedWith` \outcome ->
        outcome.pushes `shouldBe` []

--------------------------------------------------------------------------------
-- Running

-- | The state of the backend in a test.
data World = World
  { callInvitationsStatus :: FeatureStatus,
    -- | The status of call invitations for Bob, the other member.
    peerCallInvitationsStatus :: FeatureStatus,
    conferenceCallingStatus :: FeatureStatus,
    guestCap :: Int,
    -- | The guest cap of call invitations for Bob.
    peerGuestCap :: Int,
    initialGuests :: CallGuestStoreState,
    subConvs :: Map (ConvId, SubConvId) SubConversation
  }

data Outcome a = Outcome
  { result :: Either ConversationSubsystemError a,
    finalGuests :: CallGuestStoreState,
    pushes :: [Push],
    plannedRemovals :: [ClientIdentity]
  }

type CallGuestEffects =
  '[ CallGuestStore,
     ConversationStore,
     TeamSubsystem,
     TeamStore,
     TeamCollaboratorsSubsystem,
     BrigAPIAccess,
     FeaturesConfigSubsystem,
     Now,
     NotificationSubsystem,
     ExternalAccess,
     BackendNotificationQueueAccess,
     ProposalStore,
     Random,
     TinyLog,
     Input ConversationSubsystemConfig,
     Error FederationError,
     Error ConversationSubsystemError,
     State [ClientIdentity],
     State [Push],
     State CallGuestStoreState
   ]

runWorld :: World -> Sem CallGuestEffects a -> Outcome a
runWorld world action =
  let (finalGuests, (pushes, (plannedRemovals, res))) =
        run
          . runState world.initialGuests
          . runState []
          . runState []
          . runError @ConversationSubsystemError
          . runError @FederationError
          . runInputConst subsystemConfig
          . noopLogger
          . unused @Random "Random"
          . unused @ProposalStore "ProposalStore"
          . unused @BackendNotificationQueueAccess "BackendNotificationQueueAccess"
          . interpretExternalAccess
          . inMemoryNotificationSubsystemInterpreter
          . interpretNowConst defaultTime
          . interpretFeatures world
          . interpretBrig
          . interpretTeamCollaborators
          . interpretTeamStore
          . interpretTeamSubsystem
          . interpretConversationStore world
          . inMemoryCallGuestStoreInterpreter
          $ action
   in Outcome
        { result = either (error . ("unexpected federation error: " <>) . show) id <$> res,
          finalGuests,
          pushes,
          plannedRemovals
        }

runAdd :: World -> Local UserId -> [Local UserId] -> Outcome CallGuestList
runAdd world inviter invitees =
  runWorld world $
    addCallGuests inviter (qualified one2OneId) conferenceSubConvId (request invitees)

runRemove :: World -> Local UserId -> Local UserId -> Outcome ()
runRemove world remover target =
  runWorld world $
    removeCallGuest remover (qualified one2OneId) conferenceSubConvId (tUntagged target)

request :: [Local UserId] -> AddCallGuestsRequest
request = AddCallGuestsRequest . map tUntagged

shouldFailWith :: (HasCallStack) => Outcome a -> GalleyError -> Expectation
shouldFailWith outcome expected = case outcome.result of
  Left err -> cseToGalleyError err `shouldBe` Just expected
  Right _ -> expectationFailure ("expected " <> show expected <> ", got success")

shouldFailWithState :: (HasCallStack) => Outcome a -> (Outcome a -> Expectation) -> Expectation
shouldFailWithState outcome check = case outcome.result of
  Left _ -> check outcome
  Right _ -> expectationFailure "expected a failure, got success"

shouldSucceedWith :: (HasCallStack) => Outcome a -> (Outcome a -> Expectation) -> Expectation
shouldSucceedWith outcome check = case outcome.result of
  Left err -> expectationFailure ("expected success, got " <> show (cseToGalleyError err))
  Right _ -> check outcome

singlePush :: Outcome a -> IO Push
singlePush outcome = case outcome.pushes of
  [push] -> pure push
  pushes -> fail ("expected exactly one push, got " <> show (length pushes))

eventType :: Push -> Maybe A.Value
eventType push = KM.lookup "type" push.json

recipientUsers :: Push -> Set UserId
recipientUsers push = Set.fromList (map (.recipientUserId) push.recipients)

guestUsers :: Outcome a -> Set UserId
guestUsers outcome =
  Map.keysSet (Map.findWithDefault mempty (tUnqualified one2OneId, conferenceSubConvId) outcome.finalGuests)

--------------------------------------------------------------------------------
-- Interpreters

unused :: forall e r. String -> InterpreterFor e r
unused name = interpretH $ \_ -> error ("unexpected call to " <> name)

subsystemConfig :: ConversationSubsystemConfig
subsystemConfig =
  ConversationSubsystemConfig
    { mlsKeys = Nothing,
      federationProtocols = Nothing,
      legalholdDefaults = def,
      maxConvSize = 128,
      listClientsUsingBrig = False
    }

interpretConversationStore ::
  (Member (State [ClientIdentity]) r) =>
  World ->
  InterpreterFor ConversationStore r
interpretConversationStore world = interpret $ \case
  GetConversation cid -> pure (Map.lookup cid conversations)
  GetSubConversation cid sub -> pure (Map.lookup (cid, sub) world.subConvs)
  LookupMLSClientLeafIndices _ -> pure (mempty, mempty)
  PlanClientRemoval _ clients -> modify (<> toList clients)
  _ -> error "unexpected ConversationStore call"

interpretTeamSubsystem :: InterpreterFor TeamSubsystem r
interpretTeamSubsystem = interpret $ \case
  InternalSelectTeamMembers tid uids ->
    pure
      [ mkTeamMember uid fullPermissions Nothing UserLegalHoldDisabled
      | uid <- uids,
        Map.lookup uid userTeams == Just tid
      ]
  InternalGetTeamMember _ _ -> pure Nothing
  _ -> error "unexpected TeamSubsystem call"

interpretTeamStore :: InterpreterFor TeamStore r
interpretTeamStore = interpret $ \case
  GetUserTeams uid -> pure (toList (Map.lookup uid userTeams))
  _ -> error "unexpected TeamStore call"

interpretTeamCollaborators :: InterpreterFor TeamCollaboratorsSubsystem r
interpretTeamCollaborators = interpret $ \case
  InternalGetTeamCollaborations _ -> pure []
  InternalGetTeamCollaboratorsWithIds _ _ -> pure []
  _ -> error "unexpected TeamCollaboratorsSubsystem call"

interpretBrig :: InterpreterFor BrigAPIAccess r
interpretBrig = interpret $ \case
  GetConnectionsUnqualified froms mtos mrel ->
    pure
      [ ConnectionStatus {csFrom = f, csTo = t, csStatus = rel}
      | f <- froms,
        t <- fromMaybe [] mtos,
        rel <- toList (relation f t),
        maybe True (== rel) mrel
      ]
  _ -> error "unexpected BrigAPIAccess call"

interpretFeatures :: World -> InterpreterFor FeaturesConfigSubsystem r
interpretFeatures world = interpret $ \case
  GetSingleFeatureForUser uid -> pure (npProject (features uid))
  _ -> error "unexpected FeaturesConfigSubsystem call"
  where
    features :: UserId -> AllTeamFeatures
    features uid =
      npUpdate @CallInvitationsConfig
        ( LockableFeature
            (if uid == tUnqualified bob then world.peerCallInvitationsStatus else world.callInvitationsStatus)
            LockStatusUnlocked
            (CallInvitationsConfig (if uid == tUnqualified bob then world.peerGuestCap else world.guestCap))
        )
        . npUpdate @ConferenceCallingConfig
          (LockableFeature world.conferenceCallingStatus LockStatusUnlocked def)
        $ def

interpretExternalAccess :: InterpreterFor ExternalAccess r
interpretExternalAccess = interpret $ \case
  Deliver _ -> pure []
  DeliverAsync _ -> pure ()
  DeliverAndDeleteAsync _ _ -> pure ()

--------------------------------------------------------------------------------
-- Fixtures

localDomain :: Domain
localDomain = Domain "example.com"

remoteDomain :: Domain
remoteDomain = Domain "remote.example.com"

mkId :: Word32 -> Id a
mkId n = Id (UUID.fromWords n 0 0 0)

mkUser :: Word32 -> Local UserId
mkUser = toLocalUnsafe localDomain . mkId

qualified :: Local a -> Qualified a
qualified = tUntagged

-- | Alice and Bob have a 1:1 conversation. Charlie is in Alice's team, Erin
-- is connected to Alice, Dave is a stranger, Frank is connected to Alice but
-- blocked by Bob.
alice, bob, charlie, dave, erin, frank :: Local UserId
alice = mkUser 1
bob = mkUser 2
charlie = mkUser 3
dave = mkUser 4
erin = mkUser 5
frank = mkUser 6

charlieClient :: ClientIdentity
charlieClient = mkClientIdentity (tUntagged charlie) (ClientId 3)

aliceClient :: ClientIdentity
aliceClient = mkClientIdentity (tUntagged alice) (ClientId 1)

-- | The relation between two users, the same in both directions.
relation :: UserId -> UserId -> Maybe Relation
relation u v
  | pair `Set.member` blocked = Just Blocked
  | pair `Set.member` connections = Just Accepted
  | otherwise = Nothing
  where
    pair = (min u v, max u v)

userTeams :: Map UserId TeamId
userTeams = Map.fromList [(tUnqualified alice, mkId 50), (tUnqualified charlie, mkId 50)]

-- | Unordered pairs, smaller id first.
connections :: Set (UserId, UserId)
connections =
  Set.fromList
    [ (tUnqualified alice, tUnqualified bob),
      (tUnqualified alice, tUnqualified erin),
      (tUnqualified alice, tUnqualified frank)
    ]

-- | Unordered pairs, smaller id first.
blocked :: Set (UserId, UserId)
blocked = Set.fromList [(tUnqualified bob, tUnqualified frank)]

one2OneId :: Local ConvId
one2OneId = toLocalUnsafe localDomain (mkId 10)

groupConvId :: Local ConvId
groupConvId = toLocalUnsafe localDomain (mkId 11)

conversations :: Map ConvId StoredConversation
conversations =
  Map.fromList
    [ (tUnqualified one2OneId, mkConv one2OneId One2OneConv),
      (tUnqualified groupConvId, mkConv groupConvId RegularConv)
    ]
  where
    mkConv lcnv ctype =
      StoredConversation
        { id_ = tUnqualified lcnv,
          localMembers = map (newMember . tUnqualified) [alice, bob],
          remoteMembers = [],
          metadata = (defConversationMetadata (Just (tUnqualified alice))) {cnvmType = ctype},
          protocol = ProtocolMLS (ConversationMLSData (GroupId "parent") Nothing)
        }

conferenceSubConv :: SubConversation
conferenceSubConv =
  SubConversation
    { scParentConvId = tUnqualified one2OneId,
      scSubConvId = conferenceSubConvId,
      scMLSData =
        ConversationMLSData
          (GroupId "conference")
          (Just (ActiveMLSConversationData (Epoch 1) defaultTime MLS_128_DHKEMX25519_AES128GCM_SHA256_Ed25519)),
      scMembers = cmSingleton aliceClient 0 <> cmSingleton charlieClient 1,
      scIndexMap = imFromList [(0, RegularClient aliceClient), (1, RegularClient charlieClient)]
    }

defaultWorld :: World
defaultWorld =
  World
    { callInvitationsStatus = FeatureStatusEnabled,
      peerCallInvitationsStatus = FeatureStatusEnabled,
      conferenceCallingStatus = FeatureStatusEnabled,
      guestCap = 3,
      peerGuestCap = 3,
      initialGuests = mempty,
      subConvs = mempty
    }

storedGuests :: [StoredCallGuest] -> CallGuestStoreState
storedGuests gs =
  Map.singleton
    (tUnqualified one2OneId, conferenceSubConvId)
    (Map.fromList [(g.user, g) | g <- gs])

activeGuest :: Local UserId -> StoredCallGuest
activeGuest u = guestExpiringAt u (addUTCTime 60 defaultTime)

expiredGuest :: Local UserId -> StoredCallGuest
expiredGuest u = guestExpiringAt u defaultTime

guestExpiringAt :: Local UserId -> UTCTime -> StoredCallGuest
guestExpiringAt u expiresAt =
  StoredCallGuest
    { user = tUnqualified u,
      inviter = tUntagged alice,
      createdAt = defaultTime,
      expiresAt
    }
