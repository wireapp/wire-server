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

module Wire.ConversationSubsystem.MLS.ParentConvSpec (spec) where

import Data.Bifunctor (first)
import Data.Domain (Domain (..))
import Data.Id
import Data.Map qualified as Map
import Data.Qualified
import Data.Time.Clock
import Data.UUID qualified as UUID
import Imports
import Polysemy
import Polysemy.Error
import Test.Hspec
import Wire.API.Conversation hiding (Member)
import Wire.API.Conversation.Protocol
import Wire.API.Error.Galley (GalleyError (..))
import Wire.API.MLS.SubConversation
import Wire.CallGuestStore
import Wire.ConversationStore (ConversationStore (..))
import Wire.ConversationSubsystem.Errors (ConversationSubsystemError, cseToGalleyError)
import Wire.ConversationSubsystem.MLS.Message (getMLSParentConv)
import Wire.MockInterpreters.CallGuestStore (CallGuestStoreState, runInMemoryCallGuestStore)
import Wire.MockInterpreters.Now (defaultTime, interpretNowConst)
import Wire.StoredConversation

spec :: Spec
spec = describe "ConversationSubsystem.MLS.Message.getMLSParentConv" $ do
  it "lets members of a stored 1:1 through" $
    run' Map.empty stored alice `shouldBe` Right ()

  it "lets active call guests of the conference call through" $
    run' (guests charlie (addUTCTime 60 defaultTime)) stored charlie `shouldBe` Right ()

  it "rejects expired call guests and strangers" $ do
    run' (guests charlie defaultTime) stored charlie `shouldBe` Left (Just ConvNotFound)
    run' Map.empty stored charlie `shouldBe` Left (Just ConvNotFound)

  it "rejects everybody when the 1:1 is not stored yet" $ do
    run' Map.empty Nothing alice `shouldBe` Left (Just ConvNotFound)
    run' Map.empty Nothing charlie `shouldBe` Left (Just ConvNotFound)
  where
    stored = Just one2One

run' :: CallGuestStoreState -> Maybe StoredConversation -> Local UserId -> Either (Maybe GalleyError) ()
run' guestState mconv lusr =
  first cseToGalleyError
    . run
    . runError @ConversationSubsystemError
    . interpretNowConst defaultTime
    . runInMemoryCallGuestStore guestState
    . interpretConversationStore mconv
    $ void (getMLSParentConv (tUntagged lusr) one2OneId conferenceSubConvId)

interpretConversationStore :: Maybe StoredConversation -> InterpreterFor ConversationStore r
interpretConversationStore mconv = interpret $ \case
  GetConversation cid -> pure (mfilter ((== cid) . (.id_)) mconv)
  LookupMLSClientLeafIndices _ -> pure (mempty, mempty)
  _ -> error "unexpected ConversationStore call"

localDomain :: Domain
localDomain = Domain "example.com"

mkId :: Word32 -> Id a
mkId n = Id (UUID.fromWords n 0 0 0)

alice, bob, charlie :: Local UserId
alice = toLocalUnsafe localDomain (mkId 1)
bob = toLocalUnsafe localDomain (mkId 2)
charlie = toLocalUnsafe localDomain (mkId 3)

one2OneId :: Local ConvId
one2OneId = toLocalUnsafe localDomain (mkId 10)

one2One :: StoredConversation
one2One =
  StoredConversation
    { id_ = tUnqualified one2OneId,
      localMembers = map (newMember . tUnqualified) [alice, bob],
      remoteMembers = [],
      metadata = (defConversationMetadata (Just (tUnqualified alice))) {cnvmType = One2OneConv},
      protocol = ProtocolMLS (ConversationMLSData (GroupId "parent") Nothing)
    }

guests :: Local UserId -> UTCTime -> CallGuestStoreState
guests u expiresAt =
  Map.singleton
    (tUnqualified one2OneId, conferenceSubConvId)
    ( Map.singleton
        (tUnqualified u)
        StoredCallGuest
          { user = tUnqualified u,
            inviter = tUntagged alice,
            createdAt = defaultTime,
            expiresAt
          }
    )
