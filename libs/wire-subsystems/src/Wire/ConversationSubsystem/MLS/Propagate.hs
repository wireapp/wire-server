-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2022 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.ConversationSubsystem.MLS.Propagate where

import Control.Comonad
import Data.Id
import Data.Json.Util
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map qualified as Map
import Data.Qualified
import Data.Set qualified as Set
import Imports
import Network.AMQP qualified as Q
import Polysemy
import Polysemy.Error
import Polysemy.TinyLog hiding (trace)
import Wire.API.Event.Conversation
import Wire.API.Federation.API
import Wire.API.Federation.API.Galley
import Wire.API.Federation.Error
import Wire.API.MLS.Credential
import Wire.API.MLS.Message
import Wire.API.MLS.Serialisation
import Wire.API.MLS.SubConversation
import Wire.API.Message
import Wire.API.Push.V2 (RecipientClients (..))
import Wire.BackendNotificationQueueAccess
import Wire.CallGuestStore (CallGuestStore)
import Wire.ConversationStore.MLS.Types
import Wire.ConversationSubsystem.MLS.CallGuests (callGuestRecipients)
import Wire.ExternalAccess
import Wire.NotificationSubsystem
import Wire.Sem.Now (Now)
import Wire.Sem.Now qualified as Now
import Wire.StoredConversation

-- | Propagate a message.
-- The message will not be propagated to the sender client if provided. This is
-- a requirement from Core Crypto and the clients. Messages of a subconversation
-- also reach its active call guests (see "Wire.ConversationSubsystem.MLS.CallGuests").
propagateMessage ::
  ( Member BackendNotificationQueueAccess r,
    Member (Error FederationError) r,
    Member ExternalAccess r,
    Member Now r,
    Member TinyLog r,
    Member NotificationSubsystem r,
    Member CallGuestStore r
  ) =>
  Qualified UserId ->
  Maybe ClientId ->
  Local ConvOrSubConv ->
  Maybe ConnId ->
  RawMLS Message ->
  ClientMap a ->
  Sem r UTCTimeMillis
propagateMessage qusr mSenderClient lConvOrSub con msg cm = do
  propagateMLSData qusr mSenderClient lConvOrSub con (EdMLSMessage msg.raw) defMessageMetadata msg.raw cm

-- | Propagate a transient MLS message to connected clients without storing it.
propagateTransientMessage ::
  ( Member BackendNotificationQueueAccess r,
    Member (Error FederationError) r,
    Member ExternalAccess r,
    Member Now r,
    Member TinyLog r,
    Member NotificationSubsystem r,
    Member CallGuestStore r
  ) =>
  Qualified UserId ->
  Maybe ClientId ->
  Local ConvOrSubConv ->
  Maybe ConnId ->
  ByteString ->
  ClientMap a ->
  Sem r UTCTimeMillis
propagateTransientMessage qusr mSenderClient lConvOrSub con bytes cm =
  propagateMLSData qusr mSenderClient lConvOrSub con (EdMLSTransientMessage bytes) (defMessageMetadata {mmTransient = True}) bytes cm

propagateMLSData ::
  ( Member BackendNotificationQueueAccess r,
    Member (Error FederationError) r,
    Member ExternalAccess r,
    Member Now r,
    Member TinyLog r,
    Member NotificationSubsystem r,
    Member CallGuestStore r
  ) =>
  Qualified UserId ->
  Maybe ClientId ->
  Local ConvOrSubConv ->
  Maybe ConnId ->
  EventData ->
  MessageMetadata ->
  ByteString ->
  ClientMap a ->
  Sem r UTCTimeMillis
propagateMLSData qusr mSenderClient lConvOrSub con eventData metadata rawMessage cm = do
  now <- Now.get
  let mlsConv = (.conv) <$> lConvOrSub
      lmems = mcLocalMembers . tUnqualified $ mlsConv
      rmems = mcRemoteMembers . tUnqualified $ mlsConv
      botMap = Map.fromList $ do
        m <- lmems
        b <- maybeToList $ newBotMember m
        pure (m.id_, b)
      mm = metadata
  let qt =
        tUntagged lConvOrSub <&> \case
          Conv c -> (mcId c, Nothing)
          SubConv c s -> (mcId c, Just (scSubConvId s))
      qcnv = fst <$> qt
      sconv = snd (qUnqualified qt)
      e =
        Event
          { evtConv = qcnv,
            evtSubConv = sconv,
            evtFrom = EventFromUser qusr,
            evtTime = now,
            evtTeam = Nothing,
            evtData = eventData
          }

  guests <- callGuestRecipients (tUnqualified lConvOrSub)
  let localUsers = Set.toList (Set.fromList (map (.id_) lmems <> guests))
  runMessagePush lConvOrSub (Just qcnv) $
    newMessagePush botMap con mm (localUsers >>= toList . localUserRecipient mlsConv) e

  -- send to remotes
  void $
    enqueueNotificationsConcurrently Q.Persistent (map remoteMemberQualify rmems) $
      \rs -> do
        let remoteMessage =
              RemoteMLSMessage
                { time = now,
                  sender = qusr,
                  metadata = mm,
                  conversation = qUnqualified qcnv,
                  subConversation = sconv,
                  recipients =
                    Map.fromList $
                      tUnqualified rs
                        >>= toList . remoteMemberMLSClients,
                  message = Base64ByteString rawMessage
                }
        if mm.mmTransient
          then sendBundle =<< makeMLSTransientMessageBundle (RemoteMLSTransientMessage remoteMessage)
          else fedQueueClient @'OnMLSMessageSentTag remoteMessage
  pure $ toUTCTimeMillis now
  where
    cmWithoutSender = maybe cm (flip cmRemoveClient cm . mkClientIdentity qusr) mSenderClient

    localUserRecipient :: Local x -> UserId -> Maybe Recipient
    localUserRecipient loc localUserId = do
      let localUserQId = tUntagged (qualifyAs loc localUserId)
      clients <- nonEmpty $ cmLookupClients localUserQId cmWithoutSender
      pure $ Recipient localUserId (RecipientClientsSome clients)

    remoteMemberMLSClients :: RemoteMember -> Maybe (UserId, NonEmpty ClientId)
    remoteMemberMLSClients rm = do
      let remoteUserQId = tUntagged rm.id_
          remoteUserId = qUnqualified remoteUserQId
      clients <- nonEmpty $ cmLookupClients remoteUserQId cmWithoutSender
      pure (remoteUserId, clients)
