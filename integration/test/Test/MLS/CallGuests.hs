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

module Test.MLS.CallGuests where

import API.Brig (putConnection)
import API.Galley
import API.GalleyInternal (setTeamFeatureLockStatus, setTeamFeatureStatus)
import Control.Monad.Codensity (Codensity (runCodensity))
import Control.Monad.Reader (asks)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as B64
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import MLS.Util
import SetupHelpers
import System.Environment (lookupEnv)
import System.Process (readProcess)
import Testlib.Prelude
import Testlib.ResourcePool (acquireResources)

-- | Members of an MLS 1:1 conversation invite a team colleague to the
-- conversation's conference call; the guest can see the guest list, fetch the
-- subconversation and join it, and is notified when invited and removed.
testCallGuests :: (HasCallStack) => App ()
testCallGuests = withCallInvitationsBackend 1 $ \dom -> do
  (alice, tid, [bob, charlie, dave]) <- createTeam dom 4
  [alice1, bob1, charlie1] <- traverse (createMLSClient def) [alice, bob, charlie]
  void $ uploadNewKeyPackage def bob1

  one2OneConv <- getMLSOne2OneConversation alice bob >>= getJSON 200
  convId <- objConvId (one2OneConv %. "conversation")
  resetOne2OneGroup def alice1 one2OneConv
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
  createOne2OneSubConv def convId alice1 "conference" (one2OneConv %. "public_keys")
  subConvId <- getSubConvId bob convId "conference"
  void $ createExternalCommit subConvId bob1 Nothing >>= sendAndConsumeCommitBundle

  -- before the invitation, charlie has no access to the call
  getCallGuests charlie convId "conference" >>= assertStatus 403
  getSubConversation charlie convId "conference" >>= assertStatus 403

  -- the feature must be enabled for the inviter
  setTeamFeatureStatus dom tid "callInvitations" "disabled" >>= assertStatus 200
  addCallGuests alice convId "conference" [charlie] >>= assertLabel 403 "call-invitations-disabled"
  setTeamFeatureStatus dom tid "callInvitations" "enabled" >>= assertStatus 200

  -- only the conference subconversation accepts guests
  addCallGuests alice convId "other" [charlie] >>= assertLabel 400 "invalid-call-guest-op"
  -- members cannot be invited
  addCallGuests alice convId "conference" [bob] >>= assertLabel 400 "invalid-call-guest-op"

  withWebSocket charlie1 $ \ws -> do
    bindResponse (addCallGuests alice convId "conference" [charlie]) $ \resp -> do
      resp.status `shouldMatchInt` 200
      guests <- resp.json %. "guests" & asList
      guestIds <- for guests (%. "qualified_id")
      charlieQid <- objQidObject charlie
      guestIds `shouldMatch` [charlieQid]
      for_ guests $ \g -> g %. "inviter" `shouldMatch` objQidObject alice
    n <- awaitMatch (isCallGuestNotif "conversation.call-guest-add") ws
    n %. "payload.0.subconv" `shouldMatch` "conference"
    n %. "payload.0.qualified_conversation" `shouldMatch` objQidObject (one2OneConv %. "conversation")
    guests <- n %. "payload.0.data.guests" & asList
    for guests (%. "qualified_id") `shouldMatch` traverse objQidObject [charlie]

  -- the maximum number of guests is enforced
  addCallGuests bob convId "conference" [dave] >>= assertLabel 409 "too-many-call-guests"

  -- charlie can read the guest list and join the call
  bindResponse (getCallGuests charlie convId "conference") $ \resp -> do
    resp.status `shouldMatchInt` 200
    guests <- resp.json %. "guests" & asList
    length guests `shouldMatchInt` 1
  getSubConversation charlie convId "conference" >>= assertStatus 200
  void $ createExternalCommit subConvId charlie1 Nothing >>= sendAndConsumeCommitBundle

  -- the guest gets no access beyond the call
  getConversation charlie (one2OneConv %. "conversation") >>= assertStatus 403
  addCallGuests charlie convId "conference" [dave] >>= assertStatus 403
  sub <- getSubConversation charlie convId "conference" >>= getJSON 200
  deleteSubConversation charlie sub >>= assertStatus 403

  -- dave, who is neither a member nor a guest, cannot remove charlie
  removeCallGuest dave convId "conference" charlie >>= assertStatus 403

  withWebSockets [charlie1, alice1] $ \[wsCharlie, wsAlice] -> do
    removeCallGuest alice convId "conference" charlie >>= assertStatus 204
    n <- awaitMatch (isCallGuestNotif "conversation.call-guest-remove") wsCharlie
    n %. "payload.0.data.qualified_users" `shouldMatch` traverse objQidObject [charlie]
    -- the remaining participants get a backend remove proposal for charlie's client
    msg <- consumeMessage subConvId def alice1 Nothing wsAlice
    msg %. "message.content.body.Proposal.Remove.removed" `shouldMatchInt` 2
    msg %. "message.content.sender.External" `shouldMatchInt` 0

  getCallGuests charlie convId "conference" >>= assertStatus 403
  removeCallGuest alice convId "conference" charlie >>= assertLabel 400 "invalid-call-guest-op"

-- | A guest may leave the guest list on their own.
testCallGuestRemovesSelf :: (HasCallStack) => App ()
testCallGuestRemovesSelf = withCallInvitationsBackend 3 $ \dom -> do
  (alice, _tid, [bob, charlie]) <- createTeam dom 3
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  void $ uploadNewKeyPackage def bob1
  one2OneConv <- getMLSOne2OneConversation alice bob >>= getJSON 200
  convId <- objConvId (one2OneConv %. "conversation")
  resetOne2OneGroup def alice1 one2OneConv
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  addCallGuests alice convId "conference" [charlie] >>= assertStatus 200
  removeCallGuest charlie convId "conference" charlie >>= assertStatus 204
  bindResponse (getCallGuests alice convId "conference") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "guests" `shouldMatch` ([] :: [Value])

-- | A member cannot invite into the call someone the other member has
-- blocked, even when the inviter is connected to them.
testCallGuestBlockedByOtherMember :: (HasCallStack) => App ()
testCallGuestBlockedByOtherMember = withCallInvitationsBackend 3 $ \dom -> do
  [alice, bob, charlie] <- replicateM 3 (randomUser dom def)
  connectTwoUsers alice bob
  connectTwoUsers alice charlie
  connectTwoUsers bob charlie
  putConnection bob charlie "blocked" >>= assertSuccess
  [alice1, bob1] <- traverse (createMLSClient def) [alice, bob]
  void $ uploadNewKeyPackage def bob1
  one2OneConv <- getMLSOne2OneConversation alice bob >>= getJSON 200
  convId <- objConvId (one2OneConv %. "conversation")
  resetOne2OneGroup def alice1 one2OneConv
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle

  addCallGuests alice convId "conference" [charlie] >>= assertLabel 403 "not-connected"

-- | Call guests have fewer powers than members inside the call: they cannot
-- create it, add or remove other participants' clients, or propose changes of
-- other clients. They may rotate their keys, commit the backend's removals of
-- members who left, and leave, even as the last participant, which ends the
-- call and with it every invitation. Members keep all their powers.
testCallGuestPermissions :: (HasCallStack) => App ()
testCallGuestPermissions = withCallInvitationsBackend 1 $ \dom -> do
  (alice, _tid, [bob, charlie, dave]) <- createTeam dom 4
  [alice1, bob1, charlie1, dave1] <- traverse (createMLSClient def) [alice, bob, charlie, dave]
  traverse_ (uploadNewKeyPackage def) [bob1, dave1]
  one2OneConv <- getMLSOne2OneConversation alice bob >>= getJSON 200
  convId <- objConvId (one2OneConv %. "conversation")
  resetOne2OneGroup def alice1 one2OneConv
  void $ createAddCommit alice1 convId [bob] >>= sendAndConsumeCommitBundle
  addCallGuests alice convId "conference" [charlie] >>= assertStatus 200

  -- the guest can neither join nor create a call that does not exist yet
  sub0 <- getSubConversation charlie convId "conference" >>= getJSON 200
  subConvId <- objConvId sub0
  getGroupInfo charlie1 subConvId >>= assertLabel 404 "mls-missing-group-info"
  withMLSStateReset $ do
    resetOne2OneGroupGeneric def charlie1 sub0 (one2OneConv %. "public_keys")
    mp <- createPendingProposalCommit subConvId charlie1
    postMLSCommitBundle charlie1 (mkBundle mp) >>= assertLabel 403 "call-guest-forbidden"
  bindResponse (getSubConversation alice convId "conference") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "epoch" `shouldMatchInt` 0

  -- a member creates the call, bob and the guest join it
  createOne2OneSubConv def convId alice1 "conference" (one2OneConv %. "public_keys")
  void $ createExternalCommit subConvId bob1 Nothing >>= sendAndConsumeCommitBundle
  void $ createExternalCommit subConvId charlie1 Nothing >>= sendAndConsumeCommitBundle

  -- the guest cannot remove a member's client
  withMLSStateReset $ do
    mp <- createRemoveCommit charlie1 subConvId [bob1]
    postMLSCommitBundle charlie1 (mkBundle mp) >>= assertLabel 403 "call-guest-forbidden"

  -- nor propose to add a client or to remove a member's client
  withMLSStateReset $ do
    props <- createAddProposals subConvId charlie1 [dave]
    for_ props $ \prop ->
      postMLSMessage charlie1 prop.message >>= assertLabel 403 "call-guest-forbidden"
  withMLSStateReset $ do
    prop <- createRemoveProposal subConvId charlie1 bob1
    postMLSMessage charlie1 prop.message >>= assertLabel 403 "call-guest-forbidden"

  -- members keep their powers, the guest may rotate its keys
  void $ createPendingProposalCommit subConvId bob1 >>= sendAndConsumeCommitBundle
  void $ createPendingProposalCommit subConvId charlie1 >>= sendAndConsumeCommitBundle

  -- the guest can commit the backend's removal of a member who left the call
  withWebSockets [alice1, charlie1] $ \wss -> do
    leaveConv subConvId bob1
    for_ (zip [alice1, charlie1] wss) $ \(cid, ws) -> do
      msg <- consumeMessage subConvId def cid Nothing ws
      msg %. "message.content.sender.External" `shouldMatchInt` 0
  void $ createPendingProposalCommit subConvId charlie1 >>= sendAndConsumeCommitBundle

  -- once the last member left the call, the guest can leave it too: the
  -- empty call is reset, which ends the guest's invitation
  withWebSocket charlie1 $ \ws -> do
    leaveConv subConvId alice1
    msg <- consumeMessage subConvId def charlie1 Nothing ws
    msg %. "message.content.sender.External" `shouldMatchInt` 0
  void $ createPendingProposalCommit subConvId charlie1 >>= sendAndConsumeCommitBundle
  leaveConv subConvId charlie1
  bindResponse (getSubConversation alice convId "conference") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "epoch" `shouldMatchInt` 0
    resp.json %. "members" `shouldMatch` ([] :: [Value])
  bindResponse (getCallGuests alice convId "conference") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "guests" `shouldMatch` ([] :: [Value])

-- | A standalone proposal of the given client to remove the target client.
createRemoveProposal :: (HasCallStack) => ConvId -> ClientIdentity -> ClientIdentity -> App MessagePackage
createRemoveProposal convId cid target = do
  conv <- getMLSConv convId
  gs <- getClientGroupState cid
  groupData <- assertJust "Group state not initialised" (Map.lookup convId gs.groups)
  index <- assertJust "Target is not in the group" . lookup (RegularClient target) =<< readGroupState groupData
  prop <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ["proposal", "--group-in", "<group-in>", "--group-out", "<group-out>", "remove", show index]
      Nothing
  -- mls-test-cli appends a second 32-byte MAC (opaque<V>, hence 33 bytes) to
  -- remove proposals, which is not part of an MLS PublicMessage: drop it.
  let (message, extra) = BS.splitAt (BS.length prop - 33) prop
  unless (BS.take 1 extra == BS.singleton 0x20)
    $ assertFailure "Unexpected encoding of the remove proposal"
  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

-- | Enabling call invitations requires the licence entitlement.
testCallInvitationsNotLicensed :: (HasCallStack) => App ()
testCallInvitationsNotLicensed = do
  (owner, tid, _) <- createTeam OwnDomain 1
  setTeamFeatureLockStatus owner tid "callInvitations" "unlocked"
  setTeamFeatureConfig
    owner
    tid
    "callInvitations"
    (object ["status" .= "enabled", "config" .= object ["maxGuests" .= (3 :: Int)]])
    >>= assertLabel 403 "id-feature-error"
  bindResponse (getTeamFeature owner tid "callInvitations") $ \resp -> do
    resp.status `shouldMatchInt` 200
    resp.json %. "status" `shouldMatch` "disabled"

-- | The license caps maxGuests: reads return at most the license's
-- @call_invitations.max_guests@, whatever the server default or team setting.
testCallInvitationsLicenseCapsMaxGuests :: (HasCallStack) => App ()
testCallInvitationsLicenseCapsMaxGuests = withCallInvitationsBackend' 2 5 $ \dom -> do
  (owner, tid, _) <- createTeam dom 1
  let maxGuestsShouldBe n = bindResponse (getTeamFeature owner tid "callInvitations") $ \resp -> do
        resp.status `shouldMatchInt` 200
        resp.json %. "status" `shouldMatch` "enabled"
        resp.json %. "config.maxGuests" `shouldMatchInt` n
  maxGuestsShouldBe 2
  setTeamFeatureConfig owner tid "callInvitations" (object ["status" .= "enabled", "config" .= object ["maxGuests" .= (4 :: Int)]])
    >>= assertSuccess
  maxGuestsShouldBe 2
  setTeamFeatureConfig owner tid "callInvitations" (object ["status" .= "enabled", "config" .= object ["maxGuests" .= (1 :: Int)]])
    >>= assertSuccess
  maxGuestsShouldBe 1

isCallGuestNotif :: (HasCallStack, MakesValue a) => String -> a -> App Bool
isCallGuestNotif ty n = fieldEquals n "payload.0.type" ty

-- | Run the body on a dynamic backend whose galley is licensed for call
-- invitations, with @callInvitations@ (at the given @maxGuests@) and
-- @conferenceCalling@ enabled and unlocked by default.
withCallInvitationsBackend :: (HasCallStack) => Int -> (String -> App a) -> App a
withCallInvitationsBackend maxGuests = withCallInvitationsBackend' maxGuests maxGuests

-- | Like 'withCallInvitationsBackend', with a license allowing at most
-- @licenseMaxGuests@ guests and a feature default of @maxGuests@.
withCallInvitationsBackend' :: (HasCallStack) => Int -> Int -> (String -> App a) -> App a
withCallInvitationsBackend' licenseMaxGuests maxGuests k = do
  resourcePool <- asks (.resourcePool)
  runCodensity (acquireResources 1 resourcePool) $ \[backend] -> do
    let dom = backend.berDomain
    payload <- callInvitationsLicensePayload dom licenseMaxGuests
    let overrides =
          def
            { galleyCfg =
                setField "settings.license" payload
                  >=> setField
                    "settings.featureFlags.callInvitations"
                    ( object
                        [ "defaults"
                            .= object
                              [ "status" .= "enabled",
                                "lockStatus" .= "unlocked",
                                "config" .= object ["maxGuests" .= maxGuests]
                              ]
                        ]
                    )
                  >=> setField
                    "settings.featureFlags.conferenceCalling"
                    (object ["defaults" .= object ["status" .= "enabled", "lockStatus" .= "unlocked"]])
            }
    runCodensity (startDynamicBackend backend overrides) $ \_ -> k dom

-- | The licensing CLI's @full@ example payload for the domain (licence schema
-- version 2), with call invitations of at most the given number of guests.
callInvitationsLicensePayload :: (HasCallStack) => String -> Int -> App Text.Text
callInvitationsLicensePayload dom maxGuests = do
  cli <- liftIO (fromMaybe "wire-licensing" <$> lookupEnv "WIRE_LICENSING_CLI")
  token <- liftIO (readProcess cli ["example", "full", "--domain", dom] "")
  value <- case A.decode' @A.Value (LBS.fromStrict (B64.decodeLenient (Text.encodeUtf8 (Text.strip (Text.pack token))))) of
    Just v -> pure v
    Nothing -> assertFailure "failed to decode license payload as JSON"
  -- fail early on a CLI that predates call invitations in the license
  value %. "schema_version" `shouldMatchInt` 2
  void $ value %. "license_content.call_invitations.max_guests"
  patched <- setField "license_content.call_invitations" (object ["max_guests" .= maxGuests]) value
  pure (Text.decodeUtf8 (B64.encode (LBS.toStrict (A.encode patched))))
