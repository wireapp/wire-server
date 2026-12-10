-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module API.GalleyInternal where

import qualified Data.Aeson as A
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.URL as B64U
import qualified Data.ByteString.Char8 as BS
import Data.String.Conversions (cs)
import qualified Data.Text as T
import qualified Data.Vector as Vector
import GHC.Stack
import Testlib.Prelude

getIndexedClients :: (HasCallStack, MakesValue user) => user -> App Response
getIndexedClients user = do
  req <- baseRequest user Galley Unversioned "/i/test/clients"
  submit "GET" req

removeIndexedClient :: (HasCallStack, MakesValue user) => user -> String -> App Response
removeIndexedClient user clientId = do
  req <- baseRequest user Galley Unversioned $ joinHttpPath ["i", "clients", clientId]
  submit "DELETE" req

putTeamMember :: (HasCallStack, MakesValue user, MakesValue team) => user -> team -> Int -> App Response
putTeamMember user team perms = do
  uid <- objId user
  tid <- asString team
  req <-
    baseRequest
      user
      Galley
      Unversioned
      ("/i/teams/" <> tid <> "/members")

  submit
    "PUT"
    $ addJSONObject
      [ "member"
          .= object
            [ "user" .= uid,
              "permissions"
                .= object
                  [ "self" .= perms,
                    "copy" .= perms
                  ]
            ]
      ]
      req

getTeamFeature :: (HasCallStack, MakesValue domain_) => domain_ -> String -> String -> App Response
getTeamFeature domain_ tid featureName = do
  req <- baseRequest domain_ Galley Unversioned $ joinHttpPath ["i", "teams", tid, "features", featureName]
  submit "GET" $ req

getTeamSearchVisibility :: (HasCallStack, MakesValue domain_, MakesValue tid) => domain_ -> tid -> App Response
getTeamSearchVisibility domain_ tid = do
  tidStr <- asString tid
  req <- baseRequest domain_ Galley Unversioned $ joinHttpPath ["i", "teams", tidStr, "search-visibility"]
  submit "GET" $ req

setTeamSearchVisibility ::
  (HasCallStack, MakesValue domain_, MakesValue tid, MakesValue visibility) =>
  domain_ ->
  tid ->
  visibility ->
  App Response
setTeamSearchVisibility domain_ tid visibility = do
  tidStr <- asString tid
  v <- make visibility
  req <- baseRequest domain_ Galley Unversioned $ joinHttpPath ["i", "teams", tidStr, "search-visibility"]
  submit "PUT" $ req & addJSON v

setTeamFeatureStatus :: (HasCallStack, MakesValue domain, MakesValue team) => domain -> team -> String -> String -> App Response
setTeamFeatureStatus domain team featureName status = do
  tid <- asString team
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid, "features", featureName]
  submit "PATCH" $ req & addJSONObject ["status" .= status]

setTeamFeatureLockStatus :: (HasCallStack, MakesValue domain, MakesValue team) => domain -> team -> String -> String -> App ()
setTeamFeatureLockStatus domain team featureName status = do
  tid <- asString team
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid, "features", featureName, status]
  bindResponse (submit "PUT" $ req) $ \res ->
    res.status `shouldMatchInt` 200

getFederationStatus ::
  ( HasCallStack,
    MakesValue user
  ) =>
  user ->
  [String] ->
  App Response
getFederationStatus user domains =
  let domainList = Aeson.Array (Vector.fromList $ Aeson.String . cs <$> domains)
   in do
        req <- baseRequest user Galley Unversioned $ joinHttpPath ["i", "federation-status"]
        submit
          "GET"
          $ req
          & addJSONObject ["domains" .= domainList]

-- | Poll until the user's backend is fully connected to all given domains
assertFullyConnected ::
  ( HasCallStack,
    MakesValue user
  ) =>
  user ->
  [String] ->
  App ()
assertFullyConnected user domains =
  eventually
    $ bindResponse (getFederationStatus user domains)
    $ \resp -> do
      resp.status `shouldMatchInt` 200
      resp.json %. "status" `shouldMatch` "fully-connected"

-- | https://staging-nginz-https.zinfra.io/api-internal/swagger-ui/galley/#/galley/put_i_legalhold_whitelisted_teams__tid_
legalholdWhitelistTeam :: (HasCallStack, MakesValue uid, MakesValue tid) => tid -> uid -> App Response
legalholdWhitelistTeam tid uid = do
  tidStr <- asString tid
  req <- baseRequest uid Galley Unversioned $ joinHttpPath ["i", "legalhold", "whitelisted-teams", tidStr]
  submit "PUT" req

-- | https://staging-nginz-https.zinfra.io/api-internal/swagger-ui/galley/#/galley/get_i_legalhold_whitelisted_teams__tid_
legalholdIsTeamInWhitelist :: (HasCallStack, MakesValue uid, MakesValue tid) => tid -> uid -> App Response
legalholdIsTeamInWhitelist tid uid = do
  tidStr <- asString tid
  req <- baseRequest uid Galley Unversioned $ joinHttpPath ["i", "legalhold", "whitelisted-teams", tidStr]
  submit "GET" req

-- | GET /i/group/:gid/member-clients — member client rows (with leaf indices)
-- of the MLS group of a conversation; with 'subconvId' set, the group of the
-- subconversation.  GroupId travels as base64url-unpadded, conversation JSON
-- carries standard base64.
getMLSMemberClients :: (HasCallStack, MakesValue user) => user -> ConvId -> App Response
getMLSMemberClients user conv = do
  gid <- case conv.groupId of
    Just g -> pure g
    Nothing -> assertFailure "conversation has no MLS group id"
  gidBytes <- either (assertFailure . ("invalid MLS group id " <>) . (gid <>)) pure (B64.decode (cs gid))
  req <-
    baseRequest
      user
      Galley
      Unversioned
      ("/i/group/" <> BS.unpack (B64U.encodeUnpadded gidBytes) <> "/member-clients")
  submit "GET" req

-- | https://staging-nginz-https.zinfra.io/api-internal/swagger-ui/galley/#/galley/get_i_teams__tid__features_legalhold
legalholdIsEnabled :: (HasCallStack, MakesValue tid, MakesValue uid) => tid -> uid -> App Response
legalholdIsEnabled tid uid = do
  tidStr <- asString tid
  baseRequest uid Galley Unversioned do joinHttpPath ["i", "teams", tidStr, "features", "legalhold"]
    >>= submit "GET"

generateVerificationCode :: (HasCallStack, MakesValue domain, MakesValue email) => domain -> email -> App ()
generateVerificationCode domain email = do
  res <- generateVerificationCode' domain email
  res.status `shouldMatchInt` 200

generateVerificationCode' :: (HasCallStack, MakesValue domain, MakesValue email) => domain -> email -> App Response
generateVerificationCode' domain email = do
  req <- baseRequest domain Brig Versioned "/verification-code/send"
  emailStr <- asString email
  submit "POST" $ req & addJSONObject ["email" .= emailStr, "action" .= "login"]

setTeamFeatureConfig ::
  (HasCallStack, MakesValue domain, MakesValue team, MakesValue featureName, MakesValue payload) =>
  domain ->
  team ->
  featureName ->
  payload ->
  App Response
setTeamFeatureConfig domain team featureName payload = do
  tid <- asString team
  fn <- asString featureName
  p <- make payload
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid, "features", fn]
  submit "PUT" $ req & addJSON p

patchTeamFeature ::
  (HasCallStack, MakesValue domain, MakesValue team, MakesValue featureName, MakesValue payload) =>
  domain ->
  team ->
  featureName ->
  payload ->
  App Response
patchTeamFeature domain team featureName payload = do
  tid <- asString team
  fn <- asString featureName
  p <- make payload
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid, "features", fn]
  submit "PATCH" $ req & addJSON p

getTeam :: (HasCallStack, MakesValue domain) => domain -> String -> App Response
getTeam domain tid = do
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid]
  submit "GET" $ req

setTeamFeatureMigrationState :: (HasCallStack, MakesValue domain) => domain -> String -> String -> App Response
setTeamFeatureMigrationState domain tid state = do
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid, "feature-migration-state"]
  submit "PUT" $ req & addJSON (A.String (T.pack state))

putCustomBackend :: (HasCallStack, MakesValue user, MakesValue domain, MakesValue payload) => user -> domain -> payload -> App Response
putCustomBackend user domain payload = do
  d <- asString domain
  p <- make payload
  req <- baseRequest user Galley Unversioned $ joinHttpPath ["i", "custom-backend", "by-domain", d]
  submit "PUT" $ req & addJSON p

deleteCustomBackend :: (HasCallStack, MakesValue user, MakesValue domain) => user -> domain -> App Response
deleteCustomBackend user domain = do
  d <- asString domain
  req <- baseRequest user Galley Unversioned $ joinHttpPath ["i", "custom-backend", "by-domain", d]
  submit "DELETE" req

setCellsState :: (MakesValue user, MakesValue conv) => user -> conv -> String -> App Response
setCellsState user conv state = do
  convId <- snd <$> objQid conv
  req <- baseRequest user Galley Unversioned $ joinHttpPath ["i", "conversations", convId, "cells-state"]
  submit "PUT" $ req & addJSON (toJSON state)

getConversation :: (HasCallStack, MakesValue conv) => conv -> App Response
getConversation conv = do
  (domain, convId) <- objQid conv
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "conversations", convId]
  submit "GET" $ req

selectTeamMembers :: (HasCallStack, MakesValue domain) => domain -> String -> [String] -> App Response
selectTeamMembers domain tid uids = do
  req <- baseRequest domain Galley Unversioned $ joinHttpPath ["i", "teams", tid, "members", "by-ids"]
  submit "GET" $ req & addJSON (object ["ids" .= uids])

isConversationOutOfSync :: (HasCallStack, MakesValue conv) => conv -> App Response
isConversationOutOfSync conv = do
  (domain, convId) <- objQid conv
  baseRequest
    domain
    Galley
    Unversioned
    (joinHttpPath ["i", "conversations", convId, "out-of-sync"])
    >>= submit "GET"
