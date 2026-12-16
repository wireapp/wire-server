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

module Wire.GundeckAPIAccessSpec where

import Data.Aeson (decode)
import Data.Id (Id (..), RequestId (..))
import Data.List.NonEmpty qualified as NE
import Data.Set qualified as Set
import Data.UUID qualified as UUID
import Imports
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Polysemy (runM)
import Test.Hspec
import Util.Options (Endpoint (..))
import Wire.API.Push.V2 qualified as V2
import Wire.GundeckAPIAccess
import Wire.Rpc (runRpcWithHttp)

spec :: Spec
spec = it "replays the push JSON when http-client retries a pooled connection" $ do
  let recipient = V2.recipient (Id UUID.nil) V2.RouteAny
      pushes = [V2.newPush Nothing (Set.singleton recipient) (NE.singleton mempty)]
  attempts <- newIORef (0 :: Int)
  let reply status = Wai.responseLBS status [] ""
      server req respond
        | Wai.requestMethod req == methodGet = respond (reply status200)
        | Wai.rawPathInfo req /= "/i/push/v2" || Wai.requestMethod req /= methodPost = respond (reply status404)
        | otherwise = do
            body <- Wai.strictRequestBody req
            attempt <- atomicModifyIORef' attempts (\n -> (n + 1, n))
            if decode body /= Just pushes
              then respond (reply status400)
              else
                if attempt == 0
                  -- Close after consuming the POST without sending a response.
                  then respond (Wai.responseRaw (\_ _ -> pure ()) (reply status500))
                  else respond (reply status200)
  Warp.testWithApplication (pure server) $ \port -> do
    manager <- HTTP.newManager (HTTP.managerSetProxy HTTP.noProxy HTTP.defaultManagerSettings)
    -- Only a reused connection is eligible for http-client's transparent retry.
    warmup <- HTTP.parseRequest ("http://127.0.0.1:" <> show port)
    void $ HTTP.httpLbs warmup manager
    runM
      . runRpcWithHttp manager (RequestId "push-retry")
      . runGundeckAPIAccess (Endpoint "127.0.0.1" (fromIntegral port))
      $ pushV2 pushes
    readIORef attempts `shouldReturn` 2
