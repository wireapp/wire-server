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

module Test.Bilge.RequestSpec (spec) where

import Bilge
import Data.Aeson (ToJSON, encode)
import Data.ByteString.Lazy qualified as Lazy
import Imports
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Hspec

spec :: Spec
spec = describe "jsonChunked" $ do
  it "resends a single-chunk body in full when a reused connection is closed" $ do
    let value = ["hello" :: Text]
    length (Lazy.toChunks (encode value)) `shouldBe` 1
    assertResentInFull value
  it "resends a multi-chunk body in full when a reused connection is closed" $ do
    let value = [1 .. 2000 :: Int]
    length (Lazy.toChunks (encode value)) `shouldSatisfy` (> 1)
    assertResentInFull value

data Received = Received
  { connection :: String,
    payload :: LByteString
  }

assertResentInFull :: (ToJSON a) => a -> Expectation
assertResentInFull value = do
  receivedRef <- newIORef []
  testWithApplication (pure (closeOnSecondRequest receivedRef)) $ \serverPort -> do
    manager <- HTTP.newManager HTTP.defaultManagerSettings
    let server = host "127.0.0.1" . port (fromIntegral serverPort)
    void . runHttpT manager $ get (server . expect2xx)
    void . runHttpT manager $ post (server . expect2xx . jsonChunked value)
  received <- reverse <$> readIORef receivedRef
  case received of
    [warmUp, dropped, resent] -> do
      dropped.connection `shouldBe` warmUp.connection
      resent.connection `shouldNotBe` dropped.connection
      dropped.payload `shouldBe` encode value
      resent.payload `shouldBe` encode value
    _ -> expectationFailure $ "expected 3 requests, got " <> show (length received)

closeOnSecondRequest :: IORef [Received] -> Wai.Application
closeOnSecondRequest receivedRef req respond = do
  requestBody <- Wai.strictRequestBody req
  let received = Received {connection = show (Wai.remoteHost req), payload = requestBody}
  previous <- atomicModifyIORef receivedRef $ \rs -> (received : rs, length rs)
  respond
    $ if previous == 1
      then Wai.responseRaw (\_ _ -> pure ()) ok
      else ok
  where
    ok = Wai.responseLBS status200 [] ""
