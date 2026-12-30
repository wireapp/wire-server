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

module API.SQS (Queue, queueName, withQueue, sendMessage, receiveMessages, assertEmpty) where

import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified Network.HTTP.Client as HTTP
import Testlib.Prelude
import UnliftIO.Exception (bracket)

data Queue = Queue
  { queueName :: String,
    queueUrl :: String,
    endpoint :: HTTP.Request
  }

-- | ElasticMQ 1.5.2 accepts the SQS JSON protocol without AWS credentials.
sqsRequest :: HTTP.Request -> String -> Value -> App Response
sqsRequest req action payload =
  submit "POST" $
    req
      & addHeader "X-Amz-Target" ("AmazonSQS." <> action)
      & addBody (HTTP.RequestBodyLBS (encode payload)) "application/x-amz-json-1.0"

withQueue :: (HasCallStack) => (Queue -> App a) -> App a
withQueue = bracket create destroy
  where
    create = do
      req <- asString (readServiceConfig Brig %. "aws.sqsEndpoint") >>= liftIO . HTTP.parseRequest
      name <- ("brig-test-" <>) . UUID.toString <$> liftIO UUID.nextRandom
      let payload = object ["QueueName" .= name, "Attributes" .= object ["VisibilityTimeout" .= "1"]]
      resp <- sqsRequest req "CreateQueue" payload
      url <- asString (getJSON 200 resp %. "QueueUrl")
      pure (Queue name url req)
    destroy :: Queue -> App ()
    destroy q =
      sqsRequest q.endpoint "DeleteQueue" (object ["QueueUrl" .= q.queueUrl]) >>= assertStatus 200

sendMessage :: (HasCallStack) => Queue -> String -> App String
sendMessage q body = do
  resp <- sqsRequest q.endpoint "SendMessage" (object ["QueueUrl" .= q.queueUrl, "MessageBody" .= body])
  asString (getJSON 200 resp %. "MessageId")

receiveMessages :: (HasCallStack) => Queue -> App [Value]
receiveMessages q = do
  let payload =
        object
          [ "QueueUrl" .= q.queueUrl,
            "AttributeNames" .= ["ApproximateReceiveCount"],
            "WaitTimeSeconds" .= (2 :: Int)
          ]
  resp <- sqsRequest q.endpoint "ReceiveMessage" payload
  asList (getJSON 200 resp %. "Messages")

assertEmpty :: (HasCallStack) => Queue -> App ()
assertEmpty q = eventually do
  let visible = "ApproximateNumberOfMessages"
      inFlight = "ApproximateNumberOfMessagesNotVisible"
      payload = object ["QueueUrl" .= q.queueUrl, "AttributeNames" .= [visible, inFlight]]
  resp <- sqsRequest q.endpoint "GetQueueAttributes" payload
  attrs <- getJSON 200 resp %. "Attributes"
  attrs %. visible `shouldMatch` "0"
  attrs %. inFlight `shouldMatch` "0"
