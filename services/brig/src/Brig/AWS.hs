{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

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

module Brig.AWS
  ( -- * Monad
    Env (..),
    mkEnv,
    Amazon,
    amazonkaEnv,
    execute,
    sesQueue,
    userJournalQueue,
    prekeyTable,
    Error (..),

    -- * SQS
    listen,
    listenInternal,
    enqueueFIFO,
    enqueueStandard,
    getQueueUrl,

    -- * AWS
    exec,
    execCatch,
  )
where

import Amazonka (AWSRequest, AWSResponse)
import Amazonka qualified as AWS
import Amazonka.DynamoDB qualified as DDB
import Amazonka.SES qualified as SES
import Amazonka.SQS qualified as SQS
import Amazonka.SQS.Lens qualified as SQS
import Brig.Options qualified as Opt
import Brig.Queue.Retry qualified as Retry
import Control.Exception.Lens
import Control.Lens hiding ((.=))
import Control.Monad.Catch
import Control.Monad.Random (randomRIO)
import Control.Monad.Trans.Resource
import Control.Retry
import Data.Aeson hiding ((.=))
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Misc (Duration)
import Data.Text.Encoding qualified as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.UUID hiding (null)
import Imports hiding (group)
import Network.HTTP.Client (Manager)
import Polysemy (runM)
import Polysemy.Input (runInputConst)
import System.Logger qualified as Logger
import System.Logger.Class
import UnliftIO.Async (mapConcurrently_)
import UnliftIO.Exception
import Util.Options
import Wire.AWS (canRetry, sendCatch)
import Wire.EmailSending.Options qualified as EmailOpt

data Env = Env
  { _logger :: !Logger,
    _sesQueue :: !(Maybe Text),
    _userJournalQueue :: !(Maybe Text),
    _prekeyTable :: !Text,
    _amazonkaEnv :: !AWS.Env
  }

makeLenses ''Env

newtype Amazon a = Amazon
  { unAmazon :: ReaderT Env (ResourceT IO) a
  }
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadIO,
      MonadThrow,
      MonadCatch,
      MonadMask,
      MonadReader Env,
      MonadResource,
      MonadUnliftIO
    )

instance MonadLogger Amazon where
  log l m = view logger >>= \g -> Logger.log g l m

mkEnv :: Logger -> Opt.AWSOpts -> Maybe EmailOpt.EmailAWSOpts -> Manager -> IO Env
mkEnv lgr opts emailOpts mgr = do
  let g = Logger.clone (Just "aws.brig") lgr
  let pk = Opt.prekeyTable opts
  let sesEndpoint = mkEndpoint SES.defaultService . EmailOpt.sesEndpoint <$> emailOpts
  let dynamoEndpoint = mkEndpoint DDB.defaultService <$> Opt.dynamoDBEndpoint opts
  e <-
    mkAwsEnv
      g
      sesEndpoint
      dynamoEndpoint
      (mkEndpoint SQS.defaultService (Opt.sqsEndpoint opts))
  sq <- maybe (pure Nothing) (fmap Just . getQueueUrl e . EmailOpt.sesQueue) emailOpts
  jq <- maybe (pure Nothing) (fmap Just . getQueueUrl e) (Opt.userJournalQueue opts)
  pure (Env g sq jq pk e)
  where
    mkEndpoint svc e = AWS.setEndpoint (e ^. awsSecure) (e ^. awsHost) (e ^. awsPort) svc
    mkAwsEnv g ses dyn sqs = do
      baseEnv <-
        AWS.newEnv AWS.discover
          <&> AWS.configureService sqs . maybe id AWS.configureService dyn . maybe id AWS.configureService ses
      pure $
        baseEnv
          { AWS.logger = awsLogger g,
            AWS.manager = mgr
          }
    awsLogger g l = Logger.log g (mapLevel l) . Logger.msg . toLazyByteString
    mapLevel AWS.Info = Logger.Info
    -- Debug output from amazonka can be very useful for tracing requests
    -- but is very verbose (and multiline which we don't handle well)
    -- distracting from our own debug logs, so we map amazonka's 'Debug'
    -- level to our 'Trace' level.
    mapLevel AWS.Debug = Logger.Trace
    mapLevel AWS.Trace = Logger.Trace
    -- n.b. Errors are either returned or thrown. In both cases they will
    -- already be logged if left unhandled. We don't want errors to be
    -- logged inside amazonka already, before we even had a chance to handle
    -- them, which results in distracting noise. For debugging purposes,
    -- they are still revealed on debug level.
    mapLevel AWS.Error = Logger.Debug

getQueueUrl ::
  (MonadUnliftIO m, MonadCatch m) =>
  AWS.Env ->
  Text ->
  m Text
getQueueUrl e q = view SQS.getQueueUrlResponse_queueUrl <$> exec e (SQS.newGetQueueUrl q)

execute :: (MonadIO m) => Env -> Amazon a -> m a
execute e m = liftIO $ runResourceT (runReaderT (unAmazon m) e)

data Error where
  GeneralError :: (Show e, AWS.AsError e) => e -> Error
  SESInvalidDomain :: Error

deriving instance Show Error

deriving instance Typeable Error

instance Exception Error

--------------------------------------------------------------------------------
-- SQS

listen :: (FromJSON a, Show a) => Int -> Text -> (a -> IO ()) -> Amazon ()
listen throttleMillis url callback = poll throttleMillis (receive url) onMessage unexpectedError
  where
    onMessage m =
      case eitherDecodeStrict . Text.encodeUtf8 =<< maybe (Left "No message body received") Right (m ^. SQS.message_body) of
        Left e -> err $ msg (val "Failed to parse SQS event") . field "error" e . field "message" (show m)
        Right n -> do
          debug $ msg (val "Received SQS event") . field "event" (show n)
          liftIO $ callback n
          for_ (m ^. SQS.message_receiptHandle) (void . send . SQS.newDeleteMessage url)
    unexpectedError x = do
      err $ "error" .= displayException x ~~ msg (val "Failed to read or process message from SQS")
      threadDelay 3000000

receive :: Text -> SQS.ReceiveMessage
receive url =
  SQS.newReceiveMessage url
    & set SQS.receiveMessage_waitTimeSeconds (Just 20)
      . set SQS.receiveMessage_maxNumberOfMessages (Just 10)

poll :: Int -> SQS.ReceiveMessage -> (SQS.Message -> Amazon ()) -> (SomeException -> Amazon ()) -> Amazon ()
poll throttleMillis req onMessage onError = forever . handleAny onError $ do
  msgs <- fromMaybe [] . view SQS.receiveMessageResponse_messages <$> send req
  mapConcurrently_ onMessage msgs
  when (null msgs) $
    threadDelay (1000 * throttleMillis)

-- | Only Brig's internal SQS queue has a retry budget. SES retains its
-- existing failure handling. Never log the body, receipt or callback exception.
listenInternal :: (FromJSON a) => Duration -> Int -> Text -> (a -> IO ()) -> Amazon ()
listenInternal budget throttleMillis url callback =
  poll throttleMillis req onMessage onReceiveError
  where
    firstReceive = SQS.MessageAttribute_ApproximateFirstReceiveTimestamp
    receiveCount = SQS.MessageAttribute_ApproximateReceiveCount
    req = receive url & SQS.receiveMessage_attributeNames ?~ [firstReceive, receiveCount]

    onReceiveError _ = do
      err $ msg (val "Failed to receive internal SQS events")
      threadDelay 3000000

    onMessage m = do
      let messageContext = field "messageId" (fromMaybe "unknown" (m ^. SQS.message_messageId))
          attribute key = m ^? SQS.message_attributes . _Just . ix key
          -- A failed SQS operation must neither cancel siblings nor be
          -- mistaken for a callback failure. Leave the delivery unacknowledged.
          transportError _ = err $ msg (val "Failed to update internal SQS delivery") . messageContext
      handleAny transportError $ case m ^. SQS.message_receiptHandle of
        Nothing -> err $ msg (val "Missing internal SQS receipt handle") . messageContext
        Just receipt -> do
          let acknowledge = void $ send (SQS.newDeleteMessage url receipt)
          outcome <- case m ^. SQS.message_body >>= decodeStrict . Text.encodeUtf8 of
            Nothing -> pure Retry.DecodeFailure
            Just event ->
              -- UnliftIO's tryAny propagates asynchronous cancellation.
              either (const Retry.CallbackFailure) (const Retry.Success) <$> liftIO (tryAny (callback event))
          now <- liftIO $ floor . (* 1000) <$> getPOSIXTime
          case Retry.decide budget now outcome (attribute firstReceive) (attribute receiveCount) of
            Retry.Acknowledge -> acknowledge
            Retry.InvalidMetadata ->
              err $ msg (val "Invalid internal SQS retry metadata; not acknowledging") . messageContext
            Retry.Failed elapsed count action -> do
              let failure =
                    messageContext
                      . field "failure" (show outcome)
                      . field "elapsedMillis" (show elapsed)
                      . field "receiveCount" (show count)
              case action of
                Retry.RetryBetween lo hi -> do
                  delay <- liftIO $ randomRIO (lo, hi)
                  warn $ msg (val "Retrying internal SQS event") . failure . field "delaySeconds" delay
                  void $ send (SQS.newChangeMessageVisibility url receipt delay)
                Retry.Exhausted -> do
                  -- WPB-30767: interim checkpoint only. Park before deleting
                  -- once the dead-letter queue is available.
                  err $ msg (val "Internal SQS retry budget exhausted; discarding event") . failure
                  acknowledge

enqueueStandard :: Text -> BL.ByteString -> Amazon SQS.SendMessageResponse
enqueueStandard url m = retrying retry5x (const $ pure . canRetry) (const (sendCatchAmazon req)) >>= throwA
  where
    req = SQS.newSendMessage url $ Text.decodeLatin1 (BL.toStrict m)

enqueueFIFO :: Text -> Text -> UUID -> BL.ByteString -> Amazon SQS.SendMessageResponse
enqueueFIFO url group dedup m = retrying retry5x (const $ pure . canRetry) (const (sendCatchAmazon req)) >>= throwA
  where
    req =
      SQS.newSendMessage url (Text.decodeLatin1 (BL.toStrict m))
        & SQS.sendMessage_messageGroupId ?~ group
        & SQS.sendMessage_messageDeduplicationId ?~ toText dedup

--------------------------------------------------------------------------------
-- Utilities

send ::
  (AWSRequest r) =>
  r ->
  Amazon (AWSResponse r)
send r = throwA =<< sendCatchAmazon r

-- | Temporary helper to translate polysemy to Amazon monad, it should go away
-- with more polysemisation
sendCatchAmazon :: (AWSRequest req) => req -> Amazon (Either AWS.Error (AWS.AWSResponse req))
sendCatchAmazon req = do
  env <- view amazonkaEnv
  liftIO . runM . runInputConst env $ sendCatch req

throwA :: Either AWS.Error a -> Amazon a
throwA = either (throwM . GeneralError) pure

execCatch ::
  ( AWSRequest a,
    MonadUnliftIO m,
    MonadCatch m
  ) =>
  AWS.Env ->
  a ->
  m (Either AWS.Error (AWSResponse a))
execCatch e cmd =
  runResourceT $
    trying AWS._Error $
      AWS.send e cmd

exec ::
  ( AWSRequest a,
    MonadCatch m,
    MonadIO m
  ) =>
  AWS.Env ->
  a ->
  m (AWSResponse a)
exec e cmd = liftIO (execCatch e cmd) >>= either (throwM . GeneralError) pure

retry5x :: (Monad m) => RetryPolicyM m
retry5x = limitRetries 5 <> exponentialBackoff 100000
