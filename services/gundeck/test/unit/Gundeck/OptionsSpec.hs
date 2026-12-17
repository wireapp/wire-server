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

-- | PostgreSQL settings are optional in gundeck's configuration: a config
-- without them must parse, and a config with them must keep them.
module Gundeck.OptionsSpec (tests) where

import Control.Lens ((^.))
import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Gundeck.Options qualified as Opts
import Imports
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Gundeck.Options"
    [ testCase "parses without PostgreSQL settings" $ do
        opts <- parseOpts baseConfig
        assertBool "postgresql should be absent" (isNothing (opts ^. Opts.postgresql))
        assertBool "postgresqlPool should be absent" (isNothing (opts ^. Opts.postgresqlPool))
        assertBool "postgresMigration should be absent" (isNothing (opts ^. Opts.postgresMigration)),
      testCase "parses with PostgreSQL settings" $ do
        opts <- parseOpts (baseConfig <> postgresConfig)
        assertBool "postgresql should be present" (isJust (opts ^. Opts.postgresql))
        assertBool "postgresqlPool should be present" (isJust (opts ^. Opts.postgresqlPool)),
      testCase "postgresSettings is Nothing without postgresql" $ do
        opts <- parseOpts baseConfig
        case Opts.postgresSettings opts of
          Right Nothing -> pure ()
          other -> assertFailure ("expected no PostgreSQL settings, got: " <> show (void <$> other)),
      testCase "postgresSettings is Just with postgresql and postgresqlPool" $ do
        opts <- parseOpts (baseConfig <> postgresConfig)
        case Opts.postgresSettings opts of
          Right (Just _) -> pure ()
          other -> assertFailure ("expected PostgreSQL settings, got: " <> show (void <$> other)),
      testCase "postgresSettings rejects postgresql without postgresqlPool" $ do
        opts <- parseOpts (baseConfig <> take 1 postgresConfig)
        assertBool "expected a configuration error" (isLeft (Opts.postgresSettings opts)),
      testCase "the redis presence store does not need PostgreSQL settings" $ do
        assertBool "expected no PostgreSQL settings" (Opts.presenceStorePostgresSettings Opts.PresenceRedis (Right Nothing) == Right (Nothing @())),
      testCase "the postgresql presence store rejects missing PostgreSQL settings" $ do
        let settings = Opts.presenceStorePostgresSettings Opts.PresencePostgresql (Right (Nothing @()))
        assertBool "expected a configuration error" (isLeft settings),
      testCase "the postgresql presence store keeps the PostgreSQL settings and their errors" $ do
        assertBool "expected the settings" (Opts.presenceStorePostgresSettings Opts.PresencePostgresql (Right (Just ())) == Right (Just ()))
        assertBool "expected the settings error" (isLeft (Opts.presenceStorePostgresSettings Opts.PresencePostgresql (Left "pool" :: Either String (Maybe ()))))
    ]

parseOpts :: [Aeson.Pair] -> IO Opts.Opts
parseOpts pairs =
  either (assertFailure . ("config failed to parse: " <>)) pure $
    Aeson.parseEither Aeson.parseJSON (object pairs)

baseConfig :: [Aeson.Pair]
baseConfig =
  [ "gundeck" .= endpoint "0.0.0.0" 8086,
    "brig" .= endpoint "127.0.0.1" 8082,
    "cassandra"
      .= object
        [ "endpoint" .= endpoint "127.0.0.1" 9042,
          "keyspace" .= ("gundeck_test" :: Text)
        ],
    "redis"
      .= object
        [ "host" .= ("127.0.0.1" :: Text),
          "port" .= (6379 :: Int),
          "connectionMode" .= ("master" :: Text),
          "enableTls" .= False,
          "insecureSkipVerifyTls" .= False
        ],
    "aws"
      .= object
        [ "queueName" .= ("integration-gundeck-events" :: Text),
          "region" .= ("eu-west-1" :: Text),
          "account" .= ("123456789012" :: Text),
          "arnEnv" .= ("integration" :: Text),
          "sqsEndpoint" .= ("http://localhost:4568" :: Text),
          "snsEndpoint" .= ("http://localhost:4575" :: Text)
        ],
    "rabbitmq"
      .= object
        [ "host" .= ("127.0.0.1" :: Text),
          "port" .= (5672 :: Int),
          "vHost" .= ("/" :: Text)
        ],
    "settings"
      .= object
        [ "httpPoolSize" .= (1024 :: Int),
          "notificationTTL" .= (24192200 :: Int),
          "disabledAPIVersions" .= ([] :: [Text]),
          "cellsEventQueue" .= ("cells_events" :: Text),
          "consumableNotifications" .= False
        ],
    "logLevel" .= ("Warn" :: Text)
  ]

postgresConfig :: [Aeson.Pair]
postgresConfig =
  [ "postgresql"
      .= object
        [ "host" .= ("127.0.0.1" :: Text),
          "port" .= ("5432" :: Text),
          "user" .= ("wire-server" :: Text),
          "dbname" .= ("backendA" :: Text)
        ],
    "postgresqlPool"
      .= object
        [ "size" .= (20 :: Int),
          "acquisitionTimeout" .= ("10s" :: Text),
          "idlenessTimeout" .= ("10m" :: Text)
        ]
  ]

endpoint :: Text -> Int -> Value
endpoint h p = object ["host" .= h, "port" .= p]
