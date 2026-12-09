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

module Gundeck.Presence.DbErrorSpec (tests) where

import Data.Text qualified as T
import Gundeck.Presence.DbError
import Hasql.Errors qualified as HasqlErrors
import Hasql.Pool qualified as Pool
import Imports
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

-- | Synthetic values a failed presence query could carry: connection details
-- and the query parameters (user, connection and client IDs).
sensitiveValues :: [Text]
sensitiveValues =
  [ "db.internal.example",
    "10.1.2.3",
    "5432",
    "wire-user",
    "wire-db",
    "6ba7b810-9dad-11d1-80b4-00c04fd430c8",
    "conn-4711",
    "client-c0ffee"
  ]

-- | Text embedding every value of 'sensitiveValues'.
sensitiveText :: Text
sensitiveText = T.intercalate " " sensitiveValues

-- | Pool usage errors of every connection error kind and of the session and
-- statement error kinds that carry free-form text or query parameters, each
-- embedding the given text wherever it can.
usageErrorsWith :: Text -> [Pool.UsageError]
usageErrorsWith details =
  [ Pool.AcquisitionTimeoutUsageError,
    Pool.ConnectionError (HasqlErrors.NetworkingConnectionError details),
    Pool.ConnectionError (HasqlErrors.AuthenticationConnectionError details),
    Pool.ConnectionError (HasqlErrors.CompatibilityConnectionError details),
    Pool.ConnectionError (HasqlErrors.OtherConnectionError details),
    Pool.SessionError (HasqlErrors.ConnectionSessionError details),
    Pool.SessionError (HasqlErrors.DriverSessionError details),
    Pool.SessionError (HasqlErrors.ScriptSessionError details (serverError "57P01" details)),
    Pool.SessionError (statementError (HasqlErrors.ServerStatementError (serverError "23505" details))),
    Pool.SessionError (statementError (HasqlErrors.ServerStatementError (serverError details details))),
    Pool.SessionError (statementError (HasqlErrors.UnexpectedResultStatementError details))
  ]
  where
    serverError code msg = HasqlErrors.ServerError code msg (Just msg) (Just msg) Nothing
    statementError = HasqlErrors.StatementSessionError 1 0 details [details] True

-- | Every way a 'PresenceDbError' is turned into text.
renderings :: PresenceDbError -> [Text]
renderings err = [renderPresenceDbError err, T.pack (show err), T.pack (displayException err)]

tests :: TestTree
tests =
  testGroup
    "Presence.DbError"
    [ testCase "rendered errors contain no parameter values or connection details" $
        for_ (concatMap (renderings . presenceDbError) (usageErrorsWith sensitiveText)) $ \rendered ->
          filter (`T.isInfixOf` rendered) sensitiveValues @?= [],
      testCase "keeps only the category and a well-formed SQLSTATE" $
        map (renderPresenceDbError . presenceDbError) (usageErrorsWith "x")
          @?= [ "presence database error: connection pool acquisition timeout",
                "presence database error: connection error",
                "presence database error: connection error",
                "presence database error: connection error",
                "presence database error: connection error",
                "presence database error: connection error",
                "presence database error: session error",
                "presence database error: session error (SQLSTATE 57P01)",
                "presence database error: session error (SQLSTATE 23505)",
                "presence database error: session error",
                "presence database error: session error"
              ],
      -- The generated text is never a well-formed SQLSTATE (it contains a
      -- space), so the rendering must not depend on it at all.
      testProperty "renders the same text whatever text the underlying error carries" $
        \(PrintableString s) ->
          let details = "not a sqlstate: " <> T.pack s
           in map (renderings . presenceDbError) (usageErrorsWith details)
                === map (renderings . presenceDbError) (usageErrorsWith "x")
    ]
