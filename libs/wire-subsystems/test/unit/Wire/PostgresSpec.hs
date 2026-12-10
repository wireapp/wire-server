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


module Wire.PostgresSpec (spec) where

import Hasql.Errors
import Hasql.Pool qualified as Hasql
import Imports
import Test.Hspec
import Wire.Postgres (isUniqueViolationOn)

statementError :: Text -> Text -> Hasql.UsageError
statementError code msg =
  Hasql.SessionError
    ( StatementSessionError 1 0 "INSERT INTO conversation_codes ..." [] True $
        ServerStatementError (ServerError code msg Nothing Nothing Nothing)
    )

uniqueViolation :: Text -> Hasql.UsageError
uniqueViolation constraint =
  statementError "23505" ("duplicate key value violates unique constraint \"" <> constraint <> "\"")

spec :: Spec
spec = describe "isUniqueViolationOn" $ do
  let target = "conversation_codes_conversation_key"
  it "matches a unique violation on the named constraint" $
    isUniqueViolationOn target (uniqueViolation target) `shouldBe` True
  it "rejects a unique violation on another constraint" $
    isUniqueViolationOn target (uniqueViolation "conversation_codes_pkey") `shouldBe` False
  it "rejects a constraint whose name only starts with the given name" $
    isUniqueViolationOn target (uniqueViolation (target <> "_other")) `shouldBe` False
  it "rejects other error codes mentioning the constraint" $
    isUniqueViolationOn target (statementError "23503" ("violates foreign key constraint \"" <> target <> "\"")) `shouldBe` False
  it "rejects non-statement errors" $
    isUniqueViolationOn target Hasql.AcquisitionTimeoutUsageError `shouldBe` False
