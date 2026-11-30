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

module Test.Mfa.Login where

import qualified API.Brig as Brig
import API.Common (defPassword)
import SetupHelpers
import Test.Mfa.MockBodies
import Testlib.Prelude

-- | Login with a second factor succeeds: the mock parses the fields and
-- ignores them.
testLoginWithValidMfaCode :: (HasCallStack) => App ()
testLoginWithValidMfaCode = do
  alice <- randomUser OwnDomain def
  email <- asString (alice %. "email")
  Brig.loginWithMfa alice email defPassword mockLoginMfaCode >>= assertStatus 200

-- | Login with a malformed mfa_code value (not a valid code of its mfa_type)
-- returns 400 — parsing is real even though enforcement is not.
testLoginWithInvalidMfaCode :: (HasCallStack) => App ()
testLoginWithInvalidMfaCode = do
  alice <- randomUser OwnDomain def
  email <- asString (alice %. "email")
  req <- baseRequest alice Brig Versioned "login"
  submit
    "POST"
    ( req
        & addJSONObject ["email" .= email, "password" .= defPassword, "mfa_type" .= ("totp" :: String), "mfa_code" .= ("not-a-valid-totp-code" :: String)]
        & addQueryParams [("persist", "true")]
    )
    >>= assertStatus 400
