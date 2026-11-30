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

module Test.Mfa.OtherRequestBodies where

import qualified API.Brig as Brig
import API.Common (defPassword)
import SetupHelpers
import Test.Mfa.MockBodies
import Testlib.Prelude

-- One endpoint stands in for all of them.  Which bodies accept a second factor,
-- and that a malformed one is rejected, is settled by the schemas and asserted
-- per type in the unit test (@Test.Wire.API.User.Auth.Mfa@); what is left for
-- an integration test is that a handler which already authenticates the caller
-- neither chokes on the new field nor lets it replace the password.

testMockMfaChangePassword :: (HasCallStack) => App ()
testMockMfaChangePassword =
  withModifiedBackend
    def
      { brigCfg =
          -- Password changes and the final login share the password-hashing rate limit.
          setField "optSettings.setPasswordHashingRateLimit.userLimit.inverseRate" (0 :: Int)
      }
    $ \domain -> do
      alice <- randomUser domain def
      email <- asString (alice %. "email")
      let newPassword = "new-test-password"
          body =
            object
              [ "old_password" .= defPassword,
                "new_password" .= newPassword,
                "mfa_type" .= ("totp" :: String),
                "mfa_code" .= mockLoginMfaCode
              ]
          request = Brig.putPasswordWithBody alice
      -- Do not accept a 4xx from business logic as proof that parsing worked:
      -- these must all fail with 400 before a valid request can mutate the state.
      for_
        [ ("totp", toJSON ("totp:123456" :: String)),
          ("totp", toJSON ("abc" :: String)),
          ("recovery", toJSON ("invalid" :: String)),
          ("sms", toJSON ("123456" :: String)),
          ("totp", Number 123456)
        ]
        $ \(ty :: String, code) ->
          setField "mfa_type" ty body >>= setField "mfa_code" code >>= request >>= assertStatus 400
      removeField "mfa_type" body >>= request >>= assertStatus 400
      setField "old_password" ("wrong-password" :: String) body >>= request >>= assertStatus 403
      request body >>= assertStatus 200
      Brig.login alice email newPassword >>= assertStatus 200
