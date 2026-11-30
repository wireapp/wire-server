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

module Test.Mfa.VersionGate where

import SetupHelpers
import Test.Mfa.Helpers (credentialIdPlaceholder)
import Testlib.Prelude

testMfaNotOnV19 :: (HasCallStack) => App ()
testMfaNotOnV19 = do
  alice <- randomUser OwnDomain def
  let routes =
        [ ("POST", "/self/mfa"),
          ("GET", "/self/mfa"),
          ("POST", "/self/mfa/" <> credentialIdPlaceholder <> "/activate"),
          ("PUT", "/self/mfa/" <> credentialIdPlaceholder),
          ("DELETE", "/self/mfa/" <> credentialIdPlaceholder)
        ]
  for_ routes $ \(method, path) -> do
    req <- baseRequest alice Brig (ExplicitVersion 19) path
    bindResponse (submit method (req & addJSONObject ["name" .= ("work phone" :: String)])) $ \resp ->
      resp.status `shouldMatchOneOf` [Number 404, Number 405]
