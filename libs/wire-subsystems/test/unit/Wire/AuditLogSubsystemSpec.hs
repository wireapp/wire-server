-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option)
-- any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

module Wire.AuditLogSubsystemSpec (spec) where

import Data.Aeson (eitherDecode)
import Imports
import Polysemy
import Polysemy.State
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck ((===))
import Wire.API.AuditLog.Event (AuditEvent)
import Wire.AuditLogSubsystem
import Wire.AuditLogSubsystem.Interpreter
import Wire.MockInterpreters.AuditLog (inMemoryAuditLogInterpreter)

spec :: Spec
spec = describe "AuditLogSubsystem" $ do
  describe "server-wide flag" $ do
    prop "on: every event is emitted once, in order" $ \(evs :: [AuditEvent]) ->
      emitted (AuditLogConfig True) (traverse_ emitAudit evs) === evs

    prop "off: nothing is emitted" $ \(evs :: [AuditEvent]) ->
      emitted (AuditLogConfig False) (traverse_ emitAudit evs) === []

    prop "default config: nothing is emitted" $ \(evs :: [AuditEvent]) ->
      emitted defaultAuditLogConfig (traverse_ emitAudit evs) === []

  describe "config" $ do
    it "is off by default" $
      defaultAuditLogConfig.auditLogEnabled `shouldBe` False

    it "is off when 'enabled' is missing" $
      eitherDecode "{}" `shouldBe` Right defaultAuditLogConfig

    it "can be switched on" $
      eitherDecode "{\"enabled\": true}" `shouldBe` Right (AuditLogConfig True)

    it "can be switched off explicitly" $
      eitherDecode "{\"enabled\": false}" `shouldBe` Right (AuditLogConfig False)

-- | Runs the action with the in-memory interpreter behind the flag, and
-- returns what was emitted.
emitted :: AuditLogConfig -> Sem '[AuditLog, State [AuditEvent]] () -> [AuditEvent]
emitted cfg =
  run
    . execState []
    . runAuditLogWithConfig cfg inMemoryAuditLogInterpreter
