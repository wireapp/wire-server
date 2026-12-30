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

module Brig.Queue.Retry (Outcome (..), Decision (..), RetryAction (..), decide) where

import Data.Misc (Duration, durationToCeilingSeconds)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text
import Imports

data Outcome = Success | DecodeFailure | CallbackFailure
  deriving (Eq, Show)

data Decision
  = Acknowledge
  | InvalidMetadata
  | Failed Integer Integer RetryAction -- ^ Elapsed milliseconds and receive count.
  deriving (Eq, Show)

data RetryAction = RetryBetween Int Int | Exhausted
  deriving (Eq, Show)

-- | Both timestamps in Unix milliseconds. Never infer a
-- fresh deadline from the local clock when SQS metadata is unavailable.
decide :: Duration -> Integer -> Outcome -> Maybe Text -> Maybe Text -> Decision
decide _ _ Success _ _ = Acknowledge
decide budget now _ firstReceive receiveCount = fromMaybe InvalidMetadata do
  firstMillis <- firstReceive >>= positiveDecimal
  count <- receiveCount >>= positiveDecimal
  guard (firstMillis <= now)
  let elapsed = now - firstMillis
      remaining = toInteger (durationToCeilingSeconds @Int budget) * 1000 - elapsed
      -- Saturate before exponentiation. Round the remaining lease up to
      -- whole seconds so a retry never spins or fires just before expiry.
      backoff = min 300 (2 ^ min 9 (count - 1))
      upper = fromInteger (min backoff ((remaining + 999) `div` 1000))
      action
        | remaining <= 0 = Exhausted
        | otherwise = RetryBetween (max 1 (upper `div` 2)) upper
  pure (Failed elapsed count action)
  where
    positiveDecimal :: Text -> Maybe Integer
    positiveDecimal t = do
      guard (Text.length t <= 19)
      (n, rest) <- either (const Nothing) Just (Text.decimal t)
      guard (Text.null rest && n > 0)
      pure n
