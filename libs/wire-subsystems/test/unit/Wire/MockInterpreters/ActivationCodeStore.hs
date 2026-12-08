-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2025 Wire Swiss GmbH <opensource@wire.com>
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

module Wire.MockInterpreters.ActivationCodeStore where

import Data.Id
import Data.Map
import Data.Text (pack)
import Data.Text.Ascii qualified as Ascii
import Imports hiding ((!?))
import Polysemy
import Polysemy.State
import Text.Printf (printf)
import Wire.API.User.Activation
import Wire.ActivationCodeStore
  ( ActivationCodeCheck (..),
    ActivationCodeStore (..),
    ActivationKeyRow (..),
    maxAttempts,
  )
import Wire.UserKeyStore (EmailKey)

emailKeyToCode :: EmailKey -> ActivationCode
emailKeyToCode =
  ActivationCode
    . Ascii.unsafeFromText
    . pack
    . printf "%06d"
    . length
    . show

-- | Stored per opaque 'ActivationKey': the stored key text, the associated
-- user, the code and the retries left.
type MockActivationCodes = Map Ascii.AsciiBase64Url (Text, Maybe UserId, ActivationCode, Int32)

inMemoryActivationCodeStoreInterpreter ::
  (Member (State MockActivationCodes) r) =>
  InterpreterFor ActivationCodeStore r
inMemoryActivationCodeStoreInterpreter =
  interpret \case
    LookupActivationCode key -> gets (fmap (\(_, uid, c, _) -> (uid, c)) . (!? fromActivationKey key))
    NewActivationCode key keyText _ uid code -> modify (insert (fromActivationKey key) (keyText, uid, code, maxAttempts))
    DeleteActivationCode key -> modify (delete (fromActivationKey key))
    CheckActivationCode key code -> do
      m <- get
      case m !? fromActivationKey key of
        Nothing -> pure ActivationKeyNotFound
        Just (keyText, uid, c, retries)
          | c == code -> pure $ ActivationCodeMatches (ActivationKeyRow "email" keyText uid)
          | retries >= 1 -> do
              put (insert (fromActivationKey key) (keyText, uid, c, retries - 1) m)
              pure ActivationCodeMismatch
          | otherwise -> pure ActivationRetriesExhausted
    DeleteActivationKey key -> modify (delete (fromActivationKey key))
