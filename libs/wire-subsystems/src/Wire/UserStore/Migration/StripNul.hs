{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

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

module Wire.UserStore.Migration.StripNul
  ( stripNulFromUserRow,
  )
where

import Data.Aeson qualified as A
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.CaseInsensitive qualified as CI
import Data.Text qualified as Text
import Imports
import Wire.API.User
import Wire.API.User.RichInfo
import Wire.UserStore.Migration.Types

-- | PostgreSQL can store NUL neither in @text@ nor in @jsonb@. Remove it from
-- the descriptive fields and return the names of the fields that changed.
-- Identity and credential fields are deliberately left alone.
stripNulFromUserRow :: UserRowPG -> (UserRowPG, [Text])
stripNulFromUserRow user = (stripped, changedFields)
  where
    stripped :: UserRowPG
    stripped =
      user
        { name = stripName user.name,
          textStatus = stripTextStatus =<< user.textStatus,
          pict = stripPict <$> user.pict,
          richInfo = stripRichInfo <$> user.richInfo
        }

    changedFields :: [Text]
    changedFields =
      ["name" | stripped.name /= user.name]
        <> ["text_status" | stripped.textStatus /= user.textStatus]
        <> ["picture" | stripped.pict /= user.pict]
        <> ["rich_info" | stripped.richInfo /= user.richInfo]

stripText :: Text -> Text
stripText = Text.filter (/= '\NUL')

hasNul :: Text -> Bool
hasNul = Text.elem '\NUL'

-- | A name must not be empty, so one made only of NULs becomes the name that
-- the user stores already use for users without one.
stripName :: Name -> Name
stripName name
  | hasNul name.fromName =
      let stripped = stripText name.fromName
       in if Text.null stripped then Name "default" else Name stripped
  | otherwise = name

stripTextStatus :: TextStatus -> Maybe TextStatus
stripTextStatus status
  | hasNul (fromTextStatus status) = either (const Nothing) Just . mkTextStatus . stripText $ fromTextStatus status
  | otherwise = Just status

stripPict :: Pict -> Pict
stripPict = Pict . map stripObject . fromPict

-- | If keys become equal, the entry whose original key sorts first wins.
stripObject :: A.Object -> A.Object
stripObject =
  KeyMap.fromListWith (\_ kept -> kept)
    . map (bimap (Key.fromText . stripText . Key.toText) stripValue)
    . KeyMap.toAscList

stripValue :: A.Value -> A.Value
stripValue = \case
  A.String t -> A.String (stripText t)
  A.Array vs -> A.Array (stripValue <$> vs)
  A.Object o -> A.Object (stripObject o)
  v -> v

stripRichInfo :: RichInfoAssocList -> RichInfoAssocList
stripRichInfo = mkRichInfoAssocList . map stripField . unRichInfoAssocList
  where
    stripField :: RichField -> RichField
    stripField field =
      RichField
        { richFieldType = CI.mk . stripText $ CI.original field.richFieldType,
          richFieldValue = stripText field.richFieldValue
        }
