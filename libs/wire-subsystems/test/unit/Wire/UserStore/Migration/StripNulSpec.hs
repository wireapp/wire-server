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

module Wire.UserStore.Migration.StripNulSpec (spec) where

import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KeyMap
import Data.CaseInsensitive qualified as CI
import Data.Id
import Data.Text qualified as Text
import Data.Time
import Data.UUID (nil)
import Imports
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Wire.API.PostgresMarshall
import Wire.API.User
import Wire.API.User.RichInfo
import Wire.UserStore.Migration.StripNul
import Wire.UserStore.Migration.Types

spec :: Spec
spec = describe "stripNulFromUserRow" $ do
  prop "does not change or report rows without NUL" $ \(CleanRow row) ->
    changedAndFields (stripNulFromUserRow row) === (descriptive row, [])

  prop "leaves no NUL in the descriptive fields" $ \(NulRow row) ->
    let (name, textStatus, pict, richInfo) = descriptive . fst $ stripNulFromUserRow row
     in counterexample (show (name, textStatus, pict, richInfo)) $
          not (Text.elem '\NUL' name.fromName)
            && not (any (Text.elem '\NUL' . fromTextStatus) textStatus)
            && not (any (valueHasNul . postgresMarshall) pict)
            && not (any (valueHasNul . postgresMarshall) richInfo)

  prop "keeps names and text statuses valid" $ \(NulRow row) ->
    let (name, textStatus, _, _) = descriptive . fst $ stripNulFromUserRow row
     in (mkName name.fromName === Right name)
          .&&. (traverse (mkTextStatus . fromTextStatus) textStatus === Right textStatus)

  it "strips every descriptive field and reports its name" $ do
    let row =
          baseRow
            { name = Name "al\NULice",
              textStatus = textStatusFrom "a\NULway",
              pict = Just $ Pict [KeyMap.fromList [("k\NUL", A.toJSON [A.String "v\NUL", A.object ["n\NUL" A..= A.String "\NULw"]])]],
              richInfo = Just $ mkRichInfoAssocList [RichField "ti\NULtle" "bo\NULss"]
            }
    changedAndFields (stripNulFromUserRow row)
      `shouldBe` ( ( Name "alice",
                     textStatusFrom "away",
                     Just $ Pict [KeyMap.fromList [("k", A.toJSON [A.String "v", A.object ["n" A..= A.String "w"]])]],
                     Just $ mkRichInfoAssocList [RichField "title" "boss"]
                   ),
                   ["name", "text_status", "picture", "rich_info"]
                 )

  it "replaces a name made only of NULs with the default name" $ do
    let (row, fields) = stripNulFromUserRow baseRow {name = Name "\NUL\NUL"}
    row.name `shouldBe` Name "default"
    fields `shouldBe` ["name"]

  it "removes a text status made only of NULs" $ do
    let (row, fields) = stripNulFromUserRow baseRow {textStatus = textStatusFrom "\NUL"}
    row.textStatus `shouldBe` Nothing
    fields `shouldBe` ["text_status"]

  it "keeps the first of the rich info fields whose keys become equal" $ do
    let (row, _) =
          stripNulFromUserRow
            baseRow {richInfo = Just $ mkRichInfoAssocList [RichField "Ti\NULtle" "first", RichField "title" "second"]}
    map (\f -> (CI.original f.richFieldType, f.richFieldValue)) . unRichInfoAssocList <$> row.richInfo
      `shouldBe` Just [("Title", "first")]

  it "drops rich info fields whose value was made only of NULs" $ do
    let (row, fields) =
          stripNulFromUserRow
            baseRow {richInfo = Just $ mkRichInfoAssocList [RichField "a" "\NUL", RichField "b" "x"]}
    row.richInfo `shouldBe` Just (mkRichInfoAssocList [RichField "b" "x"])
    fields `shouldBe` ["rich_info"]

  it "keeps the picture entry whose original key sorts first when keys become equal" $ do
    let (row, _) =
          stripNulFromUserRow
            baseRow {pict = Just $ Pict [KeyMap.fromList [("k\NUL", A.String "second"), ("k", A.String "first")]]}
    row.pict `shouldBe` Just (Pict [KeyMap.fromList [("k", A.String "first")]])

  it "keeps a literal backslash followed by u0000" $ do
    let literal = "\\u0000"
        row =
          baseRow
            { name = Name literal,
              textStatus = textStatusFrom literal,
              pict = Just $ Pict [KeyMap.fromList [("\\u0000", A.String literal)]],
              richInfo = Just $ mkRichInfoAssocList [RichField (CI.mk literal) literal]
            }
    changedAndFields (stripNulFromUserRow row) `shouldBe` (descriptive row, [])

  it "does not touch or report identity fields" $ do
    let sso = Just $ UserScimExternalId "ext\NULid"
        (row, fields) = stripNulFromUserRow baseRow {ssoId = sso}
    row.ssoId `shouldBe` sso
    fields `shouldBe` []

type Descriptive = (Name, Maybe TextStatus, Maybe Pict, Maybe RichInfoAssocList)

descriptive :: UserRowPG -> Descriptive
descriptive row = (row.name, row.textStatus, row.pict, row.richInfo)

changedAndFields :: (UserRowPG, [Text]) -> (Descriptive, [Text])
changedAndFields (row, fields) = (descriptive row, fields)

textStatusFrom :: Text -> Maybe TextStatus
textStatusFrom = either (const Nothing) Just . mkTextStatus

valueHasNul :: A.Value -> Bool
valueHasNul = \case
  A.String t -> Text.elem '\NUL' t
  A.Array vs -> any valueHasNul vs
  A.Object o -> any (\(k, v) -> valueHasNul (A.toJSON k) || valueHasNul v) (KeyMap.toList o)
  _ -> False

newtype NulRow = NulRow UserRowPG

instance Show NulRow where
  show (NulRow row) = show (descriptive row)

instance Arbitrary NulRow where
  arbitrary = NulRow <$> genRow "\NULab\\u0"

newtype CleanRow = CleanRow UserRowPG

instance Show CleanRow where
  show (CleanRow row) = show (descriptive row)

instance Arbitrary CleanRow where
  arbitrary = CleanRow <$> genRow "\SOH \nabAB\\u0\233\65533"

genRow :: [Char] -> Gen UserRowPG
genRow alphabet = do
  name <- Name <$> text
  textStatus <- (textStatusFrom =<<) <$> liftArbitrary text
  pict <- liftArbitrary $ Pict <$> resize 3 (listOf object)
  richInfo <- liftArbitrary $ mkRichInfoAssocList <$> listOf (RichField . CI.mk <$> text <*> text)
  pure baseRow {name, textStatus, pict, richInfo}
  where
    text :: Gen Text
    text = Text.pack <$> (chooseInt (1, 8) >>= flip vectorOf (elements alphabet))

    object :: Gen A.Object
    object = KeyMap.fromList <$> listOf ((,) <$> key <*> value)

    key :: Gen A.Key
    key = fromString . Text.unpack <$> text

    value :: Gen A.Value
    value = oneof [A.String <$> text, A.toJSON <$> resize 3 (listOf text), A.toJSON <$> (KeyMap.singleton <$> key <*> text)]

baseRow :: UserRowPG
baseRow =
  UserRowPG
    { id_ = Id nil,
      accentId = defaultAccentId,
      activated = True,
      country = Nothing,
      email = Nothing,
      emailUnvalidated = Nothing,
      expires = Nothing,
      featureConferenceCalling = Nothing,
      handle = Nothing,
      language = Nothing,
      managedBy = Nothing,
      name = Name "alice",
      password = Nothing,
      providerId = Nothing,
      searchable = Nothing,
      serviceId = Nothing,
      ssoId = Nothing,
      status = Nothing,
      supportedProtocols = Nothing,
      teamId = Nothing,
      textStatus = Nothing,
      userType = UserTypeRegular,
      assets = Nothing,
      virtualBackground = Nothing,
      pict = Nothing,
      richInfo = Nothing,
      createdAt = UTCTime (fromGregorian 2026 1 1) 0
    }
