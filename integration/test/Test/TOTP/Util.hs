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

-- | A minimal authenticator app, so the integration suite can do what a user
-- with a phone does: scan the @otpauth://@ URI and type in the current code.
--
-- Deliberately independent of the server: no wire-api types, no
-- @Crypto.OTP@ (HOTP truncation is spelled out by hand from RFC 4226 §5.3),
-- no base32 library.  If helper and server shared a bug, every test built on
-- this would pass vacuously; 'testTotpUtilRfc6238Vectors' is what rules that
-- out.
module Test.TOTP.Util
  ( AuthenticatorApp (..),
    parseOtpauthUri,
    base32Decode,
    codeAt,
    codeNow,
    testTotpUtilRfc6238Vectors,
  )
where

import Crypto.Hash.Algorithms (SHA1)
import Crypto.MAC.HMAC (HMAC, hmac)
import qualified Data.Bits as Bits
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSChar8
import Data.List.Split (chunksOf)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.HTTP.Types.URI as HttpUri
import qualified Network.URI as NetUri
import Testlib.Prelude
import Text.Read (readEither)

-- | What an authenticator app stores after scanning a QR code.  SHA1 only:
-- that is all the server issues for now, and all most apps implement.
data AuthenticatorApp = AuthenticatorApp
  { issuer :: String,
    label :: String,
    secret :: ByteString,
    digits :: Int,
    period :: Word64
  }

-- | Parse @otpauth://totp/{issuer}:{label}?secret=..&issuer=..&algorithm=SHA1&digits=..&period=..@.
--
-- Stricter than a real app: every parameter is required (apps default
-- missing ones), so the test notices if the server stops emitting one.
parseOtpauthUri :: String -> Either String AuthenticatorApp
parseOtpauthUri txt = do
  uri <- maybe (Left ("not a URI: " <> txt)) Right (NetUri.parseURI txt)
  unless (NetUri.uriScheme uri == "otpauth:") $
    Left ("scheme is not otpauth: " <> txt)
  unless ((NetUri.uriRegName <$> NetUri.uriAuthority uri) == Just "totp") $
    Left ("type is not totp: " <> txt)
  -- split *before* unescaping: a percent-encoded ':' belongs to the label
  (pathIssuer, label) <- case break (== ':') (drop 1 (NetUri.uriPath uri)) of
    (i, ':' : l) -> Right (NetUri.unEscapeString i, NetUri.unEscapeString l)
    _ -> Left ("label has no issuer prefix: " <> txt)
  let params = HttpUri.parseQuery (BSChar8.pack (NetUri.uriQuery uri))
      param k =
        maybe
          (Left ("missing parameter " <> k <> ": " <> txt))
          (Right . BSChar8.unpack)
          (join (lookup (BSChar8.pack k) params))
  issuer <- param "issuer"
  unless (issuer == pathIssuer) $
    Left ("issuer parameter and label prefix disagree: " <> txt)
  algorithm <- param "algorithm"
  unless (algorithm == "SHA1") $
    Left ("unsupported algorithm " <> algorithm)
  secret <- base32Decode =<< param "secret"
  digits <- readEither =<< param "digits"
  unless (digits >= 6 && digits <= 9) $
    Left ("digits out of range: " <> show digits)
  period <- readEither =<< param "period"
  unless (period > 0) $
    Left "period must be positive"
  pure AuthenticatorApp {..}

-- | Unpadded RFC 4648 base32, case-insensitive.  Padding is rejected (the
-- server never emits it); trailing bits that do not fill a byte are dropped.
base32Decode :: String -> Either String ByteString
base32Decode s = do
  values <- traverse value s
  let bits = concatMap (\v -> [Bits.testBit v i | i <- [4, 3 .. 0]]) values
  pure . BS.pack . map toByte . filter ((== 8) . length) $ chunksOf 8 bits
  where
    alphabet = ['A' .. 'Z'] <> ['2' .. '7']
    value c = maybe (Left ("not base32: " <> show c)) Right (elemIndex (toUpper c) alphabet)
    toByte = foldl' (\acc b -> acc * 2 + bool 0 1 b) 0

-- | The code the app shows at the given Unix time (RFC 6238 §4, RFC 4226 §5.3).
-- Zero-padded: @012345@ must not become @12345@.
codeAt :: AuthenticatorApp -> Word64 -> String
codeAt app unixSeconds = leftPad (show (truncated `mod` (10 ^ app.digits)))
  where
    step = unixSeconds `div` app.period
    counter = BS.pack [fromIntegral (step `Bits.shiftR` (8 * i)) | i <- [7, 6 .. 0]]
    mac = BA.convert (hmac app.secret counter :: HMAC SHA1) :: ByteString
    offset = fromIntegral (BS.last mac Bits..&. 0x0f)
    byteAt i = fromIntegral (BS.index mac (offset + i)) :: Word32
    truncated =
      ((byteAt 0 Bits..&. 0x7f) `Bits.shiftL` 24)
        Bits..|. (byteAt 1 `Bits.shiftL` 16)
        Bits..|. (byteAt 2 `Bits.shiftL` 8)
        Bits..|. byteAt 3
    leftPad c = replicate (app.digits - length c) '0' <> c

-- | The code the app shows right now, by the test runner's clock.
codeNow :: AuthenticatorApp -> App String
codeNow app = codeAt app . floor <$> liftIO getPOSIXTime

-- | RFC 6238 Appendix B, SHA1 column.  Runs without a backend.
testTotpUtilRfc6238Vectors :: (HasCallStack) => App ()
testTotpUtilRfc6238Vectors =
  for_ vectors $ \(time, expected) ->
    codeAt rfcApp time `shouldMatch` expected
  where
    rfcApp =
      AuthenticatorApp
        { issuer = "rfc6238",
          label = "appendix-b",
          secret = BSChar8.pack "12345678901234567890",
          digits = 8,
          period = 30
        }
    vectors =
      [ (59, "94287082"),
        (1111111109, "07081804"),
        (1111111111, "14050471"),
        (1234567890, "89005924"),
        (2000000000, "69279037"),
        (20000000000, "65353130")
      ]
