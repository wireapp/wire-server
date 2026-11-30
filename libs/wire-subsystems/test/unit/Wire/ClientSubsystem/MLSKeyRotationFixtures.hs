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

-- | Key packages for MLS key rotation tests, generated with mls-test-cli
-- (Ed25519 ciphersuite) for fixed client identities:
--
-- > mls-test-cli --store s init -t x509 "${user}:${client}@test.example"
-- > mls-test-cli --store s key-package create
-- > mls-test-cli --store s public-key
--
-- The backend does not check the validity period of the certificates nor the
-- lifetime of the key packages, so these fixtures do not expire.
module Wire.ClientSubsystem.MLSKeyRotationFixtures
  ( rotatedUser,
    rotatedClientLastPrekey,
    x509KeyPackage,
    x509Key,
    basicKeyPackage,
    basicKey,
    otherClientKeyPackage,
    otherClientKey,
  )
where

import Data.ByteString.Base64 qualified as B64
import Data.Id
import Data.UUID qualified as UUID
import Imports
import Wire.API.User.Client.Prekey
import Wire.Util (someLastPrekeys)

-- | The user of the clients of the fixtures.
rotatedUser :: UserId
rotatedUser = Id (fromMaybe (error "invalid UUID") (UUID.fromString "7c9f0f1e-6a0b-4d2c-9a5b-2f4c3a1b0d9e"))

-- | The last prekey of the rotated client: its client id is @cc6e640e296e8bba@.
-- 'otherClientKeyPackage' is for client @abcd@ of the same user.
rotatedClientLastPrekey :: LastPrekey
rotatedClientLastPrekey = case someLastPrekeys of
  lpk : _ -> lpk
  [] -> error "no last prekey"

b64 :: ByteString -> ByteString
b64 = either error id . B64.decode

-- | x509 key package of 'rotatedClient', signed with 'x509Key'
x509KeyPackage :: ByteString
x509KeyPackage =
  b64
    "AAEAASAwJxCqaFADhlVo9aoerxuBgfiwh4UkL0n6IlUEHZT+PCDP03dq9qPplZGlrJjo\
    \mrJqAdMQ5S/VKOmcvTZOGIyvFiCClU9oUgiaPQ6Q6urSi5GT5UyOcGkTcjwn7v2BeA/V\
    \jwACRCpCEzCCAg8wggHBoAMCAQICAQEwBQYDK2VwMEYxLTArBgNVBAMMJDdjOWYwZjFl\
    \LTZhMGItNGQyYy05YTViLTJmNGMzYTFiMGQ5ZTEVMBMGA1UECgwMdGVzdC5leGFtcGxl\
    \MB4XDTI2MTEzMDE3MDkxM1oXDTI3MTEzMDE3MDkxM1owRjEtMCsGA1UEAwwkN2M5ZjBm\
    \MWUtNmEwYi00ZDJjLTlhNWItMmY0YzNhMWIwZDllMRUwEwYDVQQKDAx0ZXN0LmV4YW1w\
    \bGUwKjAFBgMrZXADIQCClU9oUgiaPQ6Q6urSi5GT5UyOcGkTcjwn7v2BeA/Vj6OB0zCB\
    \0DAdBgNVHQ4EFgQUUWbPdeW5rBaQxvZpFnYG9MZiRD0wDwYDVR0TAQH/BAUwAwEB/zAO\
    \BgNVHQ8BAf8EBAMCAQYwgY0GA1UdEQSBhTCBgoZAd2lyZWFwcDovL2ZKOFBIbW9MVFN5\
    \YVd5OU1PaHNObmclMjFjYzZlNjQwZTI5NmU4YmJhQHRlc3QuZXhhbXBsZYY+d2lyZWFw\
    \cDovLyU0MDdjOWYwZjFlLTZhMGItNGQyYy05YTViLTJmNGMzYTFiMGQ5ZUB0ZXN0LmV4\
    \YW1wbGUwBQYDK2VwA0EA80ELR34rI62pNzDrb+9v4Ri+50TmQggrqXGun1hx7eUHe+6X\
    \lq/aVkoS5wf74WqZluf7oFilOL3AUV13wNaBBUITMIICDzCCAcGgAwIBAgIBATAFBgMr\
    \ZXAwRjEtMCsGA1UEAwwkN2M5ZjBmMWUtNmEwYi00ZDJjLTlhNWItMmY0YzNhMWIwZDll\
    \MRUwEwYDVQQKDAx0ZXN0LmV4YW1wbGUwHhcNMjYxMTMwMTcwOTEzWhcNMjcxMTMwMTcw\
    \OTEzWjBGMS0wKwYDVQQDDCQ3YzlmMGYxZS02YTBiLTRkMmMtOWE1Yi0yZjRjM2ExYjBk\
    \OWUxFTATBgNVBAoMDHRlc3QuZXhhbXBsZTAqMAUGAytlcAMhAIKVT2hSCJo9DpDq6tKL\
    \kZPlTI5waRNyPCfu/YF4D9WPo4HTMIHQMB0GA1UdDgQWBBRRZs915bmsFpDG9mkWdgb0\
    \xmJEPTAPBgNVHRMBAf8EBTADAQH/MA4GA1UdDwEB/wQEAwIBBjCBjQYDVR0RBIGFMIGC\
    \hkB3aXJlYXBwOi8vZko4UEhtb0xUU3lhV3k5TU9oc05uZyUyMWNjNmU2NDBlMjk2ZThi\
    \YmFAdGVzdC5leGFtcGxlhj53aXJlYXBwOi8vJTQwN2M5ZjBmMWUtNmEwYi00ZDJjLTlh\
    \NWItMmY0YzNhMWIwZDllQHRlc3QuZXhhbXBsZTAFBgMrZXADQQDzQQtHfisjrak3MOtv\
    \72/hGL7nROZCCCupca6fWHHt5Qd77peWr9pWShLnB/vhapmW5/ugWKU4vcBRXXfA1oEF\
    \AgABCgABAAIABwAFAAMAAAQAAQACAQAAAABrDZ+pAAAAAGt8a7kAQEAbMe3SIEbSLJ/b\
    \TD4IVr/0Q7ai/TGc3LrpRSESQPQMzojSLF/XbXuBdm1EDxR0Fg1vvowKgOQYtrOyN3/N\
    \jRUDAEBAvt2WV+AyfHEZ8yX56jdcDqaamGbzeTgMfwQDwyk48ontFnxquAflDKXViSRK\
    \ojJIG5lDisL8WJpyIO3w9RYzBw=="

-- | signature key of 'x509KeyPackage'
x509Key :: ByteString
x509Key =
  b64 "gpVPaFIImj0OkOrq0ouRk+VMjnBpE3I8J+79gXgP1Y8="

-- | basic key package of 'rotatedClient', signed with 'basicKey'
basicKeyPackage :: ByteString
basicKeyPackage =
  b64
    "AAEAASABKUWZwDnZaNYGUHhS0yKOAmuTjkt47zuMkK9lv+bSHCAiAnLslSkN/qy/GxKz\
    \mHNMtWPS8EsJxNfR+F5JC+WedCBpbN+XqWGNGk4d9zlxFole1qyRqqHgbMv2+BWBvB4v\
    \uwABQEI3YzlmMGYxZS02YTBiLTRkMmMtOWE1Yi0yZjRjM2ExYjBkOWU6Y2M2ZTY0MGUy\
    \OTZlOGJiYUB0ZXN0LmV4YW1wbGUCAAEKAAEAAgAHAAUAAwAABAABAAIBAAAAAGsNn6kA\
    \AAAAa3xruQBAQI590PoYIDqK0t5xomkHosSg+IVEhyg7Ri+s5PARNzY1ua9ZM9r/TF5U\
    \qgsZIxLSfO1aIqDz7DeDAj0hCeAkew8AQEDEvFtg9jyr4imKjsnmNyLz5q0SW7TaQNpz\
    \s4YrJbMfACHqzGZiNKNaeEhDQ/alR7/HqIrszWI0oqs6Nu4ggXED"

-- | signature key of 'basicKeyPackage'
basicKey :: ByteString
basicKey =
  b64 "aWzfl6lhjRpOHfc5cRaJXtaskaqh4GzL9vgVgbweL7s="

-- | x509 key package of 'otherClient', signed with 'otherClientKey'
otherClientKeyPackage :: ByteString
otherClientKeyPackage =
  b64
    "AAEAASDZExiVPEVm5gYKq9BCuPqNTov41A52Fv3kF3rflDfMeSA74uhsE4/hftqC2ZK/\
    \6zryTf6SLkGcH3j+U0P7+nebaiB0O0mD0rrAX6LZnmO37UhHX7fWtHSXEtRJtftKa5K9\
    \vwACRAxCBDCCAgAwggGyoAMCAQICAQEwBQYDK2VwMEYxLTArBgNVBAMMJDdjOWYwZjFl\
    \LTZhMGItNGQyYy05YTViLTJmNGMzYTFiMGQ5ZTEVMBMGA1UECgwMdGVzdC5leGFtcGxl\
    \MB4XDTI2MTEzMDE3MDkxM1oXDTI3MTEzMDE3MDkxM1owRjEtMCsGA1UEAwwkN2M5ZjBm\
    \MWUtNmEwYi00ZDJjLTlhNWItMmY0YzNhMWIwZDllMRUwEwYDVQQKDAx0ZXN0LmV4YW1w\
    \bGUwKjAFBgMrZXADIQB0O0mD0rrAX6LZnmO37UhHX7fWtHSXEtRJtftKa5K9v6OBxDCB\
    \wTAdBgNVHQ4EFgQU4wUqzvVV3nBZNxZLHSWjh+xLB8kwDwYDVR0TAQH/BAUwAwEB/zAO\
    \BgNVHQ8BAf8EBAMCAQYwfwYDVR0RBHgwdoY0d2lyZWFwcDovL2ZKOFBIbW9MVFN5YVd5\
    \OU1PaHNObmclMjFhYmNkQHRlc3QuZXhhbXBsZYY+d2lyZWFwcDovLyU0MDdjOWYwZjFl\
    \LTZhMGItNGQyYy05YTViLTJmNGMzYTFiMGQ5ZUB0ZXN0LmV4YW1wbGUwBQYDK2VwA0EA\
    \RSbI+xmYZp/9BJpqJmsWIRRA7HlVbqknIO7BuW89vDJ3/cCxsZmEhZMmHkbY2DKp+N0V\
    \k7YMaIEogCZavnlCAUIEMIICADCCAbKgAwIBAgIBATAFBgMrZXAwRjEtMCsGA1UEAwwk\
    \N2M5ZjBmMWUtNmEwYi00ZDJjLTlhNWItMmY0YzNhMWIwZDllMRUwEwYDVQQKDAx0ZXN0\
    \LmV4YW1wbGUwHhcNMjYxMTMwMTcwOTEzWhcNMjcxMTMwMTcwOTEzWjBGMS0wKwYDVQQD\
    \DCQ3YzlmMGYxZS02YTBiLTRkMmMtOWE1Yi0yZjRjM2ExYjBkOWUxFTATBgNVBAoMDHRl\
    \c3QuZXhhbXBsZTAqMAUGAytlcAMhAHQ7SYPSusBfotmeY7ftSEdft9a0dJcS1Em1+0pr\
    \kr2/o4HEMIHBMB0GA1UdDgQWBBTjBSrO9VXecFk3FksdJaOH7EsHyTAPBgNVHRMBAf8E\
    \BTADAQH/MA4GA1UdDwEB/wQEAwIBBjB/BgNVHREEeDB2hjR3aXJlYXBwOi8vZko4UEht\
    \b0xUU3lhV3k5TU9oc05uZyUyMWFiY2RAdGVzdC5leGFtcGxlhj53aXJlYXBwOi8vJTQw\
    \N2M5ZjBmMWUtNmEwYi00ZDJjLTlhNWItMmY0YzNhMWIwZDllQHRlc3QuZXhhbXBsZTAF\
    \BgMrZXADQQBFJsj7GZhmn/0EmmomaxYhFEDseVVuqScg7sG5bz28Mnf9wLGxmYSFkyYe\
    \RtjYMqn43RWTtgxogSiAJlq+eUIBAgABCgABAAIABwAFAAMAAAQAAQACAQAAAABrDZ+p\
    \AAAAAGt8a7kAQEBZQD8XY2dcQuUthx4J3/Fif2BW5dozzynPUsRMISwknu7xn0cKbrDe\
    \iNpG9uLr6KBXW3aUFk4I4MsPPscGrjcNAEBAyAJ8Rf1k09NeZHE+Blbwnb5j+k/kryfT\
    \2V8M/a6UwRjTGb1NQDbxIjrEIBeWauBleKhxcDB/QKoB0W04jpAyDw=="

-- | signature key of 'otherClientKeyPackage'
otherClientKey :: ByteString
otherClientKey =
  b64 "dDtJg9K6wF+i2Z5jt+1IR1+31rR0lxLUSbX7SmuSvb8="
