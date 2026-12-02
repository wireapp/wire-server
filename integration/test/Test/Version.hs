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

module Test.Version where

import API.Brig
import qualified Data.Set as Set
import SetupHelpers
import Testlib.Prelude
import Testlib.VersionedFed (AnyFedDomain)

newtype Versioned' = Versioned' Versioned

-- | This instance is used to generate tests for some of the versions. (Not checking all of them for time efficiency reasons)
instance TestCases Versioned' where
  mkTestCases =
    pure
      [ MkTestCase "[version=unversioned]" (Versioned' Unversioned),
        MkTestCase "[version=versioned]" (Versioned' Versioned),
        MkTestCase "[version=v1]" (Versioned' (ExplicitVersion 1)),
        MkTestCase "[version=v3]" (Versioned' (ExplicitVersion 3)),
        MkTestCase "[version=v6]" (Versioned' (ExplicitVersion 6))
      ]

-- | Used to test endpoints that have changed after version 5
data Version5 = Version5 | NoVersion5

instance TestCases Version5 where
  mkTestCases =
    pure
      [ MkTestCase "[version=versioned]" NoVersion5,
        MkTestCase "[version=v5]" Version5
      ]

withVersion5 :: Version5 -> App a -> App a
withVersion5 Version5 = withAPIVersion 5
withVersion5 NoVersion5 = id

testVersion :: Versioned' -> App ()
testVersion (Versioned' v) = withModifiedBackend
  def {brigCfg = setField "optSettings.setDisabledAPIVersions" ([] :: [String])}
  $ \dom ->
    bindResponse (baseRequest dom Brig v "/api-version" >>= submit "GET") $ \resp -> do
      resp.status `shouldMatchInt` 200
      dev <- resp.json %. "development" & asSet
      supported <- resp.json %. "supported" & asSet
      domain <- resp.json %. "domain" & asString
      federation <- resp.json %. "federation" & asBool

      -- currently there is one development version
      -- it is however theoretically possible to have multiple development versions
      length dev `shouldMatchInt` 1
      domain `shouldMatch` dom
      federation `shouldMatch` True

      unless (null (Set.intersection supported dev))
        $ assertFailure "development and supported versions should not overlap"

testVersionUnsupported :: App ()
testVersionUnsupported = bindResponse (baseRequest OwnDomain Brig (ExplicitVersion 500) "/api-version" >>= submit "GET")
  $ \resp -> do
    resp.status `shouldMatchInt` 404
    resp.json %. "label" `shouldMatch` "unsupported-version"

testFederationAPIVersionEnabled :: App ()
testFederationAPIVersionEnabled = bindResponse (postFederationAPIVersion OwnDomain) $ \resp -> do
  resp.status `shouldMatchInt` 200
  supported <- resp.json %. "supported_versions" & asList >>= traverse asInt
  assertBool "development federation API version should be advertised" $ 6 `elem` supported

testFederationAPIVersionLegacySmoke :: AnyFedDomain -> App ()
testFederationAPIVersionLegacySmoke domain = do
  bindResponse (postFederationAPIVersion domain) $ \resp -> do
    resp.status `shouldMatchInt` 200

  alice <- randomUser OwnDomain def
  bob <- randomUser domain def
  bob' <- getUser alice bob >>= getJSON 200
  bob' %. "qualified_id" `shouldMatch` (bob %. "qualified_id")

testFederationAPIVersionDisabled :: App ()
testFederationAPIVersionDisabled = withModifiedBackend
  def {brigCfg = setField "optSettings.setDisabledFederationAPIVersions" ["development"]}
  $ \domain -> do
    bindResponse (postFederationAPIVersion domain) $ \resp -> do
      resp.status `shouldMatchInt` 200
      supported <- resp.json %. "supported_versions" & asList >>= traverse asInt
      assertBool "disabled development federation API version should not be advertised" $ 6 `notElem` supported
      assertBool "finalized federation API version should be advertised" $ 5 `elem` supported

    bindResponse (postFederationAPIVersionWithVersion domain 6) $ \resp -> do
      resp.status `shouldMatchInt` 404
      resp.json %. "label" `shouldMatch` "unsupported-version"

testFederationAPIVersionDisabledPathVersion :: App ()
testFederationAPIVersionDisabledPathVersion = withModifiedBackend
  def {brigCfg = setField "optSettings.setDisabledFederationAPIVersions" ["development"]}
  $ \domain -> bindResponse (postFederationAPIVersionAtPathVersion domain 6) $ \resp -> do
    resp.status `shouldMatchInt` 404
    resp.json %. "label" `shouldMatch` "unsupported-version"

testFederationAPIVersionDiscoveryWithV2Disabled :: App ()
testFederationAPIVersionDiscoveryWithV2Disabled = withModifiedBackend
  def {brigCfg = setField "optSettings.setDisabledFederationAPIVersions" [2 :: Int]}
  $ \domain -> bindResponse (postFederationAPIVersion domain) $ \resp -> do
    resp.status `shouldMatchInt` 200
    supportedVersions <- resp.json %. "supported_versions" & asList >>= traverse asInt
    legacySupportedVersions <- resp.json %. "supported" & asList >>= traverse asInt
    assertBool "disabled V2 should not be advertised" $ 2 `notElem` supportedVersions
    assertBool "legacy supported versions should remain unchanged" $ legacySupportedVersions == [0, 1]

testVersionDisabled :: App ()
testVersionDisabled = withModifiedBackend
  def {brigCfg = setField "optSettings.setDisabledAPIVersions" ["v2"]}
  $ \domain -> do
    do
      user <- randomUser OwnDomain def
      void $ getSelfWithVersion (ExplicitVersion 2) user >>= getJSON 200

    do
      user <- randomUser domain def
      bindResponse (getSelfWithVersion (ExplicitVersion 2) user) $ \resp -> do
        resp.status `shouldMatchInt` 404
        resp.json %. "label" `shouldMatch` "unsupported-version"

      void $ getSelfWithVersion (ExplicitVersion 1) user >>= getJSON 200
      void $ getSelfWithVersion (ExplicitVersion 3) user >>= getJSON 200
      void $ getSelfWithVersion (ExplicitVersion 4) user >>= getJSON 200
      void $ getSelfWithVersion (ExplicitVersion 5) user >>= getJSON 200
      void $ getSelfWithVersion (ExplicitVersion 6) user >>= getJSON 200
      void $ getSelfWithVersion Unversioned user >>= getJSON 200

testVersionDisabledNotAdvertised :: App ()
testVersionDisabledNotAdvertised = do
  allVersions <- bindResponse (baseRequest OwnDomain Brig Versioned "/api-version" >>= submit "GET") $ \resp ->
    (<>)
      <$> (resp.json %. "development" & asList >>= traverse asInt)
      <*> (resp.json %. "supported" & asList >>= traverse asInt)
  forM_ allVersions testWithVersion
  where
    testWithVersion :: Int -> App ()
    testWithVersion v = withModifiedBackend
      def {brigCfg = setField "optSettings.setDisabledAPIVersions" ["v" <> show v]}
      $ \domain -> do
        bindResponse (getAPIVersion domain) $ \resp -> do
          resp.status `shouldMatchInt` 200
          dev <- resp.json %. "development" & asList >>= traverse asInt
          supported <- resp.json %. "supported" & asList >>= traverse asInt

          assertBool "supported versions should not be empty" $ not (null supported)
          assertBool "the disabled version should not be propagated as dev version" $ v `notElem` dev
          assertBool "the disabled version should not be propagated as supported version" $ v `notElem` supported

testVersionDisabledDevNotAdvertised :: App ()
testVersionDisabledDevNotAdvertised = withModifiedBackend
  def {brigCfg = setField "optSettings.setDisabledAPIVersions" ["development"]}
  $ \domain -> do
    bindResponse (getAPIVersion domain) $ \resp -> do
      resp.status `shouldMatchInt` 200
      dev <- resp.json %. "development" & asList
      supported <- resp.json %. "supported" & asList

      assertBool "supported versions should not be empty" $ not (null supported)
      assertBool "development versions should be empty" $ null dev
