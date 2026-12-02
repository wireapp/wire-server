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

module Testlib.VersionedFed where

import Control.Monad.Reader
import Data.Proxy
import qualified Data.Text as T
import GHC.TypeLits
import System.Environment
import Testlib.PTest
import Testlib.Prelude

data FedDomain n = FedDomain

instance MakesValue (FedDomain 0) where
  make FedDomain = asks (String . T.pack . (.federationV0Domain))

instance MakesValue (FedDomain 1) where
  make FedDomain = asks (String . T.pack . (.federationV1Domain))

instance MakesValue (FedDomain 2) where
  make FedDomain = asks (String . T.pack . (.federationV2Domain))

instance MakesValue (FedDomain 3) where
  make FedDomain = asks (String . T.pack . (.federationV3Domain))

instance MakesValue (FedDomain 4) where
  make FedDomain = asks (String . T.pack . (.federationV4Domain))

instance (KnownNat n) => TestCases (FedDomain n) where
  mkTestCases =
    let v = natVal (Proxy @n)
     in map (fmap (const FedDomain))
          <$> mkFedTestCase ("[domain=fed-v" <> show v <> "]") v

mkFedTestCase :: String -> Integer -> IO [TestCase Integer]
mkFedTestCase name n = do
  v <- lookupEnv $ "ENABLE_FEDERATION_V" <> show n
  if v == Just "1"
    then pure [MkTestCase name n]
    else pure []

data AnyFedDomain = AnyFedDomain {unFedDomain :: Integer}

data FedVersion
  = FedVersionLegacy Integer
  | FedVersionCurrentStable
  | FedVersionCurrentDevelopment
  deriving (Eq, Show)

fedVersionName :: FedVersion -> String
fedVersionName (FedVersionLegacy version) = "fed-v" <> show version
fedVersionName FedVersionCurrentStable = "current-stable"
fedVersionName FedVersionCurrentDevelopment = "current-dev"

-- | Pairs of distinct enabled legacy/current backends
data FedVersionPair = FedVersionPair
  { localFedVersion :: FedVersion,
    remoteFedVersion :: FedVersion
  }

instance TestCases FedVersionPair where
  mkTestCases = do
    legacyCases <- mkTestCases @AnyFedDomain
    -- The pinned v0 worker requires explicit remote-domain registration, which
    -- does not cover the dynamic backends used by these cross-version tests.
    let legacyVersions = [FedVersionLegacy version | MkTestCase _ (AnyFedDomain version) <- legacyCases, version /= 0]
        versions = legacyVersions <> [FedVersionCurrentStable, FedVersionCurrentDevelopment]
    pure
      [ MkTestCase
          ( "[local="
              <> fedVersionName localVersion
              <> "][remote="
              <> fedVersionName remoteVersion
              <> "]"
          )
          (FedVersionPair localVersion remoteVersion)
      | localVersion <- versions,
        remoteVersion <- versions,
        localVersion /= remoteVersion
      ]

instance MakesValue AnyFedDomain where
  make (AnyFedDomain 0) = asks (String . T.pack . (.federationV0Domain))
  make (AnyFedDomain 1) = asks (String . T.pack . (.federationV1Domain))
  make (AnyFedDomain 2) = asks (String . T.pack . (.federationV2Domain))
  make (AnyFedDomain 3) = asks (String . T.pack . (.federationV3Domain))
  make (AnyFedDomain 4) = asks (String . T.pack . (.federationV4Domain))
  make (AnyFedDomain _) = error "invalid federation version"

instance TestCases AnyFedDomain where
  mkTestCases =
    map (fmap AnyFedDomain)
      . concat
      <$> traverse
        (uncurry mkFedTestCase)
        [("[domain=fed-v" <> show v <> "]", v) | v <- [0, 1, 2, 3, 4]]

-- | This can be used as an argument for parametrised tests. It will be bound
-- to at least 'OtherDomain', and optionally to legacy federated domains,
-- according to the values of the corresponding environment variables
-- (@ENABLE_FEDERATION_V0@ and similar). In CI, v0-v2 are disabled by default
-- (see @enabledLegacyFederationVersions@ in the integration Helm chart).
data StaticDomain = StaticDomain | StaticFedDomain Integer
  deriving (Eq)

instance MakesValue StaticDomain where
  make StaticDomain = make OtherDomain
  make (StaticFedDomain n) = make (AnyFedDomain n)

instance TestCases StaticDomain where
  mkTestCases = do
    feds <-
      map (fmap StaticFedDomain)
        . concat
        <$> traverse
          (uncurry mkFedTestCase)
          [("[domain=fed-v" <> show v <> "]", v) | v <- [0, 1, 2, 3, 4]]
    pure $ [MkTestCase "[domain=other]" StaticDomain] <> feds
