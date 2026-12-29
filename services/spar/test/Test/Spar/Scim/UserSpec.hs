{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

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

module Test.Spar.Scim.UserSpec where

import Arbitrary ()
import Control.Lens ((^.))
import Control.Monad.Except (ExceptT, runExceptT)
import Data.Aeson (Value (Bool))
import Data.Handle (parseHandle)
import Data.HavePendingInvitations
import Data.Id
import Imports
import Polysemy
import Polysemy.Input (Input, runInputConst)
import Polysemy.TinyLog
import qualified SAML2.WebSSO as SAML
import Spar.Options (Opts)
import Spar.Scim.User (deleteScimUser, scimPaginationOffset)
import Spar.Sem.SAMLUserStore
import Spar.Sem.SAMLUserStore.Mem (samlUserStoreToMem)
import System.Logger (Msg)
import Test.Hspec
import Test.QuickCheck
import Test.Spar.Saml.IdPSpec (defaultTestOpts, galleyAccessMock)
import qualified Web.Scim.Class.User as Scim
import qualified Web.Scim.Filter as Scim
import qualified Web.Scim.Schema.Common as Scim
import Web.Scim.Schema.Error
import qualified Web.Scim.Schema.ListResponse as Scim
import qualified Web.Scim.Schema.Meta as Scim
import Web.Scim.Schema.PatchOp
import qualified Web.Scim.Schema.User as Scim
import qualified Web.Scim.Schema.User.Email as Scim.Email
import Wire.API.Pagination (OffsetPage (..))
import Wire.API.User
import Wire.API.User.Scim
import Wire.BrigAPIAccess
import Wire.GalleyAPIAccess (GalleyAPIAccess)
import Wire.IdPConfigStore
import Wire.IdPConfigStore.Mem (idPToMem)
import Wire.IdPConfigStore.Orphans ()
import qualified Wire.ScimExternalIdStore as ScimExternalIdStore
import Wire.ScimExternalIdStore.Mem (scimExternalIdStoreToMem)
import Wire.ScimUserMetaStore
import Wire.ScimUserMetaStore.Mem (scimUserMetaStoreToMem)
import Wire.Sem.Logger (discardLogs)
import Wire.Sem.Logger.TinyLog (discardTinyLogs)
import Wire.Sem.Now (Now)
import Wire.Sem.Now.IO (nowToIO)
import Wire.Sem.Random (Random)
import Wire.Sem.Random.IO (randomToIO)

spec :: Spec
spec = do
  describe "scimPaginationOffset" $ do
    it "normalizes non-positive indices before subtraction" $
      map scimPaginationOffset [minBound, -2147483648, -1, 0, 1] `shouldBe` replicate 5 (Just 0)
    it "supports the largest representable backend offset" $
      scimPaginationOffset 2147483648 `shouldBe` Just maxBound
    it "identifies offsets beyond the backend range" $
      map scimPaginationOffset [2147483649, maxBound] `shouldBe` [Nothing, Nothing]
  deletionSpec
  nulExternalIdSpec

deletionSpec :: Spec
deletionSpec = describe "deleteScimUser" $ do
  it "returns no error when the account was deleted for the first time (or partially)" $ do
    tokenInfo <- generate arbitrary
    acc <- someActiveUser tokenInfo
    r <-
      interpretWithBrigAPIAccessMock
        (mockBrig (withActiveUser acc))
        (deleteUserAndAssertDeletionInSpar acc tokenInfo)
    r `shouldBe` Right ()
  it "is idempotent" $ do
    tokenInfo <- generate arbitrary
    acc <- someActiveUser tokenInfo
    r <-
      interpretWithBrigAPIAccessMock
        (mockBrig (withActiveUser acc))
        (deleteUserAndAssertDeletionInSpar acc tokenInfo)
    r `shouldBe` Right ()
  it "works if there never was an account" $ do
    uid <- generate arbitrary
    tokenInfo <- generate arbitrary
    r <-
      interpretWithBrigAPIAccessMock
        (mockBrig (const Nothing))
        (runExceptT $ deleteScimUser tokenInfo uid)
    r `shouldBe` Right ()
  it "returns no error when there was a partially deleted account" $ do
    uid <- generate arbitrary
    tokenInfo <- generate arbitrary
    r <-
      interpretWithBrigAPIAccessMock
        (mockBrig (const Nothing))
        (runExceptT $ deleteScimUser tokenInfo uid)
    r `shouldBe` Right ()

nulExternalIdSpec :: Spec
nulExternalIdSpec = describe "externalId containing NUL" $ do
  for_ [("with an IdP", True), ("without an IdP", False)] $ \(description, withIdP) ->
    describe description $ do
      it "is rejected on creation" $ do
        (_, result) <- runScim withIdP $ \tokenInfo _ ->
          Scim.postUser tokenInfo (scimUserWithExternalId "new\NULid")
        void result `shouldBe` Left nulRejected

      it "is rejected on update to a different value" $ do
        (stored, result) <- runScim withIdP $ \tokenInfo uid ->
          Scim.putUser tokenInfo uid (scimUserWithExternalId "new\NULid")
        void result `shouldBe` Left nulRejected
        externalIdOf stored `shouldBe` Just "old\NULid"

      it "is accepted on update when unchanged" $ do
        (stored, result) <- runScim withIdP $ \tokenInfo uid ->
          Scim.putUser tokenInfo uid (scimUserWithExternalId "old\NULid") {Scim.displayName = Just "New Name"}
        fmap scimExternalIdOf result `shouldBe` Right (Just "old\NULid")
        externalIdOf stored `shouldBe` Just "old\NULid"
        userDisplayName stored `shouldBe` Name "New Name"

      it "does not prevent deactivation" $ do
        (stored, result) <- runScim withIdP $ \tokenInfo uid ->
          Scim.patchUser tokenInfo uid deactivate
        void result `shouldBe` Right ()
        userStatus stored `shouldBe` Suspended

      it "does not hide that a user does not exist" $ do
        unknown <- generate arbitrary
        (_, result) <- runScim withIdP $ \tokenInfo _ ->
          Scim.putUser tokenInfo unknown (scimUserWithExternalId "new\NULid")
        void result `shouldBe` Left (notFound "User" (idToText unknown))

      it "can still be read, found and listed" $ do
        (_, result) <- runScim withIdP $ \tokenInfo uid -> do
          single <- Scim.getUser tokenInfo uid
          found <- Scim.getUsers tokenInfo (Just externalIdFilter) Nothing Nothing
          listed <- Scim.getUsers tokenInfo Nothing Nothing Nothing
          pure $ map scimExternalIdOf (single : found.resources <> listed.resources)
        result `shouldBe` Right (replicate 3 (Just "old\NULid"))

      it "can still be corrected" $ do
        (stored, result) <- runScim withIdP $ \tokenInfo uid ->
          Scim.putUser tokenInfo uid (scimUserWithExternalId "corrected")
        fmap scimExternalIdOf result `shouldBe` Right (Just "corrected")
        externalIdOf stored `shouldBe` Just "corrected"

      it "can still be deleted" $ do
        (_, result) <- runScim withIdP (Scim.deleteUser @SparTag)
        result `shouldBe` Right ()
  where
    nulRejected :: ScimError
    nulRejected = badRequest InvalidValue (Just "externalId must not contain the NUL character")

    deactivate :: PatchOp SparTag
    deactivate =
      PatchOp [Operation Replace (Just (NormalPath (Scim.topLevelAttrPath "active"))) (Just (Bool False))]

    externalIdOf :: User -> Maybe Text
    externalIdOf user = scimExternalId ManagedByScim =<< userSSOId user

    scimExternalIdOf :: Scim.StoredUser SparTag -> Maybe Text
    scimExternalIdOf = Scim.externalId . Scim.value . Scim.thing

    externalIdFilter :: Scim.Filter
    externalIdFilter =
      Scim.FilterAttrCompare (Scim.AttrPath Nothing "externalId" Nothing) Scim.OpEq (Scim.ValString "old\NULid")

    scimUserWithExternalId :: Text -> Scim.User SparTag
    scimUserWithExternalId externalId =
      (Scim.empty @SparTag userSchemas "some-handle" (ScimUserExtra mempty))
        { Scim.externalId = Just externalId,
          Scim.displayName = Just "Some User",
          Scim.emails = [Scim.Email.Email Nothing (Scim.Email.EmailAddress (fromJust (emailAddressText "someone@wire.com"))) Nothing]
        }

type ScimEffs =
  '[ BrigAPIAccess,
     GalleyAPIAccess,
     Input Opts,
     Random,
     Now,
     Logger String,
     IdPConfigStore,
     SAMLUserStore,
     ScimUserMetaStore,
     ScimExternalIdStore.ScimExternalIdStore,
     Logger (Msg -> Msg),
     Embed IO,
     Final IO
   ]

-- | Run a SCIM action against a stored user whose externalId contains NUL.
runScim ::
  Bool ->
  (ScimTokenInfo -> UserId -> ExceptT ScimError (Sem ScimEffs) a) ->
  IO (User, Either ScimError a)
runScim withIdP action = do
  idp <- generate arbitrary
  someTokenInfo :: ScimTokenInfo <- generate arbitrary
  activeUser <- someActiveUser someTokenInfo
  let tokenInfo = (someTokenInfo :: ScimTokenInfo) {stiIdP = guard withIdP $> (idp ^. SAML.idpId)}
      email = fromJust (emailAddressText "someone@wire.com")
      user = activeUser {userIdentity = Just (SSOIdentity (UserScimExternalId "old\NULid") (Just email)), userManagedBy = ManagedByScim}
  userRef <- newIORef user
  result <-
    runFinal
      . embedToFinal @IO
      . discardTinyLogs
      . ignoringState scimExternalIdStoreToMem
      . ignoringState scimUserMetaStoreToMem
      . ignoringState samlUserStoreToMem
      . ignoringState idPToMem
      . discardLogs
      . nowToIO
      . randomToIO
      . runInputConst defaultTestOpts
      . galleyAccessMock
      . mockStoredUser userRef
      $ do
        insertConfig idp
        ScimExternalIdStore.insert tokenInfo.stiTeam "old\NULid" (userId user)
        runExceptT $ action tokenInfo (userId user)
  (,result) <$> readIORef userRef

mockStoredUser ::
  (Member (Embed IO) r) =>
  IORef User ->
  Sem (BrigAPIAccess ': r) a ->
  Sem r a
mockStoredUser userRef = interpret $ \case
  GetAccount _ uid -> do
    user <- readIORef userRef
    pure $ guard (uid == userId user) $> user
  GetScimUsersPaginated {} -> do
    user <- readIORef userRef
    pure $ Just OffsetPage {results = [user], totalResults = 1}
  GetRichInfo _ -> pure mempty
  GetDefaultUserLocale -> userLocale <$> readIORef userRef
  GetStatusMaybe _ -> Just . userStatus <$> readIORef userRef
  SetSSOId _ ssoId ->
    modifyIORef userRef $ \user -> user {userIdentity = Just (SSOIdentity ssoId (emailIdentity =<< userIdentity user))}
  SetLocale _ _ -> pure ()
  SetName _ name -> modifyIORef userRef $ \user -> user {userDisplayName = name}
  SetStatus _ status -> modifyIORef userRef $ \user -> user {userStatus = status}
  Wire.BrigAPIAccess.DeleteUser _ -> pure ()
  _ -> do
    liftIO $ expectationFailure "Unexpected effect (call to brig)"
    error "Throw error here to avoid implementation of all cases."

deleteUserAndAssertDeletionInSpar ::
  forall (r :: EffectRow).
  ( Members
      '[ Logger (Msg -> Msg),
         BrigAPIAccess,
         ScimExternalIdStore.ScimExternalIdStore,
         ScimUserMetaStore,
         SAMLUserStore,
         IdPConfigStore,
         Embed IO
       ]
      r
  ) =>
  User ->
  ScimTokenInfo ->
  Sem r (Either ScimError ())
deleteUserAndAssertDeletionInSpar acc tokenInfo = do
  let tid = tokenInfo.stiTeam
      email = (fromJust . emailIdentity . fromJust . userIdentity) acc
      uid = userId acc
  ScimExternalIdStore.insert tid (fromEmail email) uid
  r <- runExceptT $ deleteScimUser tokenInfo uid
  lr <- ScimExternalIdStore.lookup tid (fromEmail email)
  liftIO $ lr `shouldBe` Nothing
  pure r

type EffsWithoutBrigAPIAccess =
  '[ IdPConfigStore,
     SAMLUserStore,
     ScimUserMetaStore,
     ScimExternalIdStore.ScimExternalIdStore,
     Logger (Msg -> Msg),
     Embed IO,
     Final IO
   ]

interpretWithBrigAPIAccessMock ::
  ( Sem (BrigAPIAccess ': EffsWithoutBrigAPIAccess) a ->
    Sem EffsWithoutBrigAPIAccess a
  ) ->
  Sem (BrigAPIAccess ': EffsWithoutBrigAPIAccess) a ->
  IO a
interpretWithBrigAPIAccessMock mock =
  runFinal
    . embedToFinal @IO
    . discardTinyLogs
    . ignoringState scimExternalIdStoreToMem
    . ignoringState scimUserMetaStoreToMem
    . ignoringState samlUserStoreToMem
    . ignoringState idPToMem
    . mock

ignoringState :: (Functor f) => (a -> f (c, b)) -> a -> f b
ignoringState f = fmap snd . f

mockBrig ::
  forall (r :: EffectRow) a.
  (Member (Embed IO) r) =>
  (UserId -> Maybe User) ->
  Sem (BrigAPIAccess ': r) a ->
  Sem r a
mockBrig lookup_user = interpret $ \case
  (GetAccount WithPendingInvitations uid) -> pure $ lookup_user uid
  (Wire.BrigAPIAccess.DeleteUser _) -> pure ()
  _ -> do
    liftIO $ expectationFailure $ "Unexpected effect (call to brig)"
    error "Throw error here to avoid implementation of all cases."

withActiveUser :: User -> UserId -> Maybe User
withActiveUser acc uid =
  if uid == userId acc
    then Just acc
    else Nothing

someActiveUser :: ScimTokenInfo -> IO User
someActiveUser tokenInfo = do
  user <- generate arbitrary
  pure $
    user
      { userDisplayName = Name "Some User",
        userEmailUnvalidated = Nothing,
        userAccentId = defaultAccentId,
        userStatus = Active,
        userPict = noPict,
        userAssets = [],
        userVirtualBackground = Nothing,
        userHandle = parseHandle "some-handle",
        userIdentity = (Just . EmailIdentity . fromJust . emailAddressText) "someone@wire.com",
        userTeam = Just $ tokenInfo.stiTeam
      }
