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

module MLS.Util where

import API.Brig
import API.BrigCommon
import API.Galley
import Control.Applicative
import Control.Concurrent.Async hiding (link)
import Control.Monad
import Control.Monad.Catch
import Control.Monad.Codensity
import Control.Monad.Cont
import Control.Monad.Reader
import Control.Monad.Trans.Maybe
import Crypto.Error (throwCryptoErrorIO)
import qualified Crypto.PubKey.Ed25519 as Ed25519
import qualified Data.Aeson as Aeson
import Data.Bits (shiftR, (.|.))
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Char8 as C8
import Data.Default
import Data.Foldable
import Data.Function
import qualified Data.Map as Map
import Data.Maybe
import qualified Data.Set as Set
import qualified Data.Text.Encoding as T
import Data.Traversable
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDV4
import GHC.Stack
import Notifications
import SetupHelpers (randomUUIDString)
import System.Directory
import System.Environment (lookupEnv)
import System.Exit
import System.FilePath
import System.IO hiding (print, putStrLn)
import System.IO.Error (isAlreadyExistsError)
import System.IO.Temp
import System.Posix.Files
import System.Process
import Testlib.Assertions
import Testlib.HTTP
import Testlib.JSON
import Testlib.Prelude
import Testlib.Printing

mkClientIdentity :: (MakesValue u, MakesValue c) => u -> c -> App ClientIdentity
mkClientIdentity u c = do
  (domain, user) <- objQid u
  client <- c %. "id" & asString
  pure $ ClientIdentity {domain = domain, user = user, client = client}

cid2Str :: ClientIdentity -> String
cid2Str cid = cid.user <> ":" <> cid.client <> "@" <> cid.domain

hid2Str :: String -> String
hid2Str hid = "history-client:" <> hid

mem2Str :: GroupMember -> String
mem2Str = \case
  RegularClient cid -> cid2Str cid
  HistoryClient hid -> hid2Str hid

data MessagePackage = MessagePackage
  { sender :: ClientIdentity,
    convId :: ConvId,
    message :: ByteString,
    welcome :: Maybe ByteString,
    groupInfo :: Maybe ByteString,
    appMessage :: Maybe ByteString
  }
  deriving stock (Eq, Show)

toRandomFile :: ByteString -> App FilePath
toRandomFile bs = do
  p <- randomFileName
  liftIO $ BS.writeFile p bs
  pure p

randomFileName :: App FilePath
randomFileName = do
  bd <- getBaseDir
  (bd </>) . UUID.toString <$> liftIO UUIDV4.nextRandom

mlscli :: (HasCallStack) => Maybe ConvId -> Ciphersuite -> ClientIdentity -> [String] -> Maybe ByteString -> App ByteString
mlscli mConvId cs cid = mlscliGroupMem mConvId cs (RegularClient cid)

mlscliGroupMem :: (HasCallStack) => Maybe ConvId -> Ciphersuite -> GroupMember -> [String] -> Maybe ByteString -> App ByteString
mlscliGroupMem mConvId cs groupMem args mbstdin = do
  groupOut <- randomFileName
  let substOut = argSubst "<group-out>" groupOut
  let scheme = csSignatureScheme cs

  gs <- case groupMem of
    RegularClient cid -> getClientGroupState cid
    HistoryClient hid -> do
      convId <- assertOne mConvId
      state <- getMLSState
      let keyStore = Map.findWithDefault mempty (convId, hid) state.historyClientState
      pure $ ClientGroupState mempty keyStore BasicCredentialType

  substIn <- case flip Map.lookup gs.groups =<< mConvId of
    Nothing -> pure id
    Just groupData -> do
      fn <- toRandomFile groupData
      pure (argSubst "<group-in>" fn)
  store <- case Map.lookup scheme gs.keystore of
    Nothing -> do
      bd <- getBaseDir
      liftIO (createDirectory (bd </> mem2Str groupMem))
        `catch` \e ->
          if (isAlreadyExistsError e)
            then pure () -- creates a file per signature scheme
            else throwM e

      -- initialise new keystore
      path <- randomFileName
      ctype <- make gs.credType & asString
      void $ runCli path ["init", "--ciphersuite", cs.code, "-t", ctype, mem2Str groupMem] Nothing
      pure path
    Just s -> toRandomFile s

  let args' = map (substIn . substOut) args
  for_ args' $ \arg ->
    when (arg `elem` ["<group-in>", "<group-out>"]) $
      assertFailure ("Unbound arg: " <> arg)

  out <- runCli store args' mbstdin
  setGroup <- do
    groupOutWritten <- liftIO $ doesFileExist groupOut
    case (groupOutWritten, mConvId) of
      (True, Just convId) -> do
        groupData <- liftIO (BS.readFile groupOut)
        pure $ \x -> x {groups = Map.insert convId groupData x.groups}
      (True, Nothing) -> do
        print $ colored red "mls-test-cli: Group was written but no convId was provided, this probably indicates something is going to go wrong in this test."
        print =<< liftIO (prettierCallStack callStack)
        pure id
      _ -> pure id
  storeData <- liftIO (BS.readFile store)
  let setStore x = x {keystore = Map.insert scheme storeData x.keystore}

  case groupMem of
    RegularClient cid -> setClientGroupState cid (setGroup (setStore gs))
    HistoryClient hid -> do
      convId <- assertOne mConvId
      modifyMLSState $ \s ->
        s {historyClientState = Map.alter (Just . Map.insert scheme storeData . fromMaybe mempty) (convId, hid) s.historyClientState}

  pure out

runCli :: (HasCallStack) => FilePath -> [String] -> Maybe ByteString -> App ByteString
runCli store args mStdin =
  do
    cli <- liftIO $ fromMaybe "mls-test-cli" . find notNullOrWS <$> lookupEnv "MLS_TEST_CLI"
    spawn
      ( proc
          cli
          ( ["--store", store]
              <> args
          )
      )
      mStdin
  where
    notNullOrWS str = not $ null str || all isSpace str

argSubst :: String -> String -> String -> String
argSubst from to_ s =
  if s == from then to_ else s

createWireClient :: (MakesValue u, HasCallStack) => u -> AddClient -> App ClientIdentity
createWireClient u clientArgs = do
  addClient u clientArgs
    >>= getJSON 201
    >>= mkClientIdentity u

data InitMLSClient = InitMLSClient
  { credType :: CredentialType,
    clientArgs :: AddClient,
    ciphersuites :: [Ciphersuite]
  }

instance Default InitMLSClient where
  def = InitMLSClient {credType = BasicCredentialType, clientArgs = def, ciphersuites = [def]}

initMLSClient :: InitMLSClient -> ClientIdentity -> App Value
initMLSClient opts cid = do
  setClientGroupState cid def {credType = opts.credType}

  -- set public key
  suitePKeys <- for opts.ciphersuites $ \ciphersuite -> (ciphersuite,) <$> mlscli Nothing ciphersuite cid ["public-key"] Nothing
  let keys =
        object
          [ csSignatureScheme ciphersuite .= T.decodeUtf8 (Base64.encode pkey)
          | (ciphersuite, pkey) <- suitePKeys
          ]
  bindResponse
    ( updateClient
        cid
        def
          { mlsPublicKeys = Just keys
          }
    )
    $ \resp -> resp.status `shouldMatchInt` 200

  pure keys

-- | Create new mls client and register with backend.
createMLSClient :: (MakesValue u, HasCallStack) => InitMLSClient -> u -> App ClientIdentity
createMLSClient opts u = do
  cid <- createWireClient u opts.clientArgs
  void $ initMLSClient opts cid
  pure cid

-- | create and upload to backend
uploadNewKeyPackage :: (HasCallStack) => Ciphersuite -> ClientIdentity -> App String
uploadNewKeyPackage suite cid = do
  (kp, ref) <- generateKeyPackage cid suite

  -- upload key package
  bindResponse (uploadKeyPackages cid [kp]) $ \resp ->
    resp.status `shouldMatchInt` 201

  pure ref

generateKeyPackage :: (HasCallStack) => ClientIdentity -> Ciphersuite -> App (ByteString, String)
generateKeyPackage cid suite = do
  kp <- mlscli Nothing suite cid ["key-package", "create", "--ciphersuite", suite.code] Nothing
  ref <- B8.unpack . Base64.encode <$> mlscli Nothing suite cid ["key-package", "ref", "-"] (Just kp)
  fp <- keyPackageFile (cid2Str cid) ref
  liftIO $ BS.writeFile fp kp
  pure (kp, ref)

generateHistoryClient :: (HasCallStack) => ConvId -> Ciphersuite -> App (ByteString, String, String)
generateHistoryClient convId suite = do
  hid <- randomUUIDString
  kp <- mlscliGroupMem (Just convId) suite (HistoryClient hid) ["key-package", "create", "--ciphersuite", suite.code] Nothing
  ref <- B8.unpack . Base64.encode <$> mlscliGroupMem (Just convId) suite (HistoryClient hid) ["key-package", "ref", "-"] (Just kp)
  fp <- keyPackageFile (hid2Str hid) ref
  liftIO $ BS.writeFile fp kp
  pure (kp, ref, hid)

-- | Create conversation and corresponding group.
createNewGroup :: (HasCallStack) => Ciphersuite -> ClientIdentity -> App ConvId
createNewGroup cs cid = createNewGroupWith cs cid defMLS

-- | Create conversation and corresponding group.
createNewGroupWith :: (HasCallStack) => Ciphersuite -> ClientIdentity -> CreateConv -> App ConvId
createNewGroupWith cs cid cc = do
  conv <- postConversation cid cc {protocol = "mls"} >>= getJSON 201
  convId <- objConvId conv
  createGroup cs cid convId
  pure convId

-- | Retrieve self conversation and create the corresponding group.
createSelfGroup :: (HasCallStack) => Ciphersuite -> ClientIdentity -> App (String, Value)
createSelfGroup cs cid = do
  conv <- getSelfConversation cid >>= getJSON 200
  convId <- objConvId conv
  groupId <- conv %. "group_id" & asString
  createGroup cs cid convId
  pure (groupId, conv)

createGroup :: Ciphersuite -> ClientIdentity -> ConvId -> App ()
createGroup cs cid convId = do
  let Just groupId = convId.groupId
  modifyMLSState $ \s ->
    let mlsConv =
          MLSConv
            { members = Set.singleton cid,
              newMembers = mempty,
              memberUsers = Set.singleton cid.qualifiedUserId,
              membersToBeRemoved = mempty,
              groupId,
              convId = convId,
              epoch = 0,
              ciphersuite = cs
            }
     in s {convs = Map.insert convId mlsConv s.convs}
  keys <- getMLSPublicKeys cid.qualifiedUserId >>= getJSON 200
  resetClientGroup cs cid groupId convId keys

deleteGroup :: ConvId -> App MLSConv
deleteGroup convId = do
  mlsConv <- getMLSConv convId
  let allClients = mlsConv.members <> mlsConv.newMembers <> mlsConv.membersToBeRemoved
  modifyMLSState $ \s ->
    s
      { convs = Map.delete convId s.convs,
        clientGroupState = Map.filterWithKey (\k _ -> Set.member k allClients) s.clientGroupState
      }
  pure mlsConv

resetGroup :: ClientIdentity -> ConvId -> String -> App ConvId
resetGroup cid convId groupId = do
  mlsConv <- deleteGroup convId
  let convId' = convId {groupId = Just groupId} :: ConvId
  createGroup mlsConv.ciphersuite cid convId'
  pure convId'

createSubConv :: (HasCallStack) => Ciphersuite -> ConvId -> ClientIdentity -> String -> App ()
createSubConv cs convId cid subId = do
  sub <- getSubConversation cid convId subId >>= getJSON 200
  subConvId <- objConvId sub
  createGroup cs cid subConvId
  void $ createPendingProposalCommit subConvId cid >>= sendAndConsumeCommitBundle

createOne2OneSubConv :: (HasCallStack, MakesValue keys) => Ciphersuite -> ConvId -> ClientIdentity -> String -> keys -> App ()
createOne2OneSubConv cs convId cid subId keys = do
  sub <- getSubConversation cid convId subId >>= getJSON 200
  subConvId <- objConvId sub
  resetOne2OneGroupGeneric cs cid sub keys
  void $ createPendingProposalCommit subConvId cid >>= sendAndConsumeCommitBundle

-- | An MLS 1:1 group is not created by a client: the backend derives
-- the group id and only materialises the conversation on the first
-- commit.  So in place of 'createGroup', 'resetOne2OneGroup' points
-- the test's MLS state at that group id (this client as the only
-- member, epoch 0) and has mls-cli create the group with the
-- backend's removal key from @public_keys@ of the conversation, which
-- is what makes the backend an accepted external sender.
resetOne2OneGroup :: (HasCallStack, MakesValue one2OneConv) => Ciphersuite -> ClientIdentity -> one2OneConv -> App ()
resetOne2OneGroup cs cid one2OneConv =
  resetOne2OneGroupGeneric cs cid (one2OneConv %. "conversation") (one2OneConv %. "public_keys")

-- | Useful when keys are to be taken from main conv and the conv here is the subconv
resetOne2OneGroupGeneric :: (HasCallStack, MakesValue conv, MakesValue keys) => Ciphersuite -> ClientIdentity -> conv -> keys -> App ()
resetOne2OneGroupGeneric cs cid conv keys = do
  convId <- objConvId conv
  groupId <- conv %. "group_id" & asString
  modifyMLSState $ \s ->
    let newMLSConv =
          MLSConv
            { members = Set.singleton cid,
              newMembers = mempty,
              memberUsers = Set.singleton cid.qualifiedUserId,
              membersToBeRemoved = mempty,
              groupId = groupId,
              convId = convId,
              epoch = 0,
              ciphersuite = cs
            }
        resetConv old new =
          old
            { groupId = new.groupId,
              convId = new.convId,
              members = new.members,
              memberUsers = new.memberUsers,
              newMembers = new.newMembers,
              epoch = new.epoch
            }
     in s {convs = Map.insertWith resetConv convId newMLSConv s.convs}

  resetClientGroup cs cid groupId convId keys

resetClientGroup :: (HasCallStack, MakesValue keys) => Ciphersuite -> ClientIdentity -> String -> ConvId -> keys -> App ()
resetClientGroup cs cid gid convId keys = do
  removalKey <- asByteString $ keys %. ("removal." <> csSignatureScheme cs)
  void $
    mlscli
      (Just convId)
      cs
      cid
      [ "group",
        "create",
        "--removal-key",
        "-",
        "--group-out",
        "<group-out>",
        "--ciphersuite",
        cs.code,
        gid
      ]
      (Just removalKey)

keyPackageFile :: (HasCallStack) => String -> String -> App FilePath
keyPackageFile name ref = do
  let ref' = map urlSafe ref
  bd <- getBaseDir
  pure $ bd </> name </> ref'
  where
    urlSafe '+' = '-'
    urlSafe '/' = '_'
    urlSafe c = c

unbundleKeyPackages :: (HasCallStack) => Value -> App [(ClientIdentity, ByteString)]
unbundleKeyPackages bundle = do
  let entryIdentity be = do
        d <- be %. "domain" & asString
        u <- be %. "user" & asString
        c <- be %. "client" & asString
        pure $ ClientIdentity {domain = d, user = u, client = c}

  bundleEntries <- bundle %. "key_packages" & asList
  for bundleEntries $ \be -> do
    kp64 <- be %. "key_package" & asString
    kp <- assertOne . toList . Base64.decode . B8.pack $ kp64
    cid <- entryIdentity be
    pure (cid, kp)

-- | Claim keypackages and create a commit/welcome pair on a given client.
-- Note that this alters the state of the group immediately. If we want to test
-- a scenario where the commit is rejected by the backend, we can restore the
-- group to the previous state by using an older version of the group file.
createAddCommit :: (HasCallStack) => ClientIdentity -> ConvId -> [Value] -> App MessagePackage
createAddCommit cid convId users = do
  conv <- getMLSConv convId
  kps <- fmap concat . for users $ \user -> do
    bundle <- claimKeyPackages conv.ciphersuite cid user >>= getJSON 200
    unbundleKeyPackages bundle
  createAddCommitWithKeyPackages cid convId kps Nothing

withTempKeyPackageFile :: ByteString -> ContT a App FilePath
withTempKeyPackageFile bs = do
  bd <- lift getBaseDir
  ContT $ \k ->
    bracket
      (liftIO (openBinaryTempFile bd "kp"))
      (\(fp, _) -> liftIO (removeFile fp))
      $ \(fp, h) -> do
        liftIO $ BS.hPut h bs `finally` hClose h
        k fp

createAddCommitWithHistoryClient :: (HasCallStack) => ClientIdentity -> ConvId -> [Value] -> App (MessagePackage, String)
createAddCommitWithHistoryClient cid convId users = do
  conv <- getMLSConv convId
  kps <- fmap concat . for users $ \user -> do
    bundle <- claimKeyPackages conv.ciphersuite cid user >>= getJSON 200
    unbundleKeyPackages bundle
  (hckp, _, hid) <- generateHistoryClient convId conv.ciphersuite
  mp <- createAddCommitWithKeyPackages cid convId kps (Just hckp)
  pure (mp, hid)

createAddCommitWithKeyPackages ::
  (HasCallStack) =>
  ClientIdentity ->
  ConvId ->
  [(ClientIdentity, ByteString)] ->
  Maybe ByteString ->
  App MessagePackage
createAddCommitWithKeyPackages cid convId clientsAndKeyPackages hckp = do
  bd <- getBaseDir
  welcomeFile <- liftIO $ emptyTempFile bd "welcome"
  giFile <- liftIO $ emptyTempFile bd "gi"
  Just conv <- Map.lookup convId . (.convs) <$> getMLSState

  commit <- runContT (traverse withTempKeyPackageFile (maybeToList hckp <> fmap snd clientsAndKeyPackages)) $ \kpFiles ->
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ( [ "member",
          "add",
          "--group",
          "<group-in>",
          "--welcome-out",
          welcomeFile,
          "--group-info-out",
          giFile,
          "--group-out",
          "<group-out>"
        ]
          <> kpFiles
      )
      Nothing

  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            ( \oldConvState ->
                oldConvState {newMembers = Set.fromList (map fst clientsAndKeyPackages)}
            )
            convId
            mls.convs
      }

  welcome <- liftIO $ BS.readFile welcomeFile
  gi <- liftIO $ BS.readFile giFile
  pure $
    MessagePackage
      { sender = cid,
        convId = convId,
        message = commit,
        welcome = Just welcome,
        groupInfo = Just gi,
        appMessage = Nothing
      }

createRemoveCommit :: (HasCallStack) => ClientIdentity -> ConvId -> [ClientIdentity] -> App MessagePackage
createRemoveCommit cid convId targets = createRemoveCommitGroupMember cid convId (fmap RegularClient targets)

createRemoveCommitGroupMember :: (HasCallStack) => ClientIdentity -> ConvId -> [GroupMember] -> App MessagePackage
createRemoveCommitGroupMember cid convId targets = do
  bd <- getBaseDir
  welcomeFile <- liftIO $ emptyTempFile bd "welcome"
  giFile <- liftIO $ emptyTempFile bd "gi"

  groupStateMap <- do
    gs <- getClientGroupState cid
    groupData <- assertJust "Group state not initialised" (Map.lookup convId gs.groups)
    Map.fromList <$> readGroupState groupData
  let indices = map (fromMaybe (error "could not find target") . flip Map.lookup groupStateMap) targets

  conv <- getMLSConv convId

  commit <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ( [ "member",
          "remove",
          "--group",
          "<group-in>",
          "--group-out",
          "<group-out>",
          "--welcome-out",
          welcomeFile,
          "--group-info-out",
          giFile
        ]
          <> map show indices
      )
      Nothing

  let toRegular :: (Alternative f) => GroupMember -> f ClientIdentity
      toRegular (RegularClient x) = pure x
      toRegular (HistoryClient _) = empty

  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            ( \oldConvState ->
                oldConvState {membersToBeRemoved = Set.fromList (foldMap toRegular targets)}
            )
            convId
            mls.convs
      }

  welcome <- liftIO $ BS.readFile welcomeFile
  gi <- liftIO $ BS.readFile giFile

  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = commit,
        welcome = Just welcome,
        groupInfo = Just gi,
        appMessage = Nothing
      }

createAddProposals :: (HasCallStack) => ConvId -> ClientIdentity -> [Value] -> App [MessagePackage]
createAddProposals convId cid users = do
  Just mls <- Map.lookup convId . (.convs) <$> getMLSState
  bundles <- for users $ (claimKeyPackages mls.ciphersuite cid >=> getJSON 200)
  kps <- concat <$> traverse unbundleKeyPackages bundles
  traverse (createAddProposalWithKeyPackage convId cid) kps

createReInitProposal :: (HasCallStack) => ConvId -> ClientIdentity -> App MessagePackage
createReInitProposal convId cid = do
  conv <- getMLSConv convId
  prop <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ["proposal", "--group-in", "<group-in>", "--group-out", "<group-out>", "re-init"]
      Nothing
  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = prop,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

createAddProposalWithKeyPackage ::
  ConvId ->
  ClientIdentity ->
  (ClientIdentity, ByteString) ->
  App MessagePackage
createAddProposalWithKeyPackage convId cid (_, kp) = do
  conv <- getMLSConv convId
  prop <- runContT (withTempKeyPackageFile kp) $ \kpFile ->
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ["proposal", "--group-in", "<group-in>", "--group-out", "<group-out>", "add", kpFile]
      Nothing
  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = prop,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

createPendingProposalCommit :: (HasCallStack) => ConvId -> ClientIdentity -> App MessagePackage
createPendingProposalCommit convId cid = do
  bd <- getBaseDir
  welcomeFile <- liftIO $ emptyTempFile bd "welcome"
  pgsFile <- liftIO $ emptyTempFile bd "pgs"
  conv <- getMLSConv convId
  commit <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      [ "commit",
        "--group",
        "<group-in>",
        "--group-out",
        "<group-out>",
        "--welcome-out",
        welcomeFile,
        "--group-info-out",
        pgsFile
      ]
      Nothing

  welcome <- liftIO $ readWelcome welcomeFile
  pgs <- liftIO $ BS.readFile pgsFile
  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = commit,
        welcome = welcome,
        groupInfo = Just pgs,
        appMessage = Nothing
      }

createExternalCommit ::
  (HasCallStack) =>
  ConvId ->
  ClientIdentity ->
  Maybe ByteString ->
  App MessagePackage
createExternalCommit convId cid mgi = do
  bd <- getBaseDir
  giFile <- liftIO $ emptyTempFile bd "gi"
  gi <- case mgi of
    Nothing -> getGroupInfo cid convId >>= getBody 200
    Just v -> pure v
  conv <- getMLSConv convId
  commit <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      [ "external-commit",
        "--group-info-in",
        "-",
        "--group-info-out",
        giFile,
        "--group-out",
        "<group-out>"
      ]
      (Just gi)

  modifyMLSState $ \mls ->
    mls
      { convs = Map.adjust (\oldConvState -> oldConvState {newMembers = Set.singleton cid}) convId mls.convs
      -- This might be a different client than those that have been in the
      -- group from before.
      }

  newPgs <- liftIO $ BS.readFile giFile
  pure $
    MessagePackage
      { sender = cid,
        convId = convId,
        message = commit,
        welcome = Nothing,
        groupInfo = Just newPgs,
        appMessage = Nothing
      }

data MLSNotificationTag = MLSNotificationMessageTag | MLSNotificationWelcomeTag
  deriving (Show, Eq, Ord)

consumingMessages :: (HasCallStack) => MLSProtocol -> MessagePackage -> Codensity App ()
consumingMessages mlsProtocol mp = Codensity $ \k -> do
  conv <- getMLSConv mp.convId
  -- clients that should receive the message itself
  let oldClients = Set.delete mp.sender conv.members
  -- clients that should receive a welcome message
  let newClients = Set.delete mp.sender conv.newMembers
  -- all clients that should receive some MLS notification, together with the
  -- expected notification tag
  let clients =
        map (,MLSNotificationMessageTag) (toList oldClients)
          <> map (,MLSNotificationWelcomeTag) (toList newClients)

  let newUsers =
        Set.delete mp.sender.qualifiedUserId $
          Set.difference
            (Set.map (.qualifiedUserId) newClients)
            conv.memberUsers

  withWebSockets (map fst clients) $ \wss -> do
    r <- k ()

    -- if the conversation is actually MLS (and not mixed), pick one client for
    -- each new user and wait for its join event. In Mixed protocol, the user is
    -- already in the conversation so they do not get a member-join
    -- notification.
    when (mlsProtocol == MLSProtocolMLS) $
      traverse_
        (awaitMatch isMemberJoinNotif)
        ( flip Map.restrictKeys newUsers
            . Map.mapKeys ((.qualifiedUserId) . fst)
            . Map.fromList
            . toList
            $ zip clients wss
        )

    -- at this point we know that every new user has been added to the
    -- conversation
    let cssNoToBeRemoved = filter (\((ci, _), _) -> ci `Set.notMember` conv.membersToBeRemoved) (zip clients wss)
    for_ cssNoToBeRemoved $ \((cid, t), ws) -> case t of
      MLSNotificationMessageTag ->
        when (conv.epoch > 0) $
          void $
            consumeMessageNoExternal conv.ciphersuite cid mp ws
      MLSNotificationWelcomeTag -> consumeWelcome cid mp ws
    pure r

consumeMessageWithPredicate :: (HasCallStack) => (Value -> App Bool) -> ConvId -> Ciphersuite -> ClientIdentity -> Maybe MessagePackage -> WebSocket -> App Value
consumeMessageWithPredicate p convId cs cid mmp ws = do
  notif <- awaitMatch p ws
  event <- notif %. "payload.0"

  event %. "qualified_conversation" `shouldMatch` convIdToQidObject convId
  lookupField event "subconv" `shouldMatch` convId.subconvId

  for_ mmp $ \mp -> do
    event %. "from" `shouldMatch` mp.sender.user
    event %. "data" `shouldMatch` (B8.unpack (Base64.encode mp.message))

  msgData <- event %. "data" & asByteString
  _ <- mlsCliConsume convId cs cid msgData
  showMessage cs cid msgData

-- | Get a single MLS message from a websocket and consume it. Return a JSON
-- representation of the message.
consumeMessage :: (HasCallStack) => ConvId -> Ciphersuite -> ClientIdentity -> Maybe MessagePackage -> WebSocket -> App Value
consumeMessage = consumeMessageWithPredicate isNewMLSMessageNotif

-- | like 'consumeMessage' but will not consume a message where the sender is the backend
consumeMessageNoExternal :: (HasCallStack) => Ciphersuite -> ClientIdentity -> MessagePackage -> WebSocket -> App Value
consumeMessageNoExternal cs cid mp = consumeMessageWithPredicate isNewMLSMessageNotifButNoProposal mp.convId cs cid (Just mp)
  where
    -- the backend (correctly) reacts to a commit removing someone from a parent conversation with a
    -- remove proposal, however, we don't want to consume this here
    isNewMLSMessageNotifButNoProposal :: (HasCallStack) => Value -> App Bool
    isNewMLSMessageNotifButNoProposal n = do
      isRelevantNotif <- isNewMLSMessageNotif n &&~ isNotifConvId mp.convId n
      if isRelevantNotif
        then do
          msg <- n %. "payload.0.data" & asByteString >>= showMessage cs cid
          sender <- msg `lookupField` "message.content.sender" `catch` \(_ :: AssertionFailure) -> pure Nothing
          let backendSender = object ["External" .= Number 0]
          pure $ sender /= Just backendSender
        else pure False

mlsCliConsume :: (HasCallStack) => ConvId -> Ciphersuite -> ClientIdentity -> ByteString -> App ByteString
mlsCliConsume convId cs cid msgData = do
  mlscli
    (Just convId)
    cs
    cid
    [ "consume",
      "--group",
      "<group-in>",
      "--group-out",
      "<group-out>",
      "-"
    ]
    (Just msgData)

-- | Send an MLS message, wait for clients to receive it, then consume it on
-- the client side. If the message is a commit, the
-- 'sendAndConsumeCommitBundle' function should be used instead.
--
-- returns response body of 'postMLSMessage'
sendAndConsumeMessage :: (HasCallStack) => MessagePackage -> App Value
sendAndConsumeMessage mp = lowerCodensity $ do
  consumingMessages MLSProtocolMLS mp
  lift $ postMLSMessage mp.sender mp.message >>= getJSON 201

sendAndConsumeCommitBundle :: (HasCallStack) => MessagePackage -> App Value
sendAndConsumeCommitBundle = sendAndConsumeCommitBundleWithProtocol MLSProtocolMLS

-- | Send an MLS commit bundle, wait for clients to receive it, consume it, and
-- update the test state accordingly.
sendAndConsumeCommitBundleWithProtocol :: (HasCallStack) => MLSProtocol -> MessagePackage -> App Value
sendAndConsumeCommitBundleWithProtocol protocol messagePackage = lowerCodensity $ do
  consumingMessages protocol messagePackage
  lift $ sendCommitBundle messagePackage

-- | Send an MLS commit bundle, and update the test state accordingly.
sendCommitBundle ::
  (HasCallStack) =>
  MessagePackage ->
  App Value
sendCommitBundle mp = do
  r <- postMLSCommitBundle mp.sender (mkBundle mp) >>= getJSON 201

  -- if the sender is a new member (i.e. it's an external commit), then
  -- process the welcome message directly
  do
    conv <- getMLSConv mp.convId
    when (Set.member mp.sender conv.newMembers) $
      traverse_ (fromWelcome mp.convId conv.ciphersuite mp.sender) mp.welcome

  -- increment epoch and add new/remove clients
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            ( \conv ->
                let newUsers = Set.map (.qualifiedUserId) conv.newMembers
                    removedUsers = Set.map (.qualifiedUserId) conv.membersToBeRemoved
                    users = (conv.memberUsers Set.\\ removedUsers) <> newUsers
                 in conv
                      { epoch = conv.epoch + 1,
                        members = (conv.members <> conv.newMembers) Set.\\ conv.membersToBeRemoved,
                        memberUsers = users,
                        membersToBeRemoved = mempty,
                        newMembers = mempty
                      }
            )
            mp.convId
            mls.convs
      }

  pure r

consumeWelcome :: (HasCallStack) => ClientIdentity -> MessagePackage -> WebSocket -> App ()
consumeWelcome cid mp ws = do
  notif <- awaitMatch isWelcomeNotif ws
  event <- notif %. "payload.0"

  event %. "qualified_conversation" `shouldMatch` convIdToQidObject mp.convId
  lookupField event "subconv" `shouldMatch` mp.convId.subconvId
  event %. "from" `shouldMatch` mp.sender.user
  event %. "data" `shouldMatch` (fmap (B8.unpack . Base64.encode) mp.welcome)

  welcome <- event %. "data" & asByteString
  gs <- getClientGroupState cid
  assertBool
    "Existing clients in a conversation should not consume welcomes"
    (not $ Map.member mp.convId gs.groups)
  conv <- getMLSConv mp.convId
  fromWelcome mp.convId conv.ciphersuite cid welcome

fromWelcome :: ConvId -> Ciphersuite -> ClientIdentity -> ByteString -> App ()
fromWelcome convId cs cid welcome =
  void $
    mlscli
      (Just convId)
      cs
      cid
      [ "group",
        "from-welcome",
        "--group-out",
        "<group-out>",
        "-"
      ]
      (Just welcome)

readWelcome :: FilePath -> IO (Maybe ByteString)
readWelcome fp = runMaybeT $ do
  liftIO (doesFileExist fp) >>= guard
  stat <- liftIO $ getFileStatus fp
  guard $ fileSize stat > 0
  liftIO $ BS.readFile fp

mkBundle :: MessagePackage -> ByteString
mkBundle mp =
  mp.message
    <> foldMap mkGroupInfoMessage mp.groupInfo
    <> fold mp.welcome
    <> fold mp.appMessage

mkGroupInfoMessage :: ByteString -> ByteString
mkGroupInfoMessage gi = BS.pack [0x00, 0x01, 0x00, 0x04] <> gi

spawn :: (HasCallStack) => CreateProcess -> Maybe ByteString -> App ByteString
spawn cp minput = do
  (mout, ex) <- liftIO
    $ withCreateProcess
      cp
        { std_out = CreatePipe,
          std_in = if isJust minput then CreatePipe else Inherit
        }
    $ \minh mouth _ ph ->
      let writeInput = for_ ((,) <$> minput <*> minh) $ \(input, inh) ->
            BS.hPutStr inh input >> hClose inh
          readOutput = (,) <$> traverse BS.hGetContents mouth <*> waitForProcess ph
       in snd <$> concurrently writeInput readOutput
  case (mout, ex) of
    (Just out, ExitSuccess) -> pure out
    _ -> assertFailure "Failed spawning process"

getClientGroupState :: (HasCallStack) => ClientIdentity -> App ClientGroupState
getClientGroupState cid = do
  mls <- getMLSState
  pure $ Map.findWithDefault def cid mls.clientGroupState

setClientGroupState :: (HasCallStack) => ClientIdentity -> ClientGroupState -> App ()
setClientGroupState cid g =
  modifyMLSState $ \s ->
    s {clientGroupState = Map.insert cid g (clientGroupState s)}

showMessage :: (HasCallStack) => Ciphersuite -> ClientIdentity -> ByteString -> App Value
showMessage cs cid msg = do
  bs <- mlscli Nothing cs cid ["show", "message", "-"] (Just msg)
  assertOne (Aeson.decode (BS.fromStrict bs))

readGroupState :: (HasCallStack) => ByteString -> App [(GroupMember, Word32)]
readGroupState gs = do
  v :: Value <- assertJust "Could not decode group state" (Aeson.decode (BS.fromStrict gs))
  lnodes <- v %. "group" %. "public_group" %. "treesync" %. "tree" %. "leaf_nodes" & asList
  catMaybes <$$> for (zip lnodes [0 ..]) $ \(el, leafNodeIndex) -> do
    lookupField el "node" >>= \case
      Just lnode -> do
        case lnode of
          Null -> pure Nothing
          _ -> do
            vecb <- lnode %. "payload" %. "credential" %. "credential" %. "Basic" %. "identity" %. "vec"
            vec <- asList vecb
            ws <- BS.pack <$> for vec (\x -> asIntegral @Word8 x)
            let prefix = fromString "history-client:"
            if (prefix `BS.isPrefixOf` ws)
              then do
                let hid = BS.drop (BS.length prefix) ws
                pure $ Just (HistoryClient $ C8.unpack hid, leafNodeIndex)
              else do
                [uc, domain] <- pure (C8.split '@' ws)
                [uid, client] <- pure (C8.split ':' uc)
                let cid = RegularClient $ ClientIdentity (C8.unpack domain) (C8.unpack uid) (C8.unpack client)
                pure (Just (cid, leafNodeIndex))
      Nothing ->
        pure Nothing

createApplicationMessage ::
  (HasCallStack) =>
  ConvId ->
  ClientIdentity ->
  String ->
  App MessagePackage
createApplicationMessage convId cid messageContent = do
  conv <- getMLSConv convId
  message <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ["message", "--group-in", "<group-in>", messageContent, "--group-out", "<group-out>"]
      Nothing

  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = message,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

createTransientMessage ::
  (HasCallStack) =>
  ConvId ->
  ClientIdentity ->
  String ->
  App MessagePackage
createTransientMessage convId cid messageContent = do
  conv <- getMLSConv convId
  message <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      ["transient-message", "--group-in", "<group-in>", messageContent]
      Nothing
  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = message,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

createTargetedMessage ::
  (HasCallStack) =>
  ConvId ->
  ClientIdentity ->
  ClientIdentity ->
  String ->
  App MessagePackage
createTargetedMessage convId sender recipient messageContent = do
  conv <- getMLSConv convId
  senderState <- getClientGroupState sender
  groupState <- assertJust "Sender has no MLS group state" (Map.lookup convId senderState.groups)
  groupMembers <- readGroupState groupState
  recipientLeaf <-
    assertJust
      "Recipient is not an MLS group member"
      (lookup (RegularClient recipient) groupMembers)
  message <-
    mlscli
      (Just convId)
      conv.ciphersuite
      sender
      [ "targeted-message",
        "--group-in",
        "<group-in>",
        "--recipient",
        show recipientLeaf,
        messageContent
      ]
      Nothing

  pure
    MessagePackage
      { sender = sender,
        convId = convId,
        message = message,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

createTransientTargetedMessage ::
  (HasCallStack) =>
  ConvId ->
  ClientIdentity ->
  ClientIdentity ->
  String ->
  App MessagePackage
createTransientTargetedMessage convId sender recipient messageContent = do
  conv <- getMLSConv convId
  senderState <- getClientGroupState sender
  groupState <- assertJust "Sender has no MLS group state" (Map.lookup convId senderState.groups)
  groupMembers <- readGroupState groupState
  recipientLeaf <-
    assertJust
      "Recipient is not an MLS group member"
      (lookup (RegularClient recipient) groupMembers)
  message <-
    mlscli
      (Just convId)
      conv.ciphersuite
      sender
      [ "transient-targeted-message",
        "--group-in",
        "<group-in>",
        "--recipient",
        show recipientLeaf,
        messageContent
      ]
      Nothing

  pure
    MessagePackage
      { sender = sender,
        convId = convId,
        message = message,
        welcome = Nothing,
        groupInfo = Nothing,
        appMessage = Nothing
      }

leaveConv ::
  (HasCallStack) =>
  ConvId ->
  ClientIdentity ->
  App ()
leaveConv convId cid = do
  case convId.subconvId of
    -- FUTUREWORK: implement leaving main conversation as well
    Nothing -> assertFailure "Leaving conversations is not supported"
    Just _ -> do
      void $ leaveSubConversation cid convId >>= getBody 200
      modifyMLSState $ \s ->
        s
          { convs =
              Map.adjust
                ( \conv ->
                    conv
                      { members = Set.delete cid conv.members,
                        memberUsers = Set.delete cid.qualifiedUserId conv.memberUsers
                      }
                )
                convId
                s.convs
          }

getConv :: (HasCallStack) => ConvId -> ClientIdentity -> App Value
getConv convId cid = do
  resp <- case convId.subconvId of
    Nothing -> getConversation cid (convIdToQidObject convId)
    Just sub -> getSubConversation cid convId sub
  getJSON 200 resp

getSubConvId :: (MakesValue user, HasCallStack) => user -> ConvId -> String -> App ConvId
getSubConvId user convId subConvName =
  getSubConversation user convId subConvName
    >>= getJSON 200
    >>= objConvId

-- | Use this when the user creating the group has not yet joined the channel.
createGroupForChannel :: Ciphersuite -> ClientIdentity -> ConvId -> [Value] -> App ()
createGroupForChannel cs cid convId members = do
  let Just groupId = convId.groupId
  memberUsers <- for members objQidObject >>= asSet
  modifyMLSState $ \s ->
    let mlsConv =
          MLSConv
            { members = Set.singleton cid,
              newMembers = mempty,
              memberUsers = Set.singleton cid.qualifiedUserId <> memberUsers,
              membersToBeRemoved = mempty,
              groupId,
              convId = convId,
              epoch = 0,
              ciphersuite = cs
            }
     in s {convs = Map.insert convId mlsConv s.convs}
  keys <- getMLSPublicKeys cid.qualifiedUserId >>= getJSON 200
  resetClientGroup cs cid groupId convId keys

-- | Adds members to a channel where the user (must be team admin) it not a member of.
-- The difference to the "normal" case is that the users are added
-- to the conversation before they are added to the MLS group.
addMembersToChannel ::
  (HasCallStack, MakesValue user, MakesValue conv) =>
  user ->
  conv ->
  AddMembers ->
  App Response
addMembersToChannel user qcnv opts = do
  response <- addMembers user qcnv opts
  convId <- objConvId qcnv
  memberUsers <- for opts.users objQidObject >>= asSet
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            (\conv -> conv {memberUsers = conv.memberUsers <> memberUsers})
            convId
            mls.convs
      }
  pure response

removeMemberFromChannel :: (HasCallStack) => Value -> Value -> Value -> App ()
removeMemberFromChannel user channel userToBeRemoved = do
  removeMember user channel userToBeRemoved `bindResponse` \resp -> do
    resp.status `shouldMatchInt` 204
  userId <- asString $ userToBeRemoved %. "id"
  domain <- asString $ userToBeRemoved %. "qualified_id.domain"
  convId <- objConvId channel
  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.adjust
            (\conv -> conv {members = Set.filter (\m -> m.user /= userId && m.domain == domain) conv.members})
            convId
            mls.convs
      }

resetMLSConversation ::
  (HasCallStack, MakesValue conv) =>
  ClientIdentity ->
  conv ->
  App Value
resetMLSConversation cid conv = do
  convId <- objConvId conv
  mlsConv <- getMLSConv convId
  resetConversation cid mlsConv.groupId mlsConv.epoch >>= assertStatus 200

  conv' <- getConversation cid convId >>= getJSON 200
  groupId <- conv' %. "group_id" & asString
  groupId `shouldNotMatch` (mlsConv.groupId :: String)
  conv' %. "epoch" `shouldMatchInt` 0
  convId' <- objConvId conv'

  modifyMLSState $ \mls ->
    mls
      { convs =
          Map.insert
            convId'
            ( mlsConv
                { groupId,
                  epoch = 0,
                  convId = convId'
                }
            )
            $ Map.delete convId mls.convs
      }

  mlsConv' <- getMLSConv convId'
  keys <- getMLSPublicKeys cid >>= getJSON 200
  resetClientGroup mlsConv'.ciphersuite cid mlsConv'.groupId convId' keys
  pure conv'

withMLSStateReset :: App a -> App a
withMLSStateReset f = do
  mlsState <- getMLSState
  f <* modifyMLSState (const mlsState)

-- | The fields of an update-client request rotating the MLS signature key of
-- a client.
data MLSKeyRotation = MLSKeyRotation
  { publicKeys :: Value,
    rotations :: Value,
    keyPackageRef :: String
  }

-- | Generate a new signature key for a client, and a rotation to it signed
-- with its current key. Only Ed25519 is supported.
rotateMLSKey :: (HasCallStack) => Ciphersuite -> ClientIdentity -> App MLSKeyRotation
rotateMLSKey suite cid = do
  currentKey <- mlsSigningKey suite cid
  rotateMLSKeySignedWith suite cid currentKey

-- | Like 'rotateMLSKey', but sign the rotation with the given key.
rotateMLSKeySignedWith :: (HasCallStack) => Ciphersuite -> ClientIdentity -> Ed25519.SecretKey -> App MLSKeyRotation
rotateMLSKeySignedWith suite cid signingKey = do
  let scheme = csSignatureScheme suite
  scheme `shouldMatch` "ed25519"
  -- Keep the existing keystore so groups can still sign with the credential
  -- currently present in each conversation's leaf node.
  gs <- getClientGroupState cid
  credentialType <- make gs.credType & asString
  void $
    mlscli
      Nothing
      suite
      cid
      [ "rotate-credential",
        cid2Str cid,
        "--credential-type",
        credentialType,
        "--ciphersuite",
        suite.code
      ]
      Nothing
  (kp, ref) <- generateKeyPackage cid suite
  newKey <- mlscli Nothing suite cid ["public-key"] Nothing
  let signature =
        Ed25519.sign signingKey (Ed25519.toPublic signingKey) $
          mlsSignContent (B8.pack "KeyRotation") kp
      b64 = T.decodeUtf8 . Base64.encode
  pure
    MLSKeyRotation
      { publicKeys = object [scheme .= b64 newKey],
        rotations =
          object
            [ scheme
                .= object
                  [ "key_package" .= b64 kp,
                    "signature" .= b64 (BA.convert signature)
                  ]
            ],
        keyPackageRef = ref
      }

-- | Replace the client's leaf credential in this conversation.
createSelfUpdateCommit :: (HasCallStack) => ClientIdentity -> ConvId -> App MessagePackage
createSelfUpdateCommit cid convId = do
  conv <- getMLSConv convId
  bd <- getBaseDir
  groupInfoFile <- liftIO $ emptyTempFile bd "self-update-group-info"
  welcomeFile <- liftIO $ emptyTempFile bd "self-update-welcome"
  commit <-
    mlscli
      (Just convId)
      conv.ciphersuite
      cid
      [ "member",
        "update",
        "--group",
        "<group-in>",
        "--group-out",
        "<group-out>",
        "--group-info-out",
        groupInfoFile,
        "--welcome-out",
        welcomeFile
      ]
      Nothing
  groupInfo <- liftIO $ readWelcome groupInfoFile
  welcome <- liftIO $ readWelcome welcomeFile
  pure
    MessagePackage
      { sender = cid,
        convId = convId,
        message = commit,
        welcome = welcome,
        groupInfo = groupInfo,
        appMessage = Nothing
      }

-- | The current Ed25519 signature key of a client, read from its mls-test-cli
-- keystore, where the key pair is the first item of the "self" entry.
mlsSigningKey :: (HasCallStack) => Ciphersuite -> ClientIdentity -> App Ed25519.SecretKey
mlsSigningKey suite cid = do
  gs <- getClientGroupState cid
  store <-
    maybe (assertFailure "no keystore for the ciphersuite") pure $
      Map.lookup (csSignatureScheme suite) gs.keystore
  storeJSON :: Value <- either assertFailure pure (Aeson.eitherDecodeStrict store)
  -- "c2VsZg==" is "self" in base64
  privateKey <- storeJSON %. "c2VsZg==.0.private" & asList >>= traverse asInt
  liftIO . throwCryptoErrorIO . Ed25519.secretKey $ BS.pack (map fromIntegral privateKey)

-- | The content signed by SignWithLabel, as defined by RFC 9420.
mlsSignContent :: ByteString -> ByteString -> ByteString
mlsSignContent sigLabel content =
  mlsOpaque (B8.pack "MLS 1.0 " <> sigLabel) <> mlsOpaque content
  where
    mlsOpaque bs = mlsVarInt (BS.length bs) <> bs
    mlsVarInt n
      | n < 0x40 = BS.pack [fromIntegral n]
      | n < 0x4000 = BS.pack [0x40 .|. fromIntegral (n `shiftR` 8), fromIntegral n]
      | otherwise =
          BS.pack
            [ 0x80 .|. fromIntegral (n `shiftR` 24),
              fromIntegral (n `shiftR` 16),
              fromIntegral (n `shiftR` 8),
              fromIntegral n
            ]
