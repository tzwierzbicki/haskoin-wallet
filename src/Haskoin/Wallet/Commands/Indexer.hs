{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands of the indexer that hw runs on this computer, in place of
-- a server: startindexer, stopindexer, indexerstatus, resyncindexer and
-- deleteindexer. runindexer, which runs it, is in
-- "Haskoin.Wallet.Indexer.Run": it runs for days, and holds no database.
--
-- The indexer is haskoin-indexer in its wallet mode, which hw calls as a
-- library ("Haskoin.Indexer.Embedded"), so that its user installs hw
-- alone. The library asks no question: each question of the program
-- haskoin-indexer is asked here, in the words of hw, and its answer is a
-- call or a field of the settings. startindexer asks one question, which
-- says everything the set-up costs, the download of the node too, and
-- --yes answers it for a script.
--
-- systemd runs the indexer, as a service of the user: hw runs for one
-- command and ends ("Haskoin.Wallet.Indexer.Systemd"). On a computer
-- without it, startindexer sets the index up, and gives the command line
-- that the user runs in their own way.
--
-- These commands change nothing in the configuration. The key host-NET
-- says which server hw asks about the network, and the word local there
-- names the indexer ("Haskoin.Wallet.Config"). A user may keep asking a
-- server while the first sync of the indexer runs, for hours or days, and
-- move to the indexer once it ends.
module Haskoin.Wallet.Commands.Indexer
  ( cmdStartIndexer,
    cmdStopIndexer,
    cmdIndexerStatus,
    cmdResyncIndexer,
    cmdDeleteIndexer,
    indexerNetwork,
    indexerSettings,
    failureSentence,
  )
where

import Control.Monad (filterM, forM, unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Json
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe, isJust)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin (Network (..))
import Haskoin.Indexer.Embedded
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Cli.Prompt (ScriptAnswer (..), Terminal (..), askYes, terminal)
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Commands.Run (runResponse)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database (runDB)
import Haskoin.Wallet.Database.Failure (catchDatabaseFailure)
import Haskoin.Wallet.Database.Portfolio (noWallets)
import Haskoin.Wallet.FileIO (privateDirectory, replaceTextFile)
import Haskoin.Wallet.Indexer.Accounts (networkDescriptors, writeAccounts)
import Haskoin.Wallet.Indexer.Address (indexerAddress, indexerNetworks, indexerPort, runsIndexer)
import Haskoin.Wallet.Indexer.Answer
import Haskoin.Wallet.Indexer.Files hiding (newSyncAdvice)
import qualified Haskoin.Wallet.Indexer.Files as Files
import Haskoin.Wallet.Indexer.Systemd
import Haskoin.Wallet.Store (healthIn)
import Haskoin.Wallet.Util (liftEitherIO)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory, pathIsSymbolicLink, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO (hFlush, hIsTerminalDevice, hPutStr, hPutStrLn, stderr)
import Prelude hiding (log)

{- startindexer -}

-- | Set up the indexer of a network when it is not, write the accounts
-- it follows, and start it: as a service of systemd, or by the hand of
-- the user, who gets the command line. Its question comes after every
-- refusal, and before anything is written or downloaded.
--
-- The accounts are read from the database in a transaction of their own,
-- which ends before the question: a set-up may wait on its user, and
-- download for minutes, while other commands of hw run.
cmdStartIndexer :: Config -> Maybe Network -> Bool -> IO Response
cmdStartIndexer cfg netM yes =
  runResponse $ do
    net <- indexerNetwork cfg netM
    descriptors <- ExceptT (catchDatabaseFailure cfg (runDB cfg (networkDescriptors net)))
    when (null descriptors) $ throwError noWallets
    accounts <- liftEither (first (accountsRefusal net) (mapM (parseDescriptor net) descriptors))
    manager <- liftIO hasUserManager
    hw <- liftIO hwPath
    when manager $ mapM_ throwError (serviceRefusal hw)
    let folders = indexerFolders cfg net
    setUp <-
      liftIO (indexState folders.index) >>= \case
        NotSetUp -> do
          program <- prepareSetUp cfg net yes manager
          liftIO (privateDirectory folders.index)
          -- The lines of the set-up say again what its question said, in
          -- the words of the program haskoin-indexer: its options, which
          -- hw does not have
          withExceptT (failureSentence net) . ExceptT $ setUpWalletIndex (indexerSettings cfg net program.path (\_ -> return ())) accounts
          return True
        WalletIndex _ -> return False
        other -> throwError (unusableIndex cfg net other)
    added <- liftEitherIO (writeAccounts cfg net descriptors)
    runner <- startRunner net manager hw (not setUp && not (null added))
    return (ResponseIndexer (IndexerStarted net setUp runner (networkServer cfg net)))

-- | The program of the node that a set-up runs, found or downloaded,
-- after the question of the set-up: the room it needs, the node it runs,
-- and how it runs, as a service when the systemd of the user is there
prepareSetUp :: Config -> Network -> Bool -> Bool -> ExceptT String IO NodeProgram
prepareSetUp cfg net yes manager = do
  let folders = indexerFolders cfg net
  -- Before the indexer looks for its node, which makes the folder of the
  -- programs, and those above it, with the mode the umask gives
  liftIO (makeShared cfg)
  withExceptT (failureSentence net) (ExceptT (checkRoom net folders))
  found <- liftIO (findNode folders net)
  confirm yes (setUpNotice cfg net found manager) ("Set up the indexer of " <> net.name <> "?") "Nothing was set up"
  case found of
    Just program -> return program
    Nothing -> do
      downloaded <- liftIO (downloadNode folders net =<< progressOn (nodeName net))
      withExceptT (failureSentence net) (ExceptT (return downloaded))

-- | What startindexer says before its question
setUpNotice :: Config -> Network -> Maybe NodeProgram -> Bool -> [String]
setUpNotice cfg net found manager =
  [ "hw sets up an indexer of " <> net.name <> " in " <> folders.index <> ": an index of the accounts of your wallets, and a node of " <> nodeName net <> " that hw runs. No other server then sees your addresses.",
    chainSentence,
    "An account with transactions that you add after the first sync needs a new first sync, which hw resyncindexer starts. An account with no transaction yet can be added at any time.",
    case found of
      Nothing -> "hw downloads " <> nodeName net <> " from its publisher into " <> folders.programs <> ", and checks it."
      Just program -> "The node is " <> program.path <> maybe "" (\version -> ", version " <> cs version) program.version <> ".",
    if manager
      then "The indexer then runs in the background, as a service of systemd, which starts it at each login."
      else "This computer has no systemd of the user, so you run the indexer yourself, with hw runindexer."
  ]
  where
    folders = indexerFolders cfg net
    room = roomNeeded net
    -- A chain of regtest is made on this computer, and is small
    chainSentence
      | room.node == 0 = "Its node makes a chain of " <> net.name <> " of its own, on this computer."
      | otherwise = "The node downloads the whole chain of " <> net.name <> " first, which takes hours, or days on a slow computer or line. It needs " <> gigabytes room.node <> " on the drive, and the index " <> gigabytes room.index <> "."

-- | The node of the network, for the user
nodeName :: Network -> String
nodeName net
  | isJust net.cashAddrPrefix = "Bitcoin Cash Node"
  | otherwise = "Bitcoin Core"

-- | The progress of a download on the terminal, in megabytes, on one line
-- that each piece writes again. Nothing where stderr is no terminal.
progressOn :: String -> IO (Progress -> IO ())
progressOn program = do
  shown <- hIsTerminalDevice stderr
  return $ \progress -> when shown $ do
    hPutStr stderr ("\rDownloading " <> program <> ": " <> inMegabytes progress.received <> " of " <> inMegabytes progress.size <> " MB")
    when (progress.received >= progress.size) (hPutStrLn stderr "")
    hFlush stderr
  where
    inMegabytes bytes = show (bytes `div` 1000000)

-- | Start the indexer of a network once it is set up, given whether the
-- systemd of the user is there and the path of hw: its service, which is
-- restarted when asked, so that it reads the accounts again; or the
-- command line the user runs, on a computer without systemd of the user
startRunner :: Network -> Bool -> FilePath -> Bool -> ExceptT String IO Runner
startRunner net manager hw restart =
  if not manager
    then return (ByHand (Text.pack <$> hw : runIndexerArguments net))
    else do
      state <- liftIO (serviceState net)
      liftEitherIO (installService hw net)
      when (restart && state == ServiceIs "active") $ liftEitherIO (restartService False net)
      return AsService

{- stopindexer -}

-- | Stop the service of the indexer of a network, which waits until its
-- node stopped, and keep it from starting at the next login
cmdStopIndexer :: Config -> Maybe Network -> IO Response
cmdStopIndexer cfg netM =
  runResponse $ do
    net <- indexerNetwork cfg netM
    hasService net
    liftIO $ hPutStrLn stderr ("The indexer of " <> net.name <> " stops its node first, which can take minutes.")
    liftEitherIO (stopService net)
    return (ResponseIndexer (IndexerStopped net))

-- | Refuse a network whose indexer no service of systemd runs
hasService :: Network -> ExceptT String IO ()
hasService net = do
  manager <- liftIO hasUserManager
  unless manager $
    throwError ("This computer has no systemd of the user, so hw runs no service of the indexer. Stop the hw runindexer --network " <> net.name <> " that you started, with Ctrl-C or kill.")
  state <- liftIO (serviceState net)
  when (state == NoService) $
    throwError ("hw runs no service of the indexer of " <> net.name <> ". To start one:\n  hw startindexer --network " <> net.name)

{- indexerstatus -}

-- | The state of the indexer of a network, or of each network that has
-- one, among those hw shows
cmdIndexerStatus :: Config -> Maybe Network -> IO Response
cmdIndexerStatus cfg netM =
  runResponse $ do
    nets <- case netM of
      Just _ -> (: []) <$> indexerNetwork cfg netM
      Nothing -> liftIO (filterM hasIndexer (onShownNetworks cfg id indexerNetworks))
    ResponseIndexer . IndexerStatuses <$> liftIO (mapM (statusOf cfg) nets)
  where
    hasIndexer net = do
      folder <- doesDirectoryExist (indexerFolders cfg net).index
      unit <- doesFileExist =<< unitFile net
      return (folder || unit)

-- | What the indexer of a network is: its index, its service, what its
-- health check says, and whether hw asks it
statusOf :: Config -> Network -> IO IndexerStatus
statusOf cfg net = do
  let folder = (indexerFolders cfg net).index
  shownIndex <-
    indexState folder >>= \case
      NotSetUp -> return IndexMissing
      WalletIndex _ -> return IndexReady
      other -> return (IndexUnusable (cs (unusableIndex cfg net other)))
  manager <- hasUserManager
  shownService <-
    if not manager
      then return NoManager
      else
        serviceState net >>= \case
          NoService -> return NoUnit
          ServiceIs word -> return (UnitIs word)
          ServiceFailed -> UnitFailed <$> lastLines 5 net
  report <- maybe (return (Left "no address")) (healthIn net) (indexerAddress net)
  return
    IndexerStatus
      { network = net,
        folder = folder,
        index = shownIndex,
        service = shownService,
        asked = networkServer cfg net,
        health = either (Left . cs) (Right . failingTexts) report,
        refused = either (const 0) refusedAddresses report
      }
  where
    -- A check that is degraded is one to look at too, as one that fails
    failingTexts :: Store.Health -> [Text]
    failingTexts health = [check.text | check <- health.checks, check.status /= Store.Passing]

-- | The addresses the index refuses until a new first sync, which its
-- check wallet counts: a number that haskoin-core does not read, kept in
-- the data of the check
refusedAddresses :: Store.Health -> Integer
refusedAddresses health =
  sum
    [ round number
    | check <- health.checks,
      Store.OtherDetail "wallet" (Json.Object fields) <- [check.detail],
      Just (Json.Number number) <- [KeyMap.lookup "refused-addresses" fields]
    ]

{- resyncindexer -}

-- | Have the indexer of a network read the whole chain again at its next
-- start, after a question that says what it costs, and start it again
cmdResyncIndexer :: Config -> Maybe Network -> Bool -> IO Response
cmdResyncIndexer cfg netM yes =
  runResponse $ do
    net <- indexerNetwork cfg netM
    let folder = (indexerFolders cfg net).index
    liftIO (indexState folder) >>= \case
      WalletIndex _ -> return ()
      NotSetUp -> throwError (noIndexer net)
      other -> throwError (unusableIndex cfg net other)
    confirm
      yes
      [ "A new first sync reads the whole chain of " <> net.name <> " again: the node of the indexer deletes its blocks and downloads them again, which takes as long as the first sync.",
        "Until it ends, the indexer answers nothing about your addresses, so hw cannot sync " <> net.name <> " with it."
      ]
      ("Start a new first sync of the indexer of " <> net.name <> "?")
      "Nothing was changed"
    liftEitherIO (replaceTextFile (newSyncMark cfg net) "")
    manager <- liftIO hasUserManager
    state <- liftIO (if manager then serviceState net else return NoService)
    runner <-
      if state == NoService
        then (\hw -> ByHand (Text.pack <$> hw : runIndexerArguments net)) <$> liftIO hwPath
        else do
          liftIO $ hPutStrLn stderr ("The indexer of " <> net.name <> " stops its node first, which can take minutes.")
          AsService <$ liftEitherIO (restartService True net)
    return (ResponseIndexer (IndexerResync net runner))

{- deleteindexer -}

-- | Delete the indexer of a network: its service, its index and the
-- blocks of its node, after a question that says how much goes. The
-- programs of the nodes stay, for the indexers of the other networks.
cmdDeleteIndexer :: Config -> Maybe Network -> Bool -> IO Response
cmdDeleteIndexer cfg netM yes =
  runResponse $ do
    net <- indexerNetwork cfg netM
    let folder = (indexerFolders cfg net).index
    there <- liftIO (doesDirectoryExist folder)
    unit <- liftIO (doesFileExist =<< unitFile net)
    unless (there || unit) $ throwError (noIndexer net)
    manager <- liftIO hasUserManager
    -- An indexer that no service runs may run by the hand of the user,
    -- and holds the folder then: it answers at its address
    unless (manager && unit) $ do
      answering <- liftIO (maybe (return False) (fmap (either (const False) (const True)) . healthIn net) (indexerAddress net))
      when answering $
        throwError ("The indexer of " <> net.name <> " runs. Stop the hw runindexer --network " <> net.name <> " that you started, with Ctrl-C or kill, then delete it.")
    bytes <- liftIO (if there then folderBytes folder else return 0)
    confirm
      yes
      [ "deleteindexer deletes " <> folder <> ": the index of your accounts, and the blocks of its node, " <> megabytes bytes <> ".",
        if (roomNeeded net).node == 0
          then "The chain of its node goes with it."
          else "A new indexer of " <> net.name <> " downloads the whole chain again.",
        "The programs of the nodes in " <> (indexerFolders cfg net).programs <> " stay."
      ]
      ("Delete the indexer of " <> net.name <> "?")
      "Nothing was deleted"
    when (manager && unit) $ do
      liftIO $ hPutStrLn stderr ("The indexer of " <> net.name <> " stops its node first, which can take minutes.")
      liftEitherIO (removeService net)
    liftIO (when there (removeDirectoryRecursive folder))
    return (ResponseIndexer (IndexerDeleted net folder bytes (networkServer cfg net == Just LocalIndexer)))

-- | The bytes of the files of a folder and of the folders in it. A link
-- counts as itself, never as what it leads to.
folderBytes :: FilePath -> IO Integer
folderBytes folder = do
  names <- listDirectory folder
  sizes <- forM names $ \name -> do
    let path = folder </> name
    link <- pathIsSymbolicLink path
    directory <- doesDirectoryExist path
    if link then return 0 else if directory then folderBytes path else getFileSize path
  return (sum sizes)

{- What the commands share -}

-- | The network of a command of the indexer: the one --network names, or
-- the default network, refused when the indexer does not run on it
indexerNetwork :: (Monad m) => Config -> Maybe Network -> ExceptT String m Network
indexerNetwork cfg netM = do
  let net = commandNetwork cfg netM
  unless (runsIndexer net) $
    throwError ("The indexer of hw does not run on " <> net.name <> ". It runs on " <> networksText indexerNetworks <> ".")
  return net

-- | The settings of the indexer of a network, given its node and where its
-- lines go: its folders, its port, and the command that starts a new first
-- sync, in its sentences
indexerSettings :: Config -> Network -> FilePath -> (Text -> IO ()) -> Settings
indexerSettings cfg net program logLine =
  Settings
    { network = net,
      folders = indexerFolders cfg net,
      port = fromMaybe 0 (indexerPort net),
      nodeProgram = program,
      log = logLine,
      newSyncAdvice = Files.newSyncAdvice net
    }

-- | A failure of the indexer in the words of hw where hw has words of its
-- own, else in those of the indexer
failureSentence :: Network -> Failure -> String
failureSentence net = \case
  CannotServe host port True _ ->
    "Another program takes the port " <> show port <> " of " <> host <> ", which the indexer of " <> net.name <> " answers at. Stop it, then start the indexer again."
  FolderLocked _ folder _ ->
    "Another indexer of " <> net.name <> " runs on " <> folder <> " already."
  -- The sentence of the indexer names options of its own program
  TooLittleRoom short ->
    "The drive of " <> short.folder <> " has " <> gigabytes short.free <> " free, and the indexer of " <> net.name <> " needs " <> gigabytes short.needed <> " there" <> forWhat short.for <> ". Free some room on that drive."
  failure -> cs (describeFailure failure)
  where
    room = roomNeeded net
    forWhat = \case
      NodeAndIndex -> ": " <> gigabytes room.node <> " for its node, and " <> gigabytes room.index <> " for its index"
      NodeOnly -> " for its node"
      IndexOnly -> " for its index"

-- | The refusal of an account that the indexer does not take, which
-- means hw wrote a descriptor that the indexer does not read
accountsRefusal :: Network -> Text -> String
accountsRefusal net why = "The indexer of " <> net.name <> " refuses an account of the wallet: " <> cs why

-- | The refusal of a network that has no indexer of hw
noIndexer :: Network -> String
noIndexer net = "hw has no indexer of " <> net.name <> ". To set one up:\n  hw startindexer --network " <> net.name

-- | The refusal of a folder that holds an index hw cannot run
unusableIndex :: Config -> Network -> IndexState -> String
unusableIndex cfg net = \case
  WholeIndex -> folder <> " holds a whole index of haskoin-indexer, which hw does not run. Move it away, and hw startindexer sets up the indexer of hw there."
  OtherFormat version -> "The index in " <> folder <> " is of the format version " <> cs version <> ", which this hw does not read. " <> anew
  Damaged why -> "The index in " <> folder <> " cannot be read: " <> cs why <> ". " <> anew
  _ -> "The index in " <> folder <> " cannot be used. " <> anew
  where
    folder = (indexerFolders cfg net).index
    anew = "hw deleteindexer --network " <> net.name <> " deletes it, then hw startindexer sets up a new one, which reads the chain again."

-- | Make the folder of the indexers and that of the programs of the
-- nodes, which the owner alone can enter. The folder of each network is
-- in the first, and holds the public keys of its accounts: no other user
-- of the computer may list it.
makeShared :: Config -> IO ()
makeShared cfg = do
  privateDirectory (configDataDirectory cfg)
  privateDirectory (indexerRoot cfg)
  privateDirectory (programsFolder cfg)

-- | Ask whether to go on, after a notice with a sentence a line, unless
-- --yes answered it: a no stops the command, with the last text
confirm :: Bool -> [String] -> String -> String -> ExceptT String IO ()
confirm yes notice asked refused =
  unless yes $ do
    liftIO $ mapM_ (tell terminal) notice
    agreed <- askYes terminal (ScriptOption "--yes") asked
    unless agreed $ throwError refused
