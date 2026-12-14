{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | runindexer: the indexer of a network, run in the foreground until
-- SIGTERM or SIGINT. The service of systemd that startindexer installs
-- runs it, and so does a user who has no systemd of the user
-- ("Haskoin.Wallet.Indexer.Files").
--
-- It is no command as the others. It runs for days, so it holds no
-- database of hw, which the other commands need: it reads the accounts
-- from the file that hw writes for it, and asks the library to follow
-- them ("Haskoin.Indexer.Embedded"). Its lines go to stderr, which the
-- journal of systemd keeps. The library handles SIGTERM and SIGINT for
-- the time of the run, and stops the node in order before it returns.
--
-- A failure that comes again at each start until a person acts ends it
-- with its own exit code ('needsPersonExit'), which the unit does not
-- start again: the service then fails, and indexerstatus shows its last
-- lines, which say what to do.
module Haskoin.Wallet.Indexer.Run
  ( runIndexer,
  )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text.IO as Text
import GHC.Conc (getNumProcessors)
import Haskoin (Network (..))
import Haskoin.Indexer.Embedded (Failure, Folders (..), IndexState (..), NodeProgram (..), RunOptions (..), findNode, indexState, needsPerson, parseDescriptor, runWalletIndex)
import Haskoin.Wallet.Commands.Indexer (failureSentence, indexerNetwork, indexerSettings)
import Haskoin.Wallet.Config (Config)
import Haskoin.Wallet.FileIO (readTextFile)
import Haskoin.Wallet.Indexer.Files (accountsFile, accountsOfFile, indexerFolders, needsPersonExit, newSyncMark)
import System.Directory (doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr)

-- | Run the indexer of the network given, or of the default network,
-- until a signal stops it: what went wrong, with the exit code, or
-- nothing when a signal stopped it
runIndexer :: Config -> Maybe Network -> IO (Either (ExitCode, String) ())
runIndexer cfg netM = runExceptT $ do
  net <- withExceptT plain (indexerNetwork cfg netM)
  let folders = indexerFolders cfg net
  liftIO (indexState folders.index) >>= \case
    WalletIndex _ -> return ()
    _ -> throwError (plain ("hw has no index of " <> net.name <> " in " <> folders.index <> ". To set one up:\n  hw startindexer --network " <> net.name))
  text <- withExceptT plain (ExceptT (readTextFile (accountsFile cfg net)))
  accounts <- withExceptT plain (ExceptT (return (first (refused net) (mapM (parseDescriptor net) (accountsOfFile text)))))
  program <-
    liftIO (findNode folders net) >>= \case
      Just found -> return found
      Nothing -> throwError (plain ("No bitcoind of " <> net.name <> " is on the PATH or in " <> folders.programs <> ". hw startindexer --network " <> net.name <> " downloads one."))
  -- The mark of a new first sync is for this start alone: a later start,
  -- after a crash for instance, must not read the chain a third time
  let mark = newSyncMark cfg net
  newSync <- liftIO (doesFileExist mark)
  when newSync $ liftIO (removeFile mark)
  cores <- liftIO (min 4 <$> getNumProcessors)
  withExceptT (failed net) . ExceptT $
    runWalletIndex (indexerSettings cfg net program.path lineOnStderr) RunOptions {newSync = newSync, cores = cores} accounts
  where
    -- One line at a time, at once: the journal of systemd keeps each as
    -- it comes
    lineOnStderr line = Text.hPutStrLn stderr line >> hFlush stderr
    plain message = (ExitFailure 1, message)
    refused :: Network -> Text -> String
    refused net why = "The indexer of " <> net.name <> " refuses an account of the file " <> accountsFile cfg net <> ": " <> cs why
    failed :: Network -> Failure -> (ExitCode, String)
    failed net failure = (if needsPerson failure then ExitFailure needsPersonExit else ExitFailure 1, failureSentence net failure)
