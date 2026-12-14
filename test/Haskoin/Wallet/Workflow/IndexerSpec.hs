{-# LANGUAGE OverloadedStrings #-}

-- | The commands of the indexer that hw runs on this computer, run as a
-- user runs them, in a home of their own. The home has no systemd of the
-- user: hw runs with HOME and PATH alone in its environment. Its PATH
-- holds a bitcoind that answers --version and nothing else: the set-up
-- asks the node what it is, and starts it never. A run of the indexer
-- with its node is a regtest ("Haskoin.Wallet.Regtest.IndexerSpec").
--
-- The indexer of bchreg is used here, which answers at port 3105: the
-- regtest runs the indexer of btcreg, at port 3104, at the same time.
module Haskoin.Wallet.Workflow.IndexerSpec (spec) where

import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.IndexerUtils (hwWithNode)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist, doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  startSpec
  statusSpec
  accountsSpec
  laterSpec

-- | A home with the test wallet, and a bitcoind of Bitcoin Cash Node on
-- its PATH that says its version, and does nothing else
withNodeHome :: (FilePath -> IO a) -> IO a
withNodeHome test =
  withHome $ \home -> do
    newTestPortfolio home
    let bin = home </> "bin"
        node = bin </> "bitcoind"
    createDirectory bin
    writeFile node "#!/bin/sh\necho 'Bitcoin Cash Node Daemon version v29.2.0'\n"
    setPermissions node . setOwnerExecutable True =<< getPermissions node
    test home

-- | The folder of the indexer of bchreg in a home
bchregFolder :: FilePath -> FilePath
bchregFolder home = home </> ".hw" </> "indexer" </> "bchreg"

-- | The descriptor of the bip44 account of portfolio0 of the test wallet
-- on bchreg, with the checksum Bitcoin Core 32.1 gives it
-- (getdescriptorinfo)
bchregDescriptor :: Text.Text
bchregDescriptor = "pkh([bc560f95/44h/1h/0h]" <> testAccountXPubTest <> "/<0;1>/*)#etwa23nl"

startSpec :: Spec
startSpec =
  describe "startindexer" $ do
    -- The home has no systemd of the user, and its configuration names a
    -- server for bchreg
    it "sets up the indexer with --yes, gives the command line that runs it, and how to switch to it" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        hwPath <- canonicalizePath =<< hwBinary
        runOut run
          `shouldBe` Text.unlines
            [ "The indexer of bchreg is set up.",
              "",
              "This computer has no systemd of the user. Run the indexer with this command, in your own way, and keep it running:",
              "  " <> Text.pack hwPath <> " runindexer --network bchreg",
              "",
              "hw asks http://127.0.0.1:1/bchreg/ about bchreg until you switch to the indexer, best once its first sync ends:",
              "  hw setconfig --host bchreg=local"
            ]

    it "writes the accounts of the network for the indexer, under a line that says what the file is" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        Text.IO.readFile (bchregFolder home </> "hw-accounts")
          `shouldReturn` Text.unlines ["# The accounts that the indexer of hw follows on bchreg. hw writes this file.", bchregDescriptor]

    -- The question says what the set-up costs, and an input that ends
    -- answers nothing
    it "sets nothing up without an answer to its question, and names --yes" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["startindexer", "--network", "bchreg"]
        runExit run `shouldBe` ExitFailure 1
        -- hw ends the line of the question when the input ends
        runErr run `shouldSatisfy` Text.isSuffixOf "Set up the indexer of bchreg? [y/N] \n"
        unwrapped (runOut run) `shouldBe` "Error: Cancelled: the input ended before the answer. In a script, --yes answers this question."
        doesDirectoryExist (bchregFolder home) `shouldReturn` False

    -- haskoin-indexer has no node of testnet3
    it "is refused on a network the indexer does not run on, with those it runs on" $
      withNodeHome $ \home -> do
        (errorOf <$> hwJson home ["startindexer", "--network", "btctest", "--yes"] [])
          `shouldReturn` Right "The indexer of hw does not run on btctest. It runs on btc, bch, btctest4, bchtest4, btcreg and bchreg."

    -- An index of no account would follow nothing
    it "is refused in a database without a wallet, with how to make one" $
      withHome $ \home -> do
        (errorOf <$> hwJson home ["startindexer", "--network", "bchreg", "--yes"] [])
          `shouldReturn` Right "There is no wallet yet: newportfolio makes one, and recover or importwallet bring one back"

statusSpec :: Spec
statusSpec =
  describe "indexerstatus" $ do
    it "says that no network has an indexer before startindexer" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["indexerstatus"]
        runOut run `shouldBe` "No network has an indexer of hw. To set one up:\n  hw startindexer --network NETWORK\n"

    -- Nothing runs the indexer, so nothing answers at its port
    it "shows the indexer set up, which no service runs and which does not answer, and the server hw asks" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hwWithNode home ["indexerstatus"]
        runOut run
          `shouldBe` Text.unlines
            [ "Indexer of bchreg",
              "  Folder  : " <> Text.pack (bchregFolder home),
              "  Index   : set up",
              "  Service : none: this computer has no systemd of the user, so hw runindexer runs it",
              "  Sync    : " <> Text.pack (replicate 30 '─') <> "  no answer",
              "  Health  : no answer: the connection failed",
              "  Asked   : hw asks http://127.0.0.1:1/bchreg/, not this indexer"
            ]

accountsSpec :: Spec
accountsSpec =
  describe "The accounts an indexer follows" $ do
    -- The indexer adds the accounts it does not follow at its start
    it "take the accounts of a new portfolio at once, which the indexer follows from its next start" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hw home ["newportfolio", "--existing"] seedTwice
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The indexer of bchreg follows the new accounts from its next start."
        -- portfolio0 and portfolio1, a bip44 account each
        length . drop 1 . Text.lines <$> Text.IO.readFile (bchregFolder home </> "hw-accounts") `shouldReturn` 2

    it "are written for no network without an indexer" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        _ <- hw home ["newportfolio", "--existing"] seedTwice
        doesFileExist (home </> ".hw" </> "indexer" </> "btcreg" </> "hw-accounts") `shouldReturn` False

laterSpec :: Spec
laterSpec =
  describe "The indexer once set up" $ do
    it "is not stopped by stopindexer where no systemd of the user runs it, which says how to stop it" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        (errorOf <$> hwJson home ["stopindexer", "--network", "bchreg"] [])
          `shouldReturn` Right "This computer has no systemd of the user, so hw runs no service of the indexer. Stop the hw runindexer --network bchreg that you started, with Ctrl-C or kill."

    -- The mark is read at the next start of the indexer
    it "reads the whole chain again from its next start after resyncindexer --yes" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hwWithNode home ["resyncindexer", "--network", "bchreg", "--yes"]
        take 1 (Text.lines (runOut run)) `shouldBe` ["The indexer of bchreg reads the whole chain again from its next start."]
        doesFileExist (bchregFolder home </> "hw-new-sync") `shouldReturn` True

    -- The programs of the nodes serve the other networks
    it "is deleted by deleteindexer --yes, with its folder" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hwWithNode home ["deleteindexer", "--network", "bchreg", "--yes"]
        runExit run `shouldBe` ExitSuccess
        doesDirectoryExist (bchregFolder home) `shouldReturn` False
        doesDirectoryExist (home </> ".hw" </> "indexer" </> "programs") `shouldReturn` True

    it "is not run by runindexer before startindexer, which is named" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["runindexer", "--network", "bchreg"]
        runExit run `shouldBe` ExitFailure 1
        unwrappedParagraphs (runErr run) `shouldBe` "hw has no index of bchreg in " <> Text.pack (bchregFolder home) <> ". To set one up:\n  hw startindexer --network bchreg\n"

    -- hw asks the indexer at its port, where nothing answers until
    -- runindexer runs
    it "is named, with the command that says why, when hw asks it and it does not answer" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        _ <- answer home ["setconfig", "--host", "bchreg=local"] []
        (errorOf <$> hwJson home ["sync", "--network", "bchreg"] [])
          `shouldReturn` Right "The store at http://127.0.0.1:3105/ could not be reached: the connection failed. It is the indexer that hw runs for bchreg, which may not run. To see why:\n  hw indexerstatus --network bchreg"
