{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Haskoin.Wallet.Indexer.FilesSpec (spec) where

import Data.Default (def)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Haskoin (bch, btcRegTest)
import Haskoin.Indexer.Embedded (Folders (..))
import Haskoin.Wallet.Config (Config (..))
import Haskoin.Wallet.Indexer.Files
import Test.Hspec

spec :: Spec
spec = do
  foldersSpec
  accountsSpec
  unitSpec
  pathSpec

-- | The configuration of a user whose data directory is /home/someone/.hw
someone :: Config
someone = def {configDataDirectory = "/home/someone/.hw"}

foldersSpec :: Spec
foldersSpec =
  describe "The folders of the indexer of a network" $ do
    it "keep its index in ~/.hw/indexer/NET, and its node in the folder node there" $
      ((indexerFolders someone bch).index, (indexerFolders someone bch).node)
        `shouldBe` ("/home/someone/.hw/indexer/bch", "/home/someone/.hw/indexer/bch/node")

    it "share one folder of programs between the networks" $
      ((indexerFolders someone bch).programs, (indexerFolders someone btcRegTest).programs)
        `shouldBe` ("/home/someone/.hw/indexer/programs", "/home/someone/.hw/indexer/programs")

    -- The indexer reads only its own files there
    it "keep the files of hw beside the index, with names that start with hw" $
      (accountsFile someone bch, newSyncMark someone bch)
        `shouldBe` ("/home/someone/.hw/indexer/bch/hw-accounts", "/home/someone/.hw/indexer/bch/hw-new-sync")

-- | Two descriptors of accounts of btcreg
twoAccounts :: [Text.Text]
twoAccounts =
  [ "pkh([1f5d6da1/44h/1h/0h]tpubDDgS4GqHXPDY68xcV1VsLSS5SbpxegucsX63cUAiwUR5H8xHURsrLoyuTviZk9T8CMbNno6MicxTBLPro39SzhVkafCaph3Y51ti6w8oyzv/<0;1>/*)#tssk9f53",
    "wpkh([1f5d6da1/84h/1h/0h]tpubDD1h9iunjkS4WrLkb961vGys5bPctrB7PBk1KcNBELiiKNtXKKqrJpanmPZBzQJYsTVqgWAgow5v4AFJfRQqGB7NZWAVSbJU4ZwhFb8TemL/<0;1>/*)#ga5p6sw6"
  ]

accountsSpec :: Spec
accountsSpec =
  describe "The file of the accounts an indexer follows" $ do
    it "says what it is on its first line, then holds a descriptor a line" $
      accountsFileText btcRegTest twoAccounts
        `shouldBe` Text.unlines
          [ "# The accounts that the indexer of hw follows on btcreg. hw writes this file.",
            "pkh([1f5d6da1/44h/1h/0h]tpubDDgS4GqHXPDY68xcV1VsLSS5SbpxegucsX63cUAiwUR5H8xHURsrLoyuTviZk9T8CMbNno6MicxTBLPro39SzhVkafCaph3Y51ti6w8oyzv/<0;1>/*)#tssk9f53",
            "wpkh([1f5d6da1/84h/1h/0h]tpubDD1h9iunjkS4WrLkb961vGys5bPctrB7PBk1KcNBELiiKNtXKKqrJpanmPZBzQJYsTVqgWAgow5v4AFJfRQqGB7NZWAVSbJU4ZwhFb8TemL/<0;1>/*)#ga5p6sw6"
          ]

    it "gives back the descriptors written to it, in their order" $
      accountsOfFile (accountsFileText btcRegTest twoAccounts) `shouldBe` twoAccounts

    -- A user may edit it by hand
    it "leaves out its empty lines and its comments, and the spaces around a descriptor" $
      accountsOfFile "# mine\n\n  pkh(A)  \n# pkh(B)\n" `shouldBe` ["pkh(A)"]

unitSpec :: Spec
unitSpec =
  describe "The unit of systemd that runs an indexer" $ do
    it "is named after the network" $
      serviceName bch `shouldBe` "hw-indexer-bch.service"

    -- hw stops the node itself on SIGTERM, and gets 15 minutes for it. A
    -- failure that needs a person ends with 2, which is not retried.
    it "runs hw runindexer on the network, with the PATH given, and stops the node in order" $
      unitText "/usr/local/bin/hw" (Just "/home/someone/.local/bin:/usr/bin") bch
        `shouldBe` Text.unlines
          [ "[Unit]",
            "Description=The indexer of hw for bch",
            "StartLimitIntervalSec=30min",
            "StartLimitBurst=5",
            "",
            "[Service]",
            "Type=exec",
            "Environment=\"PATH=/home/someone/.local/bin:/usr/bin\"",
            "ExecStart=\"/usr/local/bin/hw\" runindexer --network bch",
            "KillMode=mixed",
            "TimeoutStopSec=15min",
            "Restart=on-failure",
            "RestartSec=30s",
            "RestartPreventExitStatus=2",
            "",
            "[Install]",
            "WantedBy=default.target"
          ]

    it "gives no PATH when the command had none" $
      filter (Text.isPrefixOf "Environment=") (Text.lines (unitText "/usr/local/bin/hw" Nothing bch)) `shouldBe` []

    -- systemd splits at spaces and reads a specifier after %. It reads no
    -- variable in the path of a program: systemd-analyze verify takes
    -- this line, and finds the program at /home/some one/100%/$HOME/hw.
    it "keeps a path to hw whole, with its spaces, its % and its $" $
      filter (Text.isPrefixOf "ExecStart=") (Text.lines (unitText "/home/some one/100%/$HOME/hw" Nothing bch))
        `shouldBe` ["ExecStart=\"/home/some one/100%%/$HOME/hw\" runindexer --network bch"]

-- systemd refuses these characters in the path of a program, even
-- escaped: "Executable path contains special characters"
pathSpec :: Spec
pathSpec =
  describe "The path to hw, which the unit of systemd runs" $ do
    it "is refused for a path to hw with a double quote, a backslash or a control character" $
      (isJust . serviceRefusal <$> ["/home/a\"b/hw", "/home/a\\b/hw", "/home/a\tb/hw"]) `shouldBe` [True, True, True]

    it "is refused with the path to hw, and what to do" $
      serviceRefusal "/home/a\"b/hw"
        `shouldBe` Just "systemd runs no program whose path holds a double quote, a backslash or a control character, as /home/a\"b/hw does. Move hw to another folder, then run hw startindexer again."

    it "is not refused for a path to hw with a space, a %, a $ or a letter with an accent" $
      serviceRefusal "/home/José Martí/100%/$HOME/hw" `shouldBe` Nothing
