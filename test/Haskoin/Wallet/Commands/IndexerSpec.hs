{-# LANGUAGE OverloadedStrings #-}

-- | What the commands of the indexer of hw say of a failure of the
-- indexer, in the words of hw: the indexer's own sentence may name the
-- options of its own program, which hw does not have
module Haskoin.Wallet.Commands.IndexerSpec (spec) where

import Haskoin (bch, btc)
import Haskoin.Indexer.Embedded (Failure (..), Short (..), ShortFor (..))
import Haskoin.Wallet.Commands.Indexer (failureSentence)
import Test.Hspec

spec :: Spec
spec =
  describe "A drive with too little room for the indexer" $ do
    -- 29.5 GB free shows as 29 GB: whole gigabytes, rounded down. The
    -- node of btc needs 22 GB and its index 9 GB: 22 + 9 = 31 GB.
    it "is refused with the room the node and the index need, when they share the drive" $
      failureSentence btc (TooLittleRoom (Short "/home/you/.hw/indexer/btc/node" NodeAndIndex 29500000000 31000000000 "the sentence of the indexer"))
        `shouldBe` "The drive of /home/you/.hw/indexer/btc/node has 29 GB free, and the indexer of btc needs 31 GB there: 22 GB for its node, and 9 GB for its index. Free some room on that drive."

    -- The node of bch needs 10 GB
    it "is refused with the room of the node alone, when the index is on another drive" $
      failureSentence bch (TooLittleRoom (Short "/mnt/node" NodeOnly 4000000000 10000000000 "the sentence of the indexer"))
        `shouldBe` "The drive of /mnt/node has 4 GB free, and the indexer of bch needs 10 GB there for its node. Free some room on that drive."
