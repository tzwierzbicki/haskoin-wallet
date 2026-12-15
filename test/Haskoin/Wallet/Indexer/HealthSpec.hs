{-# LANGUAGE OverloadedStrings #-}

module Haskoin.Wallet.Indexer.HealthSpec (spec) where

import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Indexer.Answer (SyncShown (..))
import Haskoin.Wallet.Indexer.Health
import Haskoin.Wallet.TestUtils
import Test.Hspec

spec :: Spec
spec = do
  describe "How far the sync of the indexer of hw is, from its health check" $ do
    -- The node's best header is above its best block: the node downloads
    it "is the height the index has read, of the node's best header, in a first sync" $
      syncShown (indexerReport [firstSyncAt (Just 166480)] 0 (Just 41620) (Just 166000))
        `shouldBe` Just (SyncRuns (Just 41620) (Just 166480))

    it "is the height of the index in a first sync that waits at the node's best block for the node's download" $
      syncShown (indexerReport [firstSyncAt (Just 166480)] 0 (Just 166000) Nothing)
        `shouldBe` Just (SyncRuns (Just 166000) (Just 166480))

    -- The first sync then says it has read up to 0
    it "has read no block before the index has the first one" $
      syncShown (indexerReport [firstSyncAt (Just 166480)] 0 Nothing (Just 166000))
        `shouldBe` Just (SyncRuns Nothing (Just 166480))

    it "has read block 0 once the index has it" $
      syncShown (indexerReport [firstSyncAt (Just 166480)] 0 (Just 0) (Just 166000))
        `shouldBe` Just (SyncRuns (Just 0) (Just 166480))

    it "has no height of the chain in a first sync whose node gave no best header yet" $
      syncShown (indexerReport [firstSyncAt Nothing] 0 Nothing Nothing)
        `shouldBe` Just (SyncRuns Nothing Nothing)

    it "is synced, at the height of the newest block of the index, once the first sync ended and the index follows the node" $
      syncShown (indexerReport [Store.nodeCheck nodeWell, Store.blocksCheck blocksWell, Store.mempoolCheck mempoolWell] 0 (Just 800000) Nothing)
        `shouldBe` Just (SyncEnded 800000)

    -- The node got blocks 790001 to 800000 while the indexer was stopped
    it "runs again while the index reads the blocks that the node got while the indexer was stopped" $
      syncShown
        ( indexerReport
            [ Store.nodeCheck (Store.NodeHealth True True True Nothing (Just (790001, 800001)) False),
              Store.blocksCheck (Store.BlocksHealth (Just 800000) 790000 3 60 (Just 14400))
            ]
            0
            (Just 790000)
            (Just 800000)
        )
        `shouldBe` Just (SyncRuns (Just 790000) (Just 800000))

    -- As Bitcoin Core does after some days off
    it "runs again while the node downloads the chain again" $
      syncShown (indexerReport [Store.nodeCheck (Store.NodeHealth True True False Nothing Nothing False), Store.blocksCheck (Store.BlocksHealth (Just 800000) 790000 3 60 (Just 14400))] 0 (Just 790000) Nothing)
        `shouldBe` Just (SyncRuns (Just 790000) (Just 800000))

    it "is not synced while the node does not answer: nothing says the index has its chain" $
      syncShown (indexerReport [Store.nodeCheck (nodeWith False True), Store.blocksCheck blocksWell] 0 (Just 800000) Nothing)
        `shouldBe` Just (SyncRuns (Just 800000) (Just 800000))

    it "is not shown for the report of a store, which gives no height of a wallet index" $
      syncShown (wellReport "btc") `shouldBe` Nothing

  describe "The addresses the indexer of hw refuses" $
    it "are those that the check of its wallet counts" $
      refusedAddresses (indexerReport [Store.nodeCheck nodeWell, Store.blocksCheck blocksWell] 3 (Just 800000) Nothing) `shouldBe` 3
