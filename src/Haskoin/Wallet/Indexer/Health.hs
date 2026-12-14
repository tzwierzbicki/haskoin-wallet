{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What indexerstatus reads in the health check of the indexer of hw:
-- how far its sync is, and the addresses it refuses.
--
-- The indexer answers @\/health@ as Haskoin Store 3 does, with the
-- checks that haskoin-core reads, and with a check of its own,
-- @wallet@, whose data haskoin-core keeps as it is. hw reads the numbers
-- of the checks, never their sentences, which are written for a person
-- and may change from one version of the indexer to the next.
--
-- = How far the sync is
--
-- The heights come from different checks at each stage of the indexer:
--
-- * In a first sync, the check @preparation@ is there and fails. It
--   holds the height of the node's best header. While the index reads
--   the blocks that the node has, @first-sync@ in the data of @wallet@
--   holds the height that the index has read, and the node's best block.
--
-- * Once the first sync ended, the checks @node@ and @blocks@ hold the
--   height of the index and of the node's best header. The index syncs
--   again while it reads the blocks that the node got while it was
--   stopped (@checking@ of @node@), and while the node downloads the
--   chain again, as Bitcoin Core does after some days off.
--
-- A first sync has stretches where no check gives the height of the
-- index: while it waits at the node's best block for the node's
-- download, or for a node that does not answer. Its progress is then
-- not known ('SyncRuns' with no height), rather than guessed.
module Haskoin.Wallet.Indexer.Health
  ( syncShown,
    refusedAddresses,
  )
where

import Data.Aeson (Value, withObject, (.:))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Maybe (catMaybes, isNothing, listToMaybe)
import Haskoin (BlockHeight)
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Indexer.Answer (SyncShown (..))

-- | How far the sync of the index is, from the checks of its health
syncShown :: Store.Health -> SyncShown
syncShown health
  | null preparations && all follows nodes, Just height <- indexed = SyncEnded height
  | otherwise = SyncRuns indexed (maximumMaybe chain)
  where
    details = (.detail) <$> health.checks
    preparations = [preparation | Store.PreparationDetail preparation <- details]
    nodes = [node | Store.NodeDetail node <- details]
    blocks = [block | Store.BlocksDetail block <- details]
    reading = [sync | Just sync <- walletData firstSync <$> details]
    indexed = listToMaybe (map fst reading <> map (.blocks) blocks)
    chain = catMaybes (map (.headers) preparations <> map (.headers) blocks) <> map snd reading
    -- The index follows its node: the node answers and has the chain of
    -- the network, and the index has not stopped, and is not reading the
    -- blocks that the node got before its start
    follows :: Store.NodeHealth -> Bool
    follows node = node.rpc && node.synced && isNothing node.stop && isNothing node.checking

-- | The addresses the index refuses until a new first sync, which the
-- check @wallet@ counts
refusedAddresses :: Store.Health -> Integer
refusedAddresses health = sum (catMaybes (walletData refused . (.detail) <$> health.checks))
  where
    refused = withObject "wallet" (.: "refused-addresses")

-- | How far a first sync has read, in the data of the check @wallet@:
-- the height that the index has read, and the node's best block. It is
-- null once the index follows the node.
firstSync :: Value -> Parser (BlockHeight, BlockHeight)
firstSync = withObject "wallet" $ \fields -> do
  sync <- fields .: "first-sync"
  withObject "first-sync" (\heights -> (,) <$> heights .: "height" <*> heights .: "node-height") sync

-- | A field of the data of the check @wallet@, if the check is that one
-- and holds the field
walletData :: (Value -> Parser a) -> Store.Detail -> Maybe a
walletData field = \case
  Store.OtherDetail "wallet" value -> parseMaybe field value
  _ -> Nothing

-- | The highest of the heights, if there is one
maximumMaybe :: [BlockHeight] -> Maybe BlockHeight
maximumMaybe [] = Nothing
maximumMaybe heights = Just (maximum heights)
