{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the commands of the indexer answer, for a person: startindexer,
-- stopindexer, indexerstatus, resyncindexer and deleteindexer
-- ("Haskoin.Wallet.Commands.Indexer"). Each answer ends with the next
-- step the user takes, if any, as a command to copy: the indexer runs
-- apart from hw, and hw asks it only once the configuration says so.
module Haskoin.Wallet.Cli.PrettyPrinter.Indexer
  ( indexerAnswerDoc,
  )
where

import Data.List (intersperse)
import Data.String.Conversions (cs)
import qualified Data.Text as Text
import Haskoin (Network (..))
import Haskoin.Wallet.Cli.Layout (prose, proseIn)
import Haskoin.Wallet.Cli.PrettyPrinter.Base (field, styled, text)
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (hwLine, metavarWord, optionWord, shellWord)
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Config (Server (..), localHostWord)
import Haskoin.Wallet.Indexer.Answer
import Prettyprinter (Doc, align, hsep, indent, vcat)

-- | The answer of a command of the indexer
indexerAnswerDoc :: IndexerAnswer -> Doc Style
indexerAnswerDoc = \case
  IndexerStarted net setUp runner asked ->
    paragraphs $
      [proseIn Good ("The indexer of " <> net.name <> " is set up.") | setUp]
        <> [runnerDoc net runner]
        <> [switchDoc net asked | asked /= Just LocalIndexer]
  IndexerStopped net ->
    proseIn Good ("The indexer of " <> net.name <> " stopped. hw startindexer starts it again.")
  IndexerResync net runner ->
    paragraphs
      [ proseIn Good ("The indexer of " <> net.name <> " reads the whole chain again from its next start."),
        runnerDoc net runner
      ]
  IndexerDeleted net folder bytes askedLocal ->
    paragraphs $
      proseIn Good ("Deleted " <> folder <> ", " <> megabytes bytes <> ".")
        : [ vcat
              [ prose ("hw still asks the indexer about " <> net.name <> ", which no longer runs. To give the network a server:"),
                indent 2 (hwLine "setconfig" [optionWord "--host", metavarWord (net.name <> "=URL")])
              ]
          | askedLocal
          ]
  IndexerStatuses [] ->
    vcat
      [ prose "No network has an indexer of hw. To set one up:",
        indent 2 (hwLine "startindexer" [optionWord "--network", metavarWord "NETWORK"])
      ]
  IndexerStatuses statuses -> paragraphs (statusDoc <$> statuses)

-- | How the indexer runs, once started: the service, or the command line
-- the user runs where no systemd of the user is
runnerDoc :: Network -> Runner -> Doc Style
runnerDoc net = \case
  AsService ->
    vcat
      [ prose ("The indexer of " <> net.name <> " runs in the background, as a service of systemd. Its first sync takes hours, or days. To see how far it is:"),
        indent 2 (hwLine "indexerstatus" [optionWord "--network", text net.name])
      ]
  ByHand command ->
    vcat
      [ prose "This computer has no systemd of the user. Run the indexer with this command, in your own way, and keep it running:",
        indent 2 (hsep (styled Command . shellWord . cs <$> command))
      ]

-- | How hw comes to ask the indexer about the network, given the server
-- it asks now, another or none
switchDoc :: Network -> Maybe Server -> Doc Style
switchDoc net asked =
  vcat
    [ prose $ case asked of
        Just (ServerAt address) -> "hw asks " <> cs address <> " about " <> net.name <> " until you switch to the indexer, best once its first sync ends:"
        _ -> "hw asks no server about " <> net.name <> " until you switch to the indexer, best once its first sync ends:",
      indent 2 (hwLine "setconfig" [optionWord "--host", text (net.name <> "=" <> cs localHostWord)])
    ]

-- | The state of the indexer of a network
statusDoc :: IndexerStatus -> Doc Style
statusDoc status =
  vcat $
    styled Heading ("Indexer of " <> status.network.name)
      : ( indent 2
            <$> [ row "Folder" (styled UserText status.folder),
                  row "Index" (indexDoc status.index),
                  row "Service" (serviceDoc status.service)
                ]
              <> lastLinesDoc status.service
              <> [ row "Health" healthDoc,
                   row "Asked" askedDoc
                 ]
              <> [row "Refused" (proseIn Waiting (show status.refused <> " addresses, until hw resyncindexer reads the chain again")) | status.refused > 0]
        )
  where
    -- A value that wraps goes on under its first line
    row name doc = field 8 name <> align doc
    healthDoc = case status.health of
      Left why -> proseIn Failure ("no answer: " <> cs why)
      Right [] -> proseIn Good "follows the chain"
      Right failing -> vcat (proseIn Waiting . cs <$> failing)
    askedDoc = case status.asked of
      Just LocalIndexer -> text "hw asks this indexer"
      Just (ServerAt address) -> prose ("hw asks " <> cs address <> ", not this indexer")
      Nothing -> prose ("no server, so hw does not sync " <> status.network.name)

indexDoc :: IndexShown -> Doc Style
indexDoc = \case
  IndexReady -> text "set up"
  IndexMissing -> proseIn Failure "none: hw startindexer sets one up"
  IndexUnusable why -> proseIn Failure (cs why)

serviceDoc :: ServiceShown -> Doc Style
serviceDoc = \case
  NoManager -> prose "none: this computer has no systemd of the user, so hw runindexer runs it"
  NoUnit -> prose "none: hw startindexer starts it"
  UnitIs word
    | word == "active" -> proseIn Good "runs"
    | otherwise -> text (cs word)
  UnitFailed _ -> proseIn Failure "failed, with these last lines:"

-- | The last lines of a service that failed, which say why, under the
-- value of its row
lastLinesDoc :: ServiceShown -> [Doc Style]
lastLinesDoc = \case
  UnitFailed lines' -> [indent 10 (styled UserText (cs line)) | line <- lines', not (Text.null line)]
  _ -> []

-- | Paragraphs, a blank line between two
paragraphs :: [Doc Style] -> Doc Style
paragraphs = vcat . intersperse mempty
