{-# LANGUAGE OverloadedStrings #-}

-- | What fits a line to the screen. hw has one description of each view,
-- and no layout of its own for a narrow screen: a line is made of
-- pieces, and the parts of this module say where it may break.
--
-- A piece never breaks: an amount with its unit, a time, an address, a
-- path. A line breaks between two pieces, and only when the next piece
-- does not fit on a screen as wide as the terminal says
-- ("Haskoin.Wallet.Cli.Style"). A piece wider than the screen has a line
-- of its own and runs past the edge.
--
-- A text from outside hw, such as a label, is the exception
-- ('outsideText'): on a screen, one wider than a line breaks, so that no
-- part of it starts a line at the left edge, where the rows of a view
-- start.
--
-- * 'columns' and 'cellsLine': pieces side by side. What does not fit
--   goes on the next line, two columns in.
-- * 'spaced' and 'flow': words one space apart.
-- * 'commaList': the items of a list. What does not fit goes on the next
--   line, under the first item.
-- * 'sentence': words that wrap at 80 columns at most.
-- * 'outsideText': a label, whole when it fits, else on lines of its own.
--
-- All but 'sentence' break on a screen only. In a file or a pipe, the
-- line is whole, as it was before hw read the width of the screen: a
-- script reads the same lines whatever the terminal. A table is the
-- other exception: its rows are whole at any width
-- ('Haskoin.Wallet.Cli.PrettyPrinter.Table.tableLine').
module Haskoin.Wallet.Cli.Layout
  ( -- * Pieces side by side
    columns,
    spaced,
    Cell,
    plainCell,
    paddedCell,
    leftCell,
    rightCell,
    cellsLine,
    onScreenBreak,
    shownWidth,

    -- * Lists and words
    commaList,
    goingOn,
    flow,
    prose,
    proseIn,
    sentence,
    wordsOf,
    wordsIn,
    endingWith,

    -- * Text from outside
    outsideText,
  )
where

import Data.Char (GeneralCategory (..), generalCategory)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Cli.Wrap (screenColumns, shownWidth)
import Prettyprinter (Doc, align, annotate, column, concatWith, fillSep, flatAlt, group, hang, hardline, hsep, nest, nesting, pageWidth, pretty, vsep)
import qualified Prettyprinter.Internal as Internal

{- Pieces side by side -}

-- | Pieces side by side, two spaces apart. On a screen too narrow for
-- them, a piece that does not fit starts the next line, two columns in
-- from where the first one starts, and the pieces after it follow it
-- there.
columns :: [Doc Style] -> Doc Style
columns = cellsLine . map plainCell

-- | Pieces side by side, one space apart, as the words of a line that
-- names one thing: "to" and an address, then its label. On a screen too
-- narrow for them, a piece that does not fit starts the next line, as
-- in 'columns'.
spaced :: [Doc Style] -> Doc Style
spaced [] = mempty
spaced (first : rest) = hang 2 (first <> mconcat [onScreenBreak " " piece | piece <- rest])

-- | A piece of a line of 'cellsLine', with the spaces that keep it in its
-- column: those before it, when it keeps to the right of its column, and
-- those after it, when it keeps to the left. The spaces are apart from
-- the piece because they belong to the line: a piece that starts a line
-- or ends one has none.
data Cell = Cell !Int !(Doc Style) !Int

-- | A piece in no column
plainCell :: Doc Style -> Cell
plainCell doc = Cell 0 doc 0

-- | A piece with the spaces given before and after it, for one that has
-- two parts, each in a column of its own, as an amount and its unit
paddedCell :: Int -> Doc Style -> Int -> Cell
paddedCell = Cell

-- | A piece on the left of a column of the width given, in columns of
-- the terminal, with its text, which tells how wide it is
leftCell :: Int -> String -> Doc Style -> Cell
leftCell width content doc = Cell 0 doc (max 0 (width - shownWidth content))

-- | A piece on the right of a column of the width given, in columns of
-- the terminal, with its text, which tells how wide it is
rightCell :: Int -> String -> Doc Style -> Cell
rightCell width content doc = Cell (max 0 (width - shownWidth content)) doc 0

-- | Pieces side by side, two spaces apart, each in its column, so that
-- the lines of a listing line up. The last one gets no spaces after it:
-- a line ends without spaces.
--
-- On a screen too narrow for the line, a piece that does not fit starts
-- the next line, two columns in from where the first one starts, without
-- the spaces of its column, and the pieces after it follow it there. The
-- pieces that fit stay in their columns.
cellsLine :: [Cell] -> Doc Style
cellsLine [] = mempty
cellsLine (Cell before first after : rest) = hang 2 (spaces before <> first <> go after rest)
  where
    go _ [] = mempty
    -- The piece is in the group of the break before it, so that it
    -- moves whole to the next line before it breaks inside: a list
    -- after a title stays together when it fits on a line of its own
    go trailing (Cell leading doc after' : others) =
      onScreenBreak (spaces (trailing + 2 + leading)) doc <> go after' others
    spaces n = pretty (replicate n ' ')

-- | What separates a piece of a line from the one before it, then the
-- piece: the separator given when the piece fits on the line, and a new
-- line otherwise. Off a screen, in a file or a pipe, it is always the
-- separator: no line of a view breaks there
-- ("Haskoin.Wallet.Cli.Style").
onScreenBreak :: Doc Style -> Doc Style -> Doc Style
onScreenBreak apart piece = pageWidth $ \page -> case screenOf page of
  Just _ -> group (flatAlt hardline apart <> piece)
  Nothing -> apart <> piece

{- Lists and words -}

-- | Items one after the other, a comma between them. On a screen too
-- narrow for them, an item that does not fit starts the next line, and
-- the comma stays before the break. The next line starts where
-- 'goingOn' says.
commaList :: [Doc Style] -> Doc Style
commaList [] = mempty
commaList items@(first : rest) = goingOn items (first <> mconcat ["," <> onScreenBreak " " item | item <- rest])

-- | A list or a sentence of the pieces given, with its next lines where
-- they read best. They start under its first piece, so that it reads as
-- one block beside what comes before it on its line. When it starts so
-- far to the right that its widest piece does not fit there, they start
-- two columns in from the start of its line instead, if the piece fits
-- there: on a screen of 40 columns, an amount beside a name has no room
-- under the first one. Off a screen, they are always under the first
-- piece.
goingOn :: [Doc Style] -> Doc Style -> Doc Style
goingOn pieces body =
  pageWidth $ \page -> column $ \start -> nesting $ \margin ->
    if maybe False (goesIn start margin) (screenOf page) then nest 2 body else align body
  where
    -- The widest piece, with the comma that may follow it
    widest = 1 + maximum (0 : (shownWidth . renderPlain <$> pieces))
    goesIn start margin screen = start + widest > screen && margin + 2 + widest <= screen

-- | A sentence of words and amounts, wrapped at the width of the screen,
-- and at 80 columns at most ('screenColumns'), on a wider screen and off
-- a terminal too.
--
-- The layout wraps at the width of the screen and knows no other, so on
-- a wider screen the words are put on their lines here: each line takes
-- the words that fit, the first from the column the sentence starts at,
-- the others from that of its indentation.
sentence :: [Doc Style] -> Doc Style
sentence said = pageWidth $ \page -> case screenOf page of
  Just screen
    | screen > screenColumns ->
        column $ \start -> nesting $ \margin -> vsep (hsep <$> filledWithin (screenColumns - start) (screenColumns - margin) said)
  _ -> fillSep said

-- | Words put on lines, each line taking the words that fit: the first
-- line in the columns given first, the others in those given second
filledWithin :: Int -> Int -> [Doc Style] -> [[Doc Style]]
filledWithin _ _ [] = []
filledWithin firstWidth otherWidth (firstWord : rest) = go firstWidth [firstWord] (widthOf firstWord) rest
  where
    go _ row _ [] = [reverse row]
    go width row used (next : others)
      | used + 1 + widthOf next <= width = go width (next : row) (used + 1 + widthOf next) others
      | otherwise = reverse row : go otherWidth [next] (widthOf next) others
    widthOf = shownWidth . renderPlain

-- | The words of a text, for a sentence
wordsOf :: String -> [Doc Style]
wordsOf = map pretty . words

-- | The words of a text, each in the style, for a sentence or a 'flow' of
-- words in a colour with other pieces among them
wordsIn :: Style -> String -> [Doc Style]
wordsIn style = map (annotate style . pretty) . words

-- | The words of a sentence with a mark after the last one, without a
-- space: a comma or a colon, which must not start a line
endingWith :: Doc Style -> [Doc Style] -> [Doc Style]
endingWith _ [] = []
endingWith mark said = init said <> [last said <> mark]

-- | Words and amounts one space apart, on one line where the screen is
-- wide enough and in a file. On a screen too narrow for them, a word
-- that does not fit starts the next line, under the first word.
--
-- It is for a line of words that was always one line. A 'sentence' is
-- wrapped at 80 columns on any screen and in a file too: a line that
-- becomes one would change in the files and the scripts that read it.
flow :: [Doc Style] -> Doc Style
flow [] = mempty
flow (first : rest) = align (first <> mconcat [onScreenBreak " " word | word <- rest])

-- | A text of several words, which goes on to the next line between two
-- words on a screen too narrow for it ('flow'). A text that is not split in words is one piece,
-- which never breaks: a name, a time, a path.
prose :: String -> Doc Style
prose = flow . wordsOf

-- | A text of several words in a style ('prose')
proseIn :: Style -> String -> Doc Style
proseIn style = annotate style . prose

{- Text from outside -}

-- | A text that hw did not write, such as a label of a file, as a piece of
-- a line. It is given as the screen shows it, with its quotes and its
-- escapes ('Haskoin.Wallet.Util.quotedText'), and with the document it is
-- off a screen, which is printed as it always was.
--
-- On a screen, hw lays the text out itself. A text that fits on the line
-- where it starts is whole. One that does not fit moves whole to the next
-- line, where the line may break before it, as any piece does. One wider
-- than that line breaks at its spaces, and a word wider than the line
-- breaks at the edge (@textRows@). Every next line of the text starts
-- where the text started, and two columns in when it started at the left
-- edge.
--
-- The terminal must never break such a text. It goes on at the left edge,
-- where the rows of a view start, so a file could fill a line with blank
-- characters that are not spaces (U+2800, U+3000...), and then write what
-- looks like a row of the view, such as a recipient, on the next one.
-- Such a blank is text, and draws blank space inside the lines of the
-- text, as a space does.
--
-- Its width is counted in columns of the terminal (@textColumns@), so
-- that a text in Chinese, two columns a character, breaks before the edge
-- too. The layout of prettyprinter counts characters, so each line goes
-- to it with its width in columns (@columnText@).
outsideText :: Text -> Doc Style -> Doc Style
outsideText shown offScreen = pageWidth $ \page -> case screenOf page of
  Nothing -> offScreen
  Just screen -> column $ \start ->
    if start + width <= screen then columnText width shown else brokenText screen start width shown
  where
    width = textColumns shown

-- | A text from outside too wide for the room left on its line, on lines
-- of its own ('outsideText'), on a screen of the width given, from the
-- column given.
--
-- The first line tells the layout the width of the whole text, which it
-- does not have room for. A break before the text, where the line has
-- one, is then taken, as it is for any piece that does not fit: the text
-- starts a line of its own before it breaks. When the break is not taken,
-- the first line is followed by a line break, and the width it told counts
-- for nothing after it.
brokenText :: Int -> Int -> Int -> Text -> Doc Style
brokenText screen start width shown =
  align (nest (under - start) (concatWith (\above below -> above <> hardline <> below) (zipWith columnText widths rows)))
  where
    rows = textRows (screen - start) (screen - under) shown
    widths = width : (textColumns <$> drop 1 rows)
    -- A text at the left edge goes on two columns in: none of its lines
    -- but the first, which starts with its quote, may start there
    under = max 2 start

-- | A text as a document whose width, for the layout, is the one given in
-- columns of the terminal. The constructor of prettyprinter keeps the
-- width apart from the text, and the renderers print the text alone.
columnText :: Int -> Text -> Doc ann
columnText width shown
  | Text.null shown = mempty
  | otherwise = Internal.Text width shown

-- | A word of a text, as its cells and its width in columns: a cell is a
-- character with the marks that combine with it, such as an accent, which
-- a line never parts from it
data Measured = Measured [(Text, Int)] Int

-- | The lines of a text broken to fit: the first one in the columns given
-- first, the others in the columns given second. A line breaks at a space
-- of the text, which it drops. A word wider than a line of its own starts
-- one, and breaks at its edge, between two cells. An escape of the text,
-- such as @\\u202e@, is text by then, and breaks as any word does.
--
-- A line takes one cell at least, so that a text breaks on a line with no
-- room left too.
textRows :: Int -> Int -> Text -> [Text]
textRows firstRoom otherRoom = fill (max 1 firstRoom) [] . map measured . Text.splitOn " "
  where
    room = max 1 otherRoom
    -- The words of the line being filled come last first, with the room
    -- left after them
    fill _ row [] = [joined row]
    fill left row (word@(Measured _ wide) : rest)
      | needed <= left = fill (left - needed) (word : row) rest
      | not (null row) = joined row : fill room [] (word : rest)
      | otherwise = let (piece, after) = cutWord left word in joined [piece] : fill room [] (after : rest)
      where
        needed = wide + (if null row then 0 else 1)
    joined = Text.intercalate " " . map (\(Measured cells _) -> Text.concat (fst <$> cells)) . reverse
    measured word = let cells = cellsOf word in Measured cells (sum (snd <$> cells))

-- | How many columns of the terminal a text from outside takes: the sum
-- of its cells (@cellsOf@), each measured alone. A line of such a text is
-- counted the same way whether it fits whole or is a piece of a text
-- broken by hw ('outsideText').
--
-- The width of the whole text at once ('shownWidth') counts a character
-- by its neighbours too: an emoji followed by a zero-width joiner
-- (U+200D) counts nothing, so a chain of emoji joined that way counts as
-- one emoji. Most terminals draw each character of the chain: they would
-- break a line that hw counted as fitting, and go on at the left edge.
-- A terminal that draws the chain as one emoji gets a line broken a
-- little early.
textColumns :: Text -> Int
textColumns = sum . map snd . cellsOf

-- | The cells of a text with the width of each in columns of the
-- terminal: a cell is a character with the marks that combine with it,
-- such as an accent. A mark at the start of the text is a cell alone,
-- which the width of the screen counts as a character of its own.
cellsOf :: Text -> [(Text, Int)]
cellsOf text = [(cell, shownWidth (Text.unpack cell)) | cell <- Text.groupBy (\_ next -> isMark next) text]
  where
    isMark c = generalCategory c `elem` [NonSpacingMark, EnclosingMark]

-- | The first cells of a word that fit in the columns given, one at least,
-- and the cells after them
cutWord :: Int -> Measured -> (Measured, Measured)
cutWord room (Measured cells wide) = (Measured taken used, Measured (drop count cells) (wide - used))
  where
    count = max 1 (length (takeWhile (<= room) (scanl1 (+) (snd <$> cells))))
    taken = take count cells
    used = sum (snd <$> taken)
