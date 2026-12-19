{-# LANGUAGE OverloadedStrings #-}

-- | The style of the reports of hw, and the layout that puts a report on
-- its pages. Every report of the command report is written through this
-- module, so they all look the same: the same title block, the same
-- tables, the same footer.
--
-- = What a report is made of
--
-- A report is a title and a list of blocks, from top to bottom: a
-- section heading, a list of facts, a table, a list of notes. The types
-- are t'Report' and t'Block'. A module that makes a report says what it
-- holds, in these blocks, and nothing of where each line goes
-- ("Haskoin.Wallet.Report.BalanceStatement"). This module places the blocks
-- on pages ('reportPages'), and "Haskoin.Wallet.Report.Pdf" writes the
-- pages to a file.
--
-- The split keeps the style in one place. A new report gets it for free,
-- and a change of the style changes every report at once.
--
-- = The style
--
-- A report goes to a tax office or to an accountant. It has to read as a
-- statement of a bank or of an accounting firm does: plain, exact, and
-- easy to check.
--
-- * One family of type in two weights, in black and in one dark blue.
--   Colour says what is a title, and nothing else.
--
-- * Numbers stand in columns, aligned on the right. Every amount has all
--   its decimals, so the decimal points line up down a column.
--
-- * A total has a rule above it and a double rule below it, as on a
--   balance sheet.
--
-- * Every page says which report it is of, and its number among how
--   many, so that a page that went missing is noticed.
--
-- * The first page has the logo of hw at its top right, small, in the
--   colours of the report (@logoMarks@). Nothing else names a program.
--   A report is the statement of its owner, not an advertisement.
--
-- * Nothing runs into what is beside it. A text wider than its place
--   goes on to the next line, the title of a column included.
--
-- = Pages
--
-- The layout goes down the page and starts a new one when the next
-- thing does not fit. A table that goes on to the next page starts
-- there with its column titles again.
--
-- A row of a table, a fact, a note and a heading are each placed as one
-- item (@placeItems@). An item that does not fit at the foot of a page
-- moves whole to the next one. Only an item higher than a page is cut:
-- a row with a label of hundreds of words, or a group heading below
-- which the description of a portfolio is as long. It starts where the
-- layout is, and is cut between two of its lines, as many times as it
-- takes. The next page goes on with it, below the titles of the columns
-- again for a row. A line of a row is a line of each of its cells at
-- the same height, so the first line keeps the day and the amounts. Word
-- processors and the printing of web pages cut a row of a table that is
-- higher than a page in the same way. Moving such an item whole would
-- not help, and drawing it whole ran over the foot of the page and off
-- the paper.
--
-- A heading is never the last thing on a page. It moves to the next one
-- with the start of what it heads: the first row of a table below the
-- titles of its columns, the first fact, or the first note. A heading
-- may head another heading, as a section heads its first group. All of
-- them then move together, with the start of what the last one heads.
-- What comes after that start may go on to the next page. The start of
-- an item that is cut is its first line: a heading stays with the first
-- line of a row higher than a page, and the row goes on below it.
--
-- The layout measures that start exactly (@startHeight@). A fixed
-- allowance was tried first, such as the room of a short table below a
-- section heading. It left a heading alone whenever the start was
-- higher than the allowance, and whenever the heading below it asked
-- for its own room and did not get it.
--
-- A text that is wider than its place goes on to the next line, at a
-- space where there is one ('wrapText'). Nothing is cut short: a label
-- reads whole, on as many lines as it needs.
--
-- = A page laid out by hand
--
-- A sheet to write a mnemonic on is no report: it is one page whose parts
-- have fixed places, with lines to write on that take the room left
-- ("Haskoin.Wallet.Report.MnemonicSheet"). It places its own marks, and
-- takes from here what makes a page of hw look like one: the measures of
-- the page, the colours, the title block with the logo ('titleMarks'),
-- the foot ('footerMarks') and the numbered notes ('notesMarks').
module Haskoin.Wallet.Report.Layout
  ( Report (..),
    Block (..),
    Fact (..),
    Table (..),
    Column (..),
    Align (..),
    Row (..),
    RowKind (..),
    Cell (..),
    plainCell,
    remarkCell,
    wideRemarkCell,
    reportPages,
    reportPdf,
    wrapText,

    -- * The style, for a page that is laid out by hand
    paper,
    contentLeft,
    contentRight,
    contentBottom,
    navy,
    ink,
    grey,
    hairline,
    bodySize,
    textAt,
    textEndingAt,
    titleMarks,
    footerMarks,
    notesHeight,
    notesMarks,
  )
where

import qualified Data.ByteString as BS
import Data.List (transpose)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (ZonedTime)
import Haskoin.Wallet.Logo (logoName, nameBits)
import Haskoin.Wallet.Report.Pdf

{- What a report holds -}

-- | A report: what its first page says at the top, what every page says
-- at the bottom, and its blocks from the first to the last
data Report = Report
  { -- | The kind of document, in small capitals above the title, such as
    -- "Statement of cryptocurrency holdings"
    reportKind :: !Text,
    -- | The title, in large type
    reportTitle :: !Text,
    -- | The line below the title, such as the date the report is for
    reportSubtitle :: !Text,
    -- | What the foot of every page says on the left, so that a page on
    -- its own still tells which report it is of
    reportFooter :: !Text,
    reportBlocks :: ![Block]
  }
  deriving (Eq, Show)

-- | A part of a report. The blocks follow each other down the pages.
data Block
  = -- | The heading of a section of the report
    SectionBlock !Text
  | -- | The heading of a group inside a section, with a remark beside it
    -- in lighter type, or none: the name of a portfolio, and its
    -- description
    GroupBlock !Text !Text
  | -- | Facts about the report, a name and its value each
    FactsBlock ![Fact]
  | TableBlock !Table
  | -- | Notes, numbered from 1 in the order given
    NotesBlock ![Text]
  deriving (Eq, Show)

-- | A fact: its name, and its value on one line or on several
data Fact = Fact
  { factName :: !Text,
    factLines :: ![Text]
  }
  deriving (Eq, Show)

-- | A table: its columns, and its rows, each with a cell for each
-- column
data Table = Table
  { tableColumns :: ![Column],
    tableRows :: ![Row]
  }
  deriving (Eq, Show)

-- | A column of a table: its title, its share of the width of the table
-- among the shares of all the columns, and the side its cells are
-- aligned on. Amounts and counts are aligned on the right.
data Column = Column
  { columnTitle :: !Text,
    columnShare :: !Double,
    columnAlign :: !Align
  }
  deriving (Eq, Show)

-- | The side the cells of a column are aligned on
data Align = AlignLeft | AlignRight
  deriving (Eq, Show)

-- | A row of a table. A total is in bold, with a rule above it and a
-- double rule below it.
data Row = Row
  { rowKind :: !RowKind,
    rowCells :: ![Cell]
  }
  deriving (Eq, Show)

-- | What a row of a table is: one of its rows, or the total of the rows
-- above it
data RowKind = BodyRow | TotalRow
  deriving (Eq, Show)

-- | A cell of a table: its text, and a remark below it in smaller,
-- lighter type, or none. The remark is where the label of an address
-- goes: it may be long, and takes as many lines as it needs under the
-- address.
data Cell = Cell
  { cellText :: !Text,
    cellRemark :: !Text,
    -- | Whether the remark may run on below the cells to the right of
    -- this one, as far as the right edge of the table
    -- ('wideRemarkCell')
    cellRemarkRunsOn :: !Bool
  }
  deriving (Eq, Show)

-- | A cell with its text alone
plainCell :: Text -> Cell
plainCell text = Cell text "" False

-- | A cell with its text and a remark below it, which stays in the
-- column of the cell
remarkCell :: Text -> Text -> Cell
remarkCell text remark = Cell text remark False

-- | A cell with its text and a remark below it that runs on below the
-- cells to its right, as far as the right edge of the table. It is for
-- a remark that is wider than any column and must still read whole on
-- one line, such as the identifier of a transaction below its
-- description.
--
-- The remark starts at the left edge of its cell, whatever side the
-- column is aligned on. The cells to its right must have no remark of
-- their own, or the two would be written one over the other.
wideRemarkCell :: Text -> Text -> Cell
wideRemarkCell text remark = Cell text remark True

{- The page -}

-- The measures below are in points, 72 to the inch, from the top left
-- corner of the page.

-- | The paper of the reports
paper :: Paper
paper = a4

-- | The left and right edges of what a page holds: margins of 20
-- millimetres
contentLeft, contentRight :: Double
contentLeft = 56.7
contentRight = paperWidth paper - 56.7

contentWidth :: Double
contentWidth = contentRight - contentLeft

-- | Where the blocks start on the first page, below the title block,
-- and on every other page
firstPageTop, otherPageTop :: Double
firstPageTop = 150
otherPageTop = 66

-- | The lowest a block may reach, above the footer
contentBottom :: Double
contentBottom = paperHeight paper - 74

{- The colours and the type -}

-- | The dark blue of the titles and of the heavy rules
navy :: Colour
navy = Colour 0.09 0.16 0.30

-- | The near black of the text
ink :: Colour
ink = Colour 0.11 0.12 0.14

-- | The grey of what comes second: column titles, remarks, the footer
grey :: Colour
grey = Colour 0.40 0.43 0.47

-- | The light grey of the rules between the rows of a table
hairline :: Colour
hairline = Colour 0.83 0.85 0.88

-- | The sizes of the type
bodySize, remarkSize, columnTitleSize, noteSize, footerSize :: Double
bodySize = 8.5
remarkSize = 7.5
columnTitleSize = 6.8
noteSize = 8
footerSize = 7.5

-- | A line of running text, with no spacing between its characters
textAt :: Double -> Double -> Font -> Double -> Colour -> Text -> Mark
textAt x baseline font size colour = TextMark x baseline font size colour 0

-- | A line of text that ends at a place: its left end follows from its
-- width
textEndingAt :: Double -> Double -> Font -> Double -> Colour -> Text -> Mark
textEndingAt right baseline font size colour text =
  textAt (right - textWidth font size 0 text) baseline font size colour text

{- Wrapping -}

-- | A text on as many lines as it needs to fit a width, in a font at a
-- size. A line ends at a space where it can. A word wider than the
-- width, such as a long address, goes on to the next line where it
-- stops fitting. Such a word is cut in composed form, the form a mark
-- shows ('shownText'), so a letter and an accent that make one character
-- there stay together. A text with no word gives no line.
wrapText :: Font -> Double -> Double -> Text -> [Text]
wrapText font size = wrapSpacedText font size 0

-- | 'wrapText' for a text written with room between its characters, as
-- the titles of the columns are: the room counts in the width of a line.
--
-- Each word is measured once, and a word wider than a line once more,
-- character by character, as it is cut. A line or a piece of a word is
-- measured by adding up the measures of what it holds ('TextMeasure').
-- Measuring the whole line again for each word, and the whole rest of a
-- long word for each piece cut from it, made the time grow with the
-- square of a long word. The composed form of a word, which a measure
-- takes, is made in pieces, so that a long run of accents costs no more
-- ('shownText'). So the time grows with the length of the text.
wrapSpacedText :: Font -> Double -> Double -> Double -> Text -> [Text]
wrapSpacedText font size spacing width = reverse . finish . foldl' place ([], Nothing) . concatMap pieces . Text.words
  where
    fits measure = measuredWidth font size spacing measure <= width
    space = textMeasure font " "
    -- A word that fits is one piece. A wider one is cut where it stops
    -- fitting, as often as it takes.
    pieces word
      | fits measure = [(word, measure)]
      | otherwise = cut (composedMeasures font word)
      where
        measure = textMeasure font word
    -- A piece takes the characters of the word while they fit, and one
    -- at least
    cut chars = case chars of
      [] -> []
      (char, measure) : rest -> piece [char] measure rest
    piece taken measure rest = case rest of
      (char, charMeasure) : others
        | fits (measure <> charMeasure) -> piece (char : taken) (measure <> charMeasure) others
      _ -> (Text.pack (reverse taken), measure) : cut rest
    -- The line being filled, as its words, the last one first, and its
    -- measure
    place (done, line) (word, measure) = case line of
      Nothing -> (done, Just ([word], measure))
      Just (lineWords, lineMeasure)
        | fits joined -> (done, Just (word : lineWords, joined))
        | otherwise -> (written lineWords : done, Just ([word], measure))
        where
          joined = lineMeasure <> space <> measure
    written = Text.unwords . reverse
    finish (done, line) = maybe done ((: done) . written . fst) line

{- The layout -}

-- | Where the layout is: the pages that are full, the newest first, the
-- marks of the page it is on, the newest first, and how far down that
-- page it has come
data Layout = Layout
  { layoutDone :: ![[Mark]],
    layoutPage :: ![Mark],
    layoutY :: !Double
  }

-- | Draw marks on the page the layout is on
draw :: [Mark] -> Layout -> Layout
draw marks layout = layout {layoutPage = reverse marks <> layoutPage layout}

-- | Move down the page
moveDown :: Double -> Layout -> Layout
moveDown height layout = layout {layoutY = layoutY layout + height}

-- | Start a new page
newPage :: Layout -> Layout
newPage layout = Layout (reverse (layoutPage layout) : layoutDone layout) [] otherPageTop

-- | Whether the layout is at the top of a page, where a block needs no
-- room above it
atPageTop :: Layout -> Bool
atPageTop layout = null (layoutPage layout)

-- | Whether the height given still fits on the page the layout is on.
--
-- A hundredth of a point of slack is allowed. The room for a heading
-- and for what it heads is asked for at once, and again for each part
-- as it is placed. The same heights added in another order may differ
-- in their last digit, and must still give the same answer.
fitsOnPage :: Double -> Layout -> Bool
fitsOnPage height layout = layoutY layout + height <= contentBottom + 0.01

-- | Start a new page unless the height given still fits on this one.
-- At the top of a page there is no more room to be had on another one.
ensureRoom :: Double -> Layout -> Layout
ensureRoom height layout
  | fitsOnPage height layout = layout
  | atPageTop layout = layout
  | otherwise = newPage layout

-- | Whether the height given fits on a new page, below what begins it
-- and below the room given, which headings above take there
fitsNewPage :: Double -> (Layout -> Layout) -> Double -> Bool
fitsNewPage above continued height = fitsOnPage height (continued (Layout [] [] (otherPageTop + above)))

-- | Leave room above a block, unless it starts a page
gapAbove :: Double -> Layout -> Layout
gapAbove height layout
  | atPageTop layout = layout
  | otherwise = moveDown height layout

{- Items -}

-- | A line of an item: its marks, given the top of the line; how far
-- down the next line starts; and how far down the item reaches when it
-- ends with this line. The last is the room the line needs when it is
-- the last one on its page.
--
-- The marks of a line come in groups, one for each cell of a row. The
-- lines of an item on a page are drawn group by group: the text of a
-- cell, then its remark, then the next cell. The file then holds the
-- text of a cell in one piece, as a reader copies it or reads it aloud,
-- and not mixed line by line with the cells beside it.
data ItemLine = ItemLine
  { lineMarks :: Double -> [[Mark]],
    lineStep :: !Double,
    lineDepth :: !Double
  }

-- | What the layout places as one: a row of a table, a fact, a note or a
-- heading. Its lines, from the top down; the marks below its last line,
-- given its bottom, such as the rule below a row; and the room it needs
-- below it on its page, which is the start of what a heading heads.
data Item = Item
  { itemLines :: ![ItemLine],
    itemBelow :: Double -> [Mark],
    itemFollow :: !Double
  }

-- | How high lines are, one below the other, from the top of the first
-- to the bottom of the last
linesHeight :: [ItemLine] -> Double
linesHeight [] = 0
linesHeight [line] = lineDepth line
linesHeight (line : rest) = lineStep line + linesHeight rest

-- | How high an item is, with the room it needs below it
itemNeed :: Item -> Double
itemNeed item = linesHeight (itemLines item) + itemFollow item

-- | Put the items of a block on the pages, one after the other, each
-- whole where it fits.
--
-- The first item starts where the layout is: 'placeBlocks' has made
-- room for its start, and a heading above it stays with it. An item
-- after it that does not fit in the room left moves whole to a new page
-- when it fits there. An item that is higher than that, such as a row
-- with a label of hundreds of words, is cut between two of its lines
-- (@placeLines@). A new page begins with what is given, such as the
-- titles of the columns of a table.
placeItems :: (Layout -> Layout) -> [Item] -> Layout -> Layout
placeItems continued items start = foldl' place start (zip (False : repeat True) items)
  where
    place layout (mayMove, item)
      | mayMove && not (fitsOnPage need layout) && fitsNewPage 0 continued need = placeLines continued item (continued (newPage layout))
      | otherwise = placeLines continued item layout
      where
        need = itemNeed item

-- | The lines of an item, from where the layout is, each on the page it
-- fits on. A line that does not fit goes on to a new page, and the lines
-- after it follow it there. So an item higher than a page is cut between
-- two lines, and goes on over as many pages as it takes: nothing is
-- lost, and nothing runs into the foot of a page. The last line needs
-- the room the item asks for below it, and the marks below the item go
-- below that line.
placeLines :: (Layout -> Layout) -> Item -> Layout -> Layout
placeLines continued item = go [] (itemLines item)
  where
    -- The marks of the lines on the page so far, the last line first.
    -- They are drawn when the page or the item ends.
    go _ [] layout = layout
    go onPage [line] layout =
      let (lines', room) = placeLine onPage (lineDepth line + itemFollow item) line layout
       in below (moveDown (lineDepth line) (drawLines lines' room))
    go onPage (line : rest) layout =
      let (lines', room) = placeLine onPage (lineDepth line) line layout
       in go lines' rest (moveDown (lineStep line) room)
    -- A page that holds no line yet has no more room to give on another
    placeLine onPage need line layout
      | fitsOnPage need layout || (null onPage && atPageTop layout) = (lineMarks line (layoutY layout) : onPage, layout)
      | otherwise =
          let room = continued (newPage (drawLines onPage layout))
           in ([lineMarks line (layoutY room)], room)
    below layout = draw (itemBelow item (layoutY layout)) layout

-- | Draw the marks of lines, given the last line first: group by group
-- (@ItemLine@)
drawLines :: [[[Mark]]] -> Layout -> Layout
drawLines lines' = draw (concat (concat (transpose (reverse lines'))))

-- | How high the start of an item is: what must be on one page with what
-- comes above it, such as a heading. The headings above it take the
-- room given on a new page. The start is the whole item, with the room
-- it needs below it, when it fits there. Else the item is cut
-- (@placeLines@), and its start is its first line: a heading then stays
-- with the first line of a row higher than a page, where the row starts.
itemStart :: Double -> (Layout -> Layout) -> Item -> Double
itemStart above continued item = case itemLines item of
  first : _ : _ | not (fitsNewPage above continued (itemNeed item)) -> lineDepth first
  _ -> itemNeed item

-- | The marks of an item placed whole below the height given, on one
-- page
itemMarks :: Double -> Item -> [Mark]
itemMarks top item =
  concat (concat (transpose (zipWith lineMarks (itemLines item) (scanl (+) top (lineStep <$> itemLines item)))))
    <> itemBelow item (top + linesHeight (itemLines item))

-- | The pages of a report, each as its marks, with the title block on
-- the first one and the footer on each
reportPages :: Report -> [[Mark]]
reportPages report = zipWith framed [1 ..] bodies
  where
    -- The marks of the page being laid out are kept the newest first
    start = Layout [] (reverse (titleMarks (reportKind report) (reportTitle report) (reportSubtitle report))) firstPageTop
    end = placeBlocks (reportBlocks report) start
    bodies = reverse (reverse (layoutPage end) : layoutDone end)
    framed number body = pageTop number <> body <> footerMarks (reportFooter report) (pageOf number (length bodies))
    pageOf :: Int -> Int -> Text
    pageOf number count = "Page " <> Text.pack (show number) <> " of " <> Text.pack (show count)
    -- The first page has the rule of its title block. The others start
    -- with a thinner one.
    pageTop :: Int -> [Mark]
    pageTop 1 = []
    pageTop _ = [BoxMark contentLeft 42 contentWidth 1 navy]

-- | The report as the bytes of its PDF file, made at the time given
reportPdf :: ZonedTime -> Report -> BS.ByteString
reportPdf created report =
  pdfDocument (DocumentInfo (reportTitle report <> ", " <> reportSubtitle report) created) paper (reportPages report)

-- | The baseline of the kind of document, the first line of text of the
-- first page
kindBaseline :: Double
kindBaseline = 70

-- | The top of a first page: a heavy rule, the kind of document in
-- small capitals, the title and the line below it, and the logo at the
-- top right
titleMarks :: Text -> Text -> Text -> [Mark]
titleMarks kind title subtitle =
  [ BoxMark contentLeft 42 contentWidth 3 navy,
    TextMark contentLeft kindBaseline Bold 7.5 grey 1.2 (Text.toUpper kind),
    textAt contentLeft 99 Bold 25 navy title,
    textAt contentLeft 120 Regular 12 ink subtitle
  ]
    <> logoMarks

-- | The side of a square of the logo, and the room from the left of one
-- square to the left of the next, across and down
logoSquare, logoPitch :: Double
logoSquare = 4.4
logoPitch = 6.2

-- | The size of the name of the logo, and the room between the squares
-- and the name. At this size the letter h is as high as the two rows of
-- squares.
logoNameSize, logoNameGap :: Double
logoNameSize = 14.5
logoNameGap = 7

-- | The logo of hw, at the top right of the first page: the bits of its
-- name as two rows of squares, and the name after them
-- ("Haskoin.Wallet.Logo"). A set bit is a square in the dark blue of the
-- titles. A clear bit is one in the light grey of the hairlines.
--
-- The logo ends at the right edge of the page, and stands on the line
-- of the kind of document. That line has room on its right in every
-- report. The line of the title does not: the title of a payment
-- confirmation reaches under the place of the logo.
--
-- The logo is on the first page only. The other pages have the name of
-- the report at their foot, which is what tells them apart.
--
-- It is made of the marks every page is made of, filled boxes and a
-- text, so the PDF writer needs nothing new for it.
logoMarks :: [Mark]
logoMarks = squares <> [textAt nameLeft kindBaseline Bold logoNameSize navy name]
  where
    name = Text.pack logoName
    rows = nameBits logoName
    -- From the right: the name, the room before it, then the squares
    nameLeft = contentRight - textWidth Bold logoNameSize 0 name
    squaresWidth = logoPitch * 7 + logoSquare
    squaresLeft = nameLeft - logoNameGap - squaresWidth
    -- The last row stands on the baseline, and the rows above it follow
    -- from there
    lastRowTop = kindBaseline - logoSquare
    rowTop row = lastRowTop - logoPitch * fromIntegral (length rows - 1 - row)
    squares =
      [ BoxMark (squaresLeft + logoPitch * fromIntegral column) (rowTop row) logoSquare logoSquare (if set then navy else hairline)
      | (row, bits) <- zip [0 :: Int ..] rows,
        (column, set) <- zip [0 :: Int ..] bits
      ]

-- | The foot of a page: a thin rule, a text on the left and one on the
-- right. A report has its name on the left, and the number of the page
-- among how many on the right.
footerMarks :: Text -> Text -> [Mark]
footerMarks left right =
  [ RuleMark contentLeft contentRight (paperHeight paper - 56) 0.5 hairline,
    textAt contentLeft baseline Regular footerSize grey left,
    textEndingAt contentRight baseline Regular footerSize grey right
  ]
  where
    baseline = paperHeight paper - 43

-- | Put the blocks on the pages, from the first to the last. Before
-- each block the layout makes sure its start fits on the page, and
-- starts a new page when it does not (@startHeight@).
--
-- The layout keeps the room that the headings just placed would take on
-- a new page (@headingsAbove@): the start of what they head is measured
-- below them.
placeBlocks :: [Block] -> Layout -> Layout
placeBlocks = go 0
  where
    go _ [] layout = layout
    go above blocks@(block : following) layout =
      let room = ensureRoom (startHeight above blocks) layout
       in case placingOf block of
            HeadingPlacing gap headingLines ->
              go (headingsAbove (above + gap) headingLines) following (placeItems id [headingItem (above + gap) headingLines following] (gapAbove gap room))
            ItemsPlacing continued items below ->
              go 0 following (moveDown below (placeItems continued items (continued room)))

-- | How high the start of the blocks given is: what must be on one
-- page, from the top of the first block. The headings above the blocks,
-- which move with them, take the room given on a new page.
--
-- A heading must not be the last thing on a page, so its start is
-- itself and the start of what follows it. A section that heads a group
-- that heads a table thus starts with both headings, the titles of the
-- columns and the first row. The start of any other block is the start
-- of its first item ('itemStart'): the whole item when it fits on a page
-- below the headings above it, or else its first line. A heading above
-- an item higher than that thus stays with the first line of the item,
-- and the item is cut below it.
--
-- The room above a heading is counted, though a heading at the top of
-- a page has none. A heading that moves to a new page then asks for a
-- little more than it takes, which a new page always has.
startHeight :: Double -> [Block] -> Double
startHeight _ [] = 0
startHeight above (block : following) = case placingOf block of
  HeadingPlacing gap headingLines -> gap + itemStart (above + gap) id (headingItem (above + gap) headingLines following)
  ItemsPlacing continued items _ -> beginningHeight continued + maybe 0 (itemStart above continued) (listToMaybe items)

-- | How high what begins items and each page they go on to is: the
-- titles of the columns of a table, or nothing
beginningHeight :: (Layout -> Layout) -> Double
beginningHeight continued = layoutY (continued (Layout [] [] 0))

-- | What the layout places of a block
data Placing
  = -- | A heading: the room above it, and its lines
    HeadingPlacing !Double ![ItemLine]
  | -- | Items: what begins them, and each new page they go on to, such
    -- as the titles of the columns of a table; the items; and the room
    -- below the last one
    ItemsPlacing (Layout -> Layout) ![Item] !Double

-- | How the layout places a block
placingOf :: Block -> Placing
placingOf block = case block of
  SectionBlock title -> HeadingPlacing sectionGap (sectionLines title)
  GroupBlock title remark -> HeadingPlacing groupGap (groupLines title remark)
  FactsBlock facts -> ItemsPlacing id (factItem <$> facts) 6
  TableBlock table ->
    let columns = placedColumns (tableColumns table)
     in ItemsPlacing (placeColumnTitles columns) (rowItems columns (tableRows table)) 8
  NotesBlock notes -> ItemsPlacing id (noteItems notes) 0

-- | A heading as an item: its lines, and below them the room for the
-- start of what follows it, so that it is never the last thing on a
-- page. The room given is what the headings above it take on a new
-- page, with the room above this one.
headingItem :: Double -> [ItemLine] -> [Block] -> Item
headingItem above headingLines following = Item headingLines (const []) (startHeight (headingsAbove above headingLines) following)

-- | The room that headings take on a new page above what they head: the
-- room given, which the headings above the last one take, then the lines
-- of the last one. A heading higher than a page is cut (@placeLines@),
-- and what it heads then needs only its last line above it: that line
-- moves to a new page with the start of what it heads when that start
-- does not fit below it. Counting the whole heading would make the
-- start of what it heads look higher than a page, and cut a row that
-- fits on one.
headingsAbove :: Double -> [ItemLine] -> Double
headingsAbove above headingLines
  | fitsNewPage above id (linesHeight headingLines) = above + linesHeight headingLines
  | otherwise = linesHeight (drop (length headingLines - 1) headingLines)

-- | The room above the heading of a section, and how high the heading
-- is with the room below it
sectionGap, sectionHeight :: Double
sectionGap = 26
sectionHeight = 26

-- | The line of a section heading
sectionLines :: Text -> [ItemLine]
sectionLines title = [ItemLine (\top -> [[textAt contentLeft (top + 12) Bold 12.5 navy title]]) sectionHeight sectionHeight]

-- | The room above the heading of a group
groupGap :: Double
groupGap = 12

-- | The size of the title of a group
groupTitleSize :: Double
groupTitleSize = 9.5

-- | Where the remark of a group starts when it is beside the title
groupRemarkLeft :: Text -> Double
groupRemarkLeft title = contentLeft + textWidth Bold groupTitleSize 0 title + 10

-- | The lines of the remark of a group that go below its title: none
-- when there is no remark, or when it fits beside the title
groupRemarkBelow :: Text -> Text -> [Text]
groupRemarkBelow title remark
  | Text.null remark = []
  | groupRemarkLeft title + textWidth Regular bodySize 0 remark <= contentRight = []
  | otherwise = wrapText Regular bodySize contentWidth remark

-- | The room from one line of a remark below the title of a group to
-- the next
groupRemarkLeading :: Double
groupRemarkLeading = 12

-- | The lines of the heading of a group: its title, with its remark
-- beside it when it fits there, then the lines of a remark too long for
-- that, below the title
groupLines :: Text -> Text -> [ItemLine]
groupLines title remark = titleLine : (remarkLine <$> below)
  where
    below = groupRemarkBelow title remark
    titleLine =
      groupLine $ \baseline ->
        textAt contentLeft baseline Bold groupTitleSize ink title
          : [textAt (groupRemarkLeft title) baseline Regular bodySize grey remark | not (Text.null remark), null below]
    remarkLine text = groupLine (\baseline -> [textAt contentLeft baseline Regular bodySize grey text])
    groupLine marks = ItemLine (pure . marks . (+ 11)) groupRemarkLeading 20

-- | Where the value of a fact starts, to the right of its name
factValueLeft :: Double
factValueLeft = contentLeft + 118

-- | The room from one line of a fact to the next
factLeading :: Double
factLeading = 13.5

-- | The lines of the value of a fact as the layout writes them: each
-- line given, on as many lines as it needs. A line without a word stays
-- as an empty line.
factValueLines :: Fact -> [Text]
factValueLines fact = concatMap (orBlank . wrapText Regular bodySize (contentRight - factValueLeft)) (factLines fact)
  where
    orBlank [] = [""]
    orBlank textLines = textLines

-- | A fact as an item: its name in grey, then its value, a line of the
-- item for each line of the value. A value of several lines keeps its
-- name on the first one, and a fact without a value is its name alone.
factItem :: Fact -> Item
factItem fact = Item (factLine <$> valueMarks) (const []) 0
  where
    name baseline = textAt contentLeft baseline Regular bodySize grey (factName fact)
    value baseline text = textAt factValueLeft baseline Regular bodySize ink text
    valueMarks = case factValueLines fact of
      [] -> [\baseline -> [name baseline]]
      first : others -> (\baseline -> [name baseline, value baseline first]) : [\baseline -> [value baseline text] | text <- others]
    factLine marks = ItemLine (pure . marks . (+ 10)) factLeading factLeading

-- | A column of a table as the layout places it: where it starts and
-- ends, with a gutter kept clear on the side its neighbour is
data Placed = Placed
  { placedColumn :: !Column,
    placedLeft :: !Double,
    placedRight :: !Double
  }

-- | The room kept clear between two columns
gutter :: Double
gutter = 12

-- | The columns of a table across the width of the page, each with its
-- share
placedColumns :: [Column] -> [Placed]
placedColumns columns = zipWith3 Placed columns lefts (drop 1 lefts)
  where
    total = sum (columnShare <$> columns)
    widths = [contentWidth * columnShare column / total | column <- columns]
    lefts = scanl (+) contentLeft widths

-- | Where the text of a column goes: from its left edge for a column
-- aligned on the left, up to its right edge for one aligned on the
-- right, with the gutter kept clear on the other side
textLeft, textRight :: Placed -> Double
textLeft placed = case columnAlign (placedColumn placed) of
  AlignLeft -> placedLeft placed
  AlignRight -> placedLeft placed + gutter
textRight placed = case columnAlign (placedColumn placed) of
  AlignLeft -> placedRight placed - gutter
  AlignRight -> placedRight placed

-- | A line of a cell in its column, on the side the column is aligned on
cellLine :: Placed -> Double -> Font -> Double -> Colour -> Text -> Mark
cellLine placed baseline font size colour text = case columnAlign (placedColumn placed) of
  AlignLeft -> textAt (textLeft placed) baseline font size colour text
  AlignRight -> textEndingAt (textRight placed) baseline font size colour text

-- | The room between the characters of the title of a column
titleSpacing :: Double
titleSpacing = 0.5

-- | The room from one line of the title of a column to the next
titleLeading :: Double
titleLeading = 8.5

-- | The title of each column, in capitals, on as many lines as it needs
-- to stay in its column. A title wider than its column would otherwise
-- run into the title beside it: "Balance (BTCTEST4)" is wider than a
-- column of amounts.
columnTitleLines :: [Placed] -> [[Text]]
columnTitleLines columns =
  [ wrapSpacedText Bold columnTitleSize titleSpacing (textRight placed - textLeft placed) (Text.toUpper (columnTitle (placedColumn placed)))
  | placed <- columns
  ]

-- | How high the titles of the columns are, with the rule below them:
-- 18 points for titles of one line, and a line more for each line the
-- longest title needs
columnTitlesHeight :: [Placed] -> Double
columnTitlesHeight columns = 18 + titleLeading * fromIntegral (titleLineCount - 1)
  where
    titleLineCount = maximum (1 : (length <$> columnTitleLines columns))

-- | The titles of the columns, in small grey capitals, with a rule below
-- them. They come at the top of a table, and again on each page the
-- table goes on to. A title of several lines ends on the line of the
-- others, just above the rule, so that the last lines stand in one row.
placeColumnTitles :: [Placed] -> Layout -> Layout
placeColumnTitles columns layout = moveDown height (draw (titles <> [rule]) layout)
  where
    top = layoutY layout
    height = columnTitlesHeight columns
    -- The baseline of the last line of every title
    lastBaseline = top + height - 8
    titles =
      concat
        [ [titleLine placed (lastBaseline - titleLeading * fromIntegral linesBelow) text | (linesBelow, text) <- zip [length titleLines - 1, length titleLines - 2 ..] titleLines]
        | (placed, titleLines) <- zip columns (columnTitleLines columns)
        ]
    titleLine placed baseline text = case columnAlign (placedColumn placed) of
      AlignLeft -> TextMark (textLeft placed) baseline Bold columnTitleSize grey titleSpacing text
      -- The spacing after the last letter is not part of what shows
      AlignRight -> TextMark (textRight placed - textWidth Bold columnTitleSize titleSpacing text + titleSpacing) baseline Bold columnTitleSize grey titleSpacing text
    rule = RuleMark contentLeft contentRight (top + height - 1) 0.8 navy

-- | The lines of a cell as the layout writes them: those of its text,
-- those of its remark, and whether the remark runs on below the cells
-- to its right
data CellLines = CellLines
  { linesOfText :: ![Text],
    linesOfRemark :: ![Text],
    linesRemarkRunsOn :: !Bool
  }

-- | The font of a row: a total is in bold
rowFont :: Row -> Font
rowFont row = case rowKind row of
  BodyRow -> Regular
  TotalRow -> Bold

-- | The room from one line of the text of a cell to the next, and from
-- one line of its remark to the next
bodyLeading, remarkLeading :: Double
bodyLeading = 11.5
remarkLeading = 9.5

-- | The lines of each cell of a row in the columns given: those of its
-- text, then those of its remark
rowLines :: [Placed] -> Row -> [CellLines]
rowLines columns row =
  [ CellLines (wrapText (rowFont row) bodySize width (cellText cell)) (wrapText Regular remarkSize remarkWidth (cellRemark cell)) (cellRemarkRunsOn cell)
  | (placed, cell) <- zip columns (rowCells row),
    let width = textRight placed - textLeft placed
        -- A remark that runs on has the width up to the right edge of
        -- the table
        remarkWidth = if cellRemarkRunsOn cell then contentRight - textLeft placed else width
  ]

-- | The rows of a table as items. A row comes with the kind of the row
-- after it, or none for the last row: a total has its own rule above
-- it, so the row before it draws none below.
rowItems :: [Placed] -> [Row] -> [Item]
rowItems columns rows = zipWith (rowItem columns) rows (drop 1 (Just . rowKind <$> rows) <> [Nothing])

-- | A row of a table as an item, as high as its highest cell.
--
-- A line of the row is a line of each of its cells at the same height:
-- the first line of every text, with the day, the start of a label and
-- the amounts, then the second, and so on. The lines of the remarks
-- follow, the same way, so a remark stays below the text of its cell. A
-- row higher than a page is cut between two of them, and the rule below
-- the row is below its last part.
rowItem :: [Placed] -> Row -> Maybe RowKind -> Item
rowItem columns row next = Item (textLines <> remarkLines) below 0
  where
    cells = zip columns (rowLines columns row)
    -- A row has a line of text, though its cells be empty
    textCount = maximum (1 : [length (linesOfText cell) | (_, cell) <- cells])
    remarkCount = maximum (0 : [length (linesOfRemark cell) | (_, cell) <- cells])
    -- The lines of a cell, as many as the row has: its own, then none
    upTo count texts = take count ((Just <$> texts) <> repeat Nothing)
    textLines = zipWith textLine [0 :: Int ..] (transpose [upTo textCount (linesOfText cell) | (_, cell) <- cells])
    remarkLines = remarkLine <$> transpose [upTo remarkCount (linesOfRemark cell) | (_, cell) <- cells]
    -- A line of the texts, a group of marks for each cell. The rule above
    -- a total comes after the cells of its first line.
    textLine number texts = ItemLine marks bodyLeading 18
      where
        marks top =
          [[cellLine placed (top + 12) (rowFont row) bodySize ink text | Just text <- [shown]] | ((placed, _), shown) <- zip cells texts]
            <> [[RuleMark contentLeft contentRight top 0.7 ink | number == 0, rowKind row == TotalRow]]
    remarkLine remarks = ItemLine marks remarkLeading 16
      where
        marks top = [[remarkMark placed (linesRemarkRunsOn cell) (top + 10.5) text | Just text <- [shown]] | ((placed, cell), shown) <- zip cells remarks]
    -- A remark that runs on starts at the left edge of its cell. Any
    -- other remark is on the side its column is aligned on.
    remarkMark placed runsOn baseline text
      | runsOn = textAt (textLeft placed) baseline Regular remarkSize grey text
      | otherwise = cellLine placed baseline Regular remarkSize grey text
    below bottom = case rowKind row of
      BodyRow -> [RuleMark contentLeft contentRight bottom 0.4 hairline | next /= Just TotalRow]
      TotalRow -> [RuleMark contentLeft contentRight bottom 0.5 ink, RuleMark contentLeft contentRight (bottom + 1.8) 0.5 ink]

-- | Where the text of a note starts, to the right of its number
noteTextLeft :: Double
noteTextLeft = contentLeft + 16

-- | The room from one line of a note to the next
noteLeading :: Double
noteLeading = 11.5

-- | A note as an item: its number, then its text on as many lines as it
-- needs, and some room below it
noteItem :: Int -> Text -> Item
noteItem number note = Item (zipWith noteLine (True : repeat False) (wrapText Regular noteSize (contentRight - noteTextLeft) note)) (const []) 0
  where
    noteLine first text = ItemLine (pure . marks first text . (+ 9)) noteLeading (noteLeading + 5)
    marks first text baseline =
      [textAt contentLeft baseline Regular noteSize grey (Text.pack (show number) <> ".") | first]
        <> [textAt noteTextLeft baseline Regular noteSize ink text]

-- | Notes as items, numbered from 1 in the order given
noteItems :: [Text] -> [Item]
noteItems = zipWith noteItem [1 ..]

-- | How high notes are together, each with the room below it
notesHeight :: [Text] -> Double
notesHeight = sum . map itemNeed . noteItems

-- | Notes numbered from 1, below the height given, on one page: for a
-- page laid out by hand, which knows that they fit ('notesHeight')
notesMarks :: Double -> [Text] -> [Mark]
notesMarks top notes = concat (zipWith itemMarks (scanl (+) top (itemNeed <$> items)) items)
  where
    items = noteItems notes
