{-# LANGUAGE OverloadedStrings #-}

-- | The parts that fit a line to the screen: where a line of pieces, a
-- list or a line of words breaks on a screen of a given width, and that
-- it does not break in a file. The views built from these parts are in
-- the spec of the pretty printer.
module Haskoin.Wallet.Cli.LayoutSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Layout
import Haskoin.Wallet.TestUtils
import Prettyprinter (indent, pretty)
import Test.Hspec

spec :: Spec
spec = do
  describe "Pieces side by side" $ do
    it "are two spaces apart on a screen wide enough for them" $
      linesOnScreen 40 (columns ["alpha", "beta", "gamma"]) `shouldBe` ["alpha  beta  gamma"]

    -- "alpha  beta" takes 11 columns, and "  gamma" would make 18
    it "start the next line, two columns in, with the piece that does not fit" $
      linesOnScreen 14 (columns ["alpha", "beta", "gamma"]) `shouldBe` ["alpha  beta", "  gamma"]

    -- 94 columns, wider than the 80 a sentence gets in a file
    it "stay on one line in a file, however wide the line is" $
      linesInFile (columns ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "cccccccccccccccccccccccccccccc"])
        `shouldBe` ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa  bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb  cccccccccccccccccccccccccccccc"]

    it "are one space apart as words that name one thing, and break the same way" $
      (linesOnScreen 40 (spaced ["to", "alpha", "beta"]), linesOnScreen 9 (spaced ["to", "alpha", "beta"]))
        `shouldBe` (["to alpha beta"], ["to alpha", "  beta"])

    it "run past the edge of the screen when one piece is wider than the screen" $
      linesOnScreen 10 (columns ["id", "0123456789abcdef", "end"]) `shouldBe` ["id", "  0123456789abcdef", "  end"]

  describe "Pieces in columns" $ do
    -- "btc" on the left of 6 columns, "1.5" on the right of 8
    it "are padded to their columns on a screen wide enough" $
      linesOnScreen 40 (cellsLine [leftCell 6 "btc" "btc", rightCell 8 "1.5" "1.5", plainCell "end"])
        `shouldBe` ["btc          1.5  end"]

    it "lose their padding where the line breaks: no spaces end a line or start the next piece" $
      linesOnScreen 12 (cellsLine [leftCell 6 "btc" "btc", rightCell 8 "1.5" "1.5", plainCell "end"])
        `shouldBe` ["btc", "  1.5  end"]

  describe "The items of a list" $ do
    it "keep their comma at the end of a line, and go on under the first item" $
      linesOnScreen 20 ("list: " <> commaList ["first item", "second item", "third"])
        `shouldBe` ["list: first item,", "      second item,", "      third"]

    -- Under the first item, "spendable 0.5 btc," would end at column 24
    it "go on two columns in from the start of the line when the widest has no room under the first" $
      linesOnScreen 20 ("name: " <> commaList ["total 0.5 btc", "spendable 0.5 btc"])
        `shouldBe` ["name: total 0.5 btc,", "  spendable 0.5 btc"]

    it "are on one line in a file" $
      linesInFile ("list: " <> commaList ["first item", "second item", "third"])
        `shouldBe` ["list: first item, second item, third"]

  describe "A text from outside, such as a label" $ do
    -- "name  " and the 17 columns of the label make 23
    it "is whole where it fits on its line" $
      linesOnScreen 40 (columns ["name", outsideText rent (pretty rent)]) `shouldBe` ["name  \"Rent of October\""]

    -- 23 columns on the line of the name, 2 + 17 = 19 on a line of its own
    it "moves whole to the next line when it does not fit after what comes before it" $
      linesOnScreen 20 (columns ["name", outsideText rent (pretty rent)]) `shouldBe` ["name", "  \"Rent of October\""]

    -- 30 columns. The next line leaves it 20 - 2 = 18: "Deposit for the
    -- takes 16, and " flat" would make 21
    it "breaks at its spaces when it is wider than a line of its own, each next line under its start" $
      linesOnScreen 20 (columns ["name", outsideText deposit (pretty deposit)])
        `shouldBe` ["name", "  \"Deposit for the", "  flat in Lyon\""]

    -- 26 columns, 18 of them on the line that starts at column 2
    it "breaks a word wider than a line at the edge of the screen" $
      linesOnScreen 20 (columns ["id", outsideText letters (pretty letters)])
        `shouldBe` ["id", "  \"abcdefghijklmnopq", "  rstuvwx\""]

    -- 20 columns at the left edge, then 18 two columns in
    it "goes on two columns in when it starts at the left edge" $
      linesOnScreen 20 (outsideText letters (pretty letters)) `shouldBe` ["\"abcdefghijklmnopqrs", "  tuvwx\""]

    -- 8 characters of two columns and two quotes: 18 columns, which do
    -- not fit after "id  " on 20 columns (4 + 18 = 22), but do two
    -- columns in (2 + 18 = 20). Ten characters would fit after "id  ".
    it "counts a character of the East Asian scripts as two columns" $
      linesOnScreen 20 (columns ["id", outsideText wide (pretty wide)]) `shouldBe` ["id", "  \"一二三四五六七八\""]

    -- The quote, eight letters and an e with its accent fill 10 columns
    -- in 11 characters, and x" goes on two columns in
    it "keeps a combining accent on the line of its letter" $
      linesOnScreen 10 (outsideText accented (pretty accented)) `shouldBe` ["\"abcdefghe\x301", "  x\""]

    -- A terminal draws each square of two columns, and the joiners
    -- between them take none: 1 + 10 x 2 + 1 = 22 columns, which do not
    -- fit on 20. The quote and nine squares with their joiners fill 19
    -- columns, and the tenth square would end at column 21.
    it "counts each character joined to the next by U+200D at the width a terminal draws it alone" $
      linesOnScreen 20 (outsideText joined (pretty joined))
        `shouldBe` [ "\"\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D\x2B1B\x200D",
                     "  \x2B1B\""
                   ]

    -- 2 + 2 + 90 = 94 columns
    it "is whole in a file, however wide the line is" $
      linesInFile (columns ["id", outsideText long (pretty long)]) `shouldBe` ["id  " <> Text.unpack long]

  describe "A line of words" $ do
    it "goes on under its first word on a screen too narrow for it" $
      linesOnScreen 12 ("=> " <> flow (wordsOf "one two three four")) `shouldBe` ["=> one two", "   three", "   four"]

    -- 111 columns
    it "is one line in a file, however long" $
      linesInFile (prose "The database holds one wallet and two portfolios, and the copy of it in the backups replaces all of it at once.")
        `shouldBe` ["The database holds one wallet and two portfolios, and the copy of it in the backups replaces all of it at once."]

    it "keeps a mark against the last word, so that no line starts with it" $
      linesOnScreen 8 (flow (endingWith ":" (wordsOf "one two three"))) `shouldBe` ["one two", "three:"]

  describe "A sentence" $ do
    let said = sentence (wordsOf "The database holds one wallet and two portfolios, and the copy of it in the backups replaces all of it at once.")
        atEighty =
          [ "The database holds one wallet and two portfolios, and the copy of it in the",
            "backups replaces all of it at once."
          ]

    it "wraps at 80 columns in a file" $
      linesInFile said `shouldBe` atEighty

    it "wraps at 80 columns on a wider screen too" $
      linesOnScreen 120 said `shouldBe` atEighty

    it "wraps at the width of a narrower screen" $
      linesOnScreen 40 said
        `shouldBe` [ "The database holds one wallet and two",
                     "portfolios, and the copy of it in the",
                     "backups replaces all of it at once."
                   ]

    -- With 4 columns of indent, a line holds 76 columns of words
    it "counts its indent in the 80 columns of a wider screen" $
      linesOnScreen 120 (indent 4 said)
        `shouldBe` [ "    The database holds one wallet and two portfolios, and the copy of it in the",
                     "    backups replaces all of it at once."
                   ]

{- Labels, as hw quotes them -}

rent :: Text
rent = "\"Rent of October\""

deposit :: Text
deposit = "\"Deposit for the flat in Lyon\""

letters :: Text
letters = "\"abcdefghijklmnopqrstuvwx\""

-- | Eight characters of two columns each, between quotes
wide :: Text
wide = "\"一二三四五六七八\""

-- | An e with a combining acute accent, U+0301, which takes no column
accented :: Text
accented = "\"abcdefghe\x301x\""

-- | 88 letters between quotes: 90 columns
long :: Text
long = "\"" <> Text.replicate 88 "a" <> "\""

-- | Ten black squares (U+2B1B), each of two columns, joined by the
-- zero-width joiner U+200D, between quotes. A sequence of emoji is joined
-- this way.
joined :: Text
joined = "\"" <> Text.intercalate "\x200D" (replicate 10 "\x2B1B") <> "\""
