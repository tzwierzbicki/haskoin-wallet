# PDF reports

The layout of `report` (`Report/Layout.hs`): page breaks, items cut across
pages, the measure of text. The module header says how blocks and items are
placed; the mnemonic sheet has its own note.

## Checking a page break

- A text lower than 767.89 points runs into the foot of the page or off the
  paper, and is still a mark of the page: "every word is on some page" held
  before the fix of S-36. Count only `textsInRoom` and `wordsInRoom`
  (`Report/TestUtils.hs`). `labelWords` gives words no other text holds.
- Lay out many lengths with `reportPages` and look at the lowest text of each
  page: a `pdftotext` sweep missed a bug. To see a page, a temporary spec
  writes a PDF to the scratchpad; `pdftoppm -r 80 -png`, then read the PNG.
- A change of the layout that must leave every report as it is: write sample
  reports with `reportPdf` before and after, and compare the bytes. The file
  is deterministic (no clock, no random id).

## Measuring text

- `textWidth` is a sum of integer glyph advances of the NFC form
  (`TextMeasure`, `Pdf.hs`). Measures add up exactly, so `wrapSpacedText`
  adds them: a word is measured whole, and a long one again character by
  character as it is cut, in NFC form.
- NFC sorts a run of combining marks in a time that grows with the square
  of the run (unicode-transforms): `composed` normalises in pieces of 30
  marks in a row at most, the bound of UAX #15 (Stream-Safe Text Format).
  Time a change of the measure with `e` and 16000 U+0301 in `--holder`.
- Glyph numbers and widths of a test come from a Python script over the
  tables of `fonts/*.ttf`, never from memory.
