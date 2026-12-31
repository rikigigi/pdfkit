-- | Layout helpers ported from a Go reference implementation:
-- wrapped text, text boxes, side-by-side sections and a lines table
-- with a totals row. The LAYOUT is ported, not the gopdf dependency:
-- wrapping uses the real base-14 font metrics of "PdfKit.Font" instead
-- of gopdf's character-count estimates.
--
-- Conventions: y coordinates are baselines
-- in page coordinates (top-left origin, y down); helpers return the
-- elements they produced plus the y just below the last line, so
-- callers stack sections by threading y.
module PdfKit.Layout
  ( wrapText
  , wrappedText
  , textBox
  , textBoxHeight
  , sideBySide
  , Table
  , mkTable
  , TableStyle (..)
  , renderTable
  ) where

import Control.Monad (foldM)
import Data.Text (Text)
import qualified Data.Text as T

import PdfKit.Font (textWidth)
import PdfKit.Types

-- | The padding inside a text box (points), as in the Go drawTextBox.
boxPadding :: Double
boxPadding = 5

-- | Word-wrap a single paragraph (no newlines) to a maximum width in
-- points, using the real font metrics. Words longer than the maximum
-- width get a line of their own (no mid-word breaking, like the Go
-- reference).
wrapText :: Font -> FontSize -> Double -> Text -> Either PdfError [Text]
wrapText font size maxWidth t = do
  spaceW <- textWidth font size " "
  let step (acc, cur, curW) w = do
        wW <- textWidth font size w
        let newW = if T.null cur then wW else curW + spaceW + wW
        if T.null cur || newW <= maxWidth
          then Right (acc, if T.null cur then w else cur <> " " <> w, newW)
          else Right (cur : acc, w, wW)
  (acc, cur, _) <- foldM step ([], "", 0) (T.words t)
  Right (reverse (if T.null cur then acc else cur : acc))

-- | Wrap all paragraphs of a text (split on newlines). Returns the
-- lines paired with their line index (paragraph gaps count as one
-- extra line, as in the Go writeWrappedText) and the total number of
-- line units occupied.
layoutParagraphs :: Font -> FontSize -> Double -> Text -> Either PdfError ([(Text, Int)], Int)
layoutParagraphs font size maxWidth t = go (T.splitOn "\n" t) 0 [] 0
  where
    go [] _ acc units = Right (reverse acc, units)
    go (p : ps) idx acc units = do
      ls <- wrapText font size maxWidth p
      let indexed = [(l, idx + i) | (i, l) <- zip [0 ..] ls]
          idx' = idx + length ls
          units' = units + length ls
          -- one extra line of gap between paragraphs (not after the last)
          (idx'', units'') = if null ps then (idx', units') else (idx' + 1, units' + 1)
      go ps idx'' (reverse indexed ++ acc) units''

-- | Draw wrapped text (port of the Go writeWrappedText): the first
-- line's baseline is at the given point, each following line one
-- lineHeight below; paragraphs are separated by an extra line of gap.
-- Returns the elements and the y just below the last line.
wrappedText :: TextStyle -> Double -> Point -> Double -> Text -> Either PdfError ([Element], Double)
wrappedText style lineHeight (Point x y0) maxWidth t = do
  (lines', units) <- layoutParagraphs (styleFont style) (styleSize style) maxWidth t
  let els =
        [ ElementText style (Point x (y0 + lineHeight * fromIntegral i)) l
        | (l, i) <- lines'
        ]
  Right (els, y0 + lineHeight * fromIntegral units)

-- | Draw a stroked box with the text wrapped inside it (port of the Go
-- drawTextBox): 5pt padding, first baseline one lineHeight below the
-- top padding. Returns the elements and the bottom-right corner of the
-- box. The box height is fixed by the caller; use 'textBoxHeight' to
-- size it.
textBox :: TextStyle -> Double -> Rect -> Text -> Either PdfError ([Element], Point)
textBox style lineHeight rect@(Rect x y w h) t = do
  (els, _) <-
    wrappedText
      style
      lineHeight
      (Point (x + boxPadding) (y + boxPadding + lineHeight))
      (w - 2 * boxPadding)
      t
  let border = ElementRect (RectShape rect Nothing (Just (Stroke black 0.5)))
  Right (border : els, Point (x + w) (y + h))

-- | The box height needed for a text at the given inner width:
-- the wrapped lines plus 5pt padding top and bottom.
textBoxHeight :: TextStyle -> Double -> Double -> Text -> Either PdfError Double
textBoxHeight style lineHeight innerWidth t = do
  (_, units) <- layoutParagraphs (styleFont style) (styleSize style) innerWidth t
  Right (fromIntegral units * lineHeight + 2 * boxPadding)

-- | Two text boxes side by side (the Go "DATI FORNITORE" / "DATI
-- CLIENTE" pattern). Returns the elements and the maximum of the two
-- bottom y coordinates; the caller adds the spacing it wants.
sideBySide :: TextStyle -> Double -> Rect -> Text -> Rect -> Text -> Either PdfError ([Element], Double)
sideBySide style lineHeight rectA textA rectB textB = do
  (elsA, cornerA) <- textBox style lineHeight rectA textA
  (elsB, cornerB) <- textBox style lineHeight rectB textB
  Right (elsA ++ elsB, max (pointY cornerA) (pointY cornerB))

-- | A lines table: relative column widths (summing to 1), a header
-- row, data rows and an optional totals row. Construct with 'mkTable'
-- (validated at the boundary).
data Table = Table
  { tableColumns :: [Double]
  , tableHeader :: [Text]
  , tableRows :: [[Text]]
  , tableTotals :: Maybe [Text]
  }
  deriving (Eq, Show)

-- | Smart constructor: validates that the column widths are positive
-- and sum to 1, and that every row has exactly one cell per column.
mkTable :: [Double] -> [Text] -> [[Text]] -> Maybe [Text] -> Either PdfError Table
mkTable cols header rows totals = do
  if null cols
    then Left (LayoutError "a table needs at least one column")
    else Right ()
  if any (<= 0) cols
    then Left (LayoutError "table column widths must be positive")
    else Right ()
  if abs (sum cols - 1) > 1e-6
    then Left (LayoutError ("table column widths must sum to 1, got " <> T.pack (show (sum cols))))
    else Right ()
  let n = length cols
      checkCells what cells =
        if length cells /= n
          then Left (LayoutError (what <> " has " <> T.pack (show (length cells)) <> " cells, expected " <> T.pack (show n)))
          else Right ()
  checkCells "the header row" header
  mapM_ (checkCells "a data row") rows
  mapM_ (checkCells "the totals row") totals
  Right (Table cols header rows totals)

-- | The styling of a rendered table: cell style, head style (header
-- row and totals row), line height and the width of the horizontal
-- rules.
data TableStyle = TableStyle
  { tableCellStyle :: TextStyle
  , tableHeadStyle :: TextStyle
  , tableLineHeight :: Double
  , tableRuleWidth :: Double
  }
  deriving (Eq, Show)

-- | One table row (port of the Go drawTableRow): cells laid out left
-- to right, each wrapped to its column width. Returns the elements and
-- the maximum final y of the cells.
tableRow :: TextStyle -> Double -> Point -> Double -> [Double] -> [Text] -> Either PdfError ([Element], Double)
tableRow style lineHeight (Point x y) tableWidth cols cells = go (zip cols cells) x [] y
  where
    go [] _ acc maxY = Right (concat (reverse acc), maxY)
    go ((cw, cell) : rest) cx acc maxY = do
      (els, y') <- wrappedText style lineHeight (Point cx y) (tableWidth * cw) cell
      go rest (cx + tableWidth * cw) (els : acc) (max maxY y')

-- | Render a lines table (port of the Go invoice lines table): header
-- row, a horizontal rule under the header, the data rows, and — when
-- present — a rule plus the totals row. Returns the elements and the
-- y just below the table.
renderTable :: TableStyle -> Point -> Double -> Table -> Either PdfError ([Element], Double)
renderTable ts (Point x y0) tableWidth tbl = do
  (headerEls, y1) <-
    tableRow (tableHeadStyle ts) lh (Point x y0) tableWidth (tableColumns tbl) (tableHeader tbl)
  let rule y = ElementLine (Stroke black (tableRuleWidth ts)) (Point x y) (Point (x + tableWidth) y)
      y2 = y1 + lh
  (rowEls, y3) <- foldM (rowStep (tableCellStyle ts)) ([], y2) (tableRows tbl)
  case tableTotals tbl of
    Nothing -> Right (headerEls ++ [rule y1] ++ rowEls, y3)
    Just totals -> do
      (totEls, y4) <-
        tableRow (tableHeadStyle ts) lh (Point x y3) tableWidth (tableColumns tbl) totals
      Right (headerEls ++ [rule y1] ++ rowEls ++ [rule y3] ++ totEls, y4)
  where
    lh = tableLineHeight ts
    rowStep cellStyle (acc, y) row = do
      (els, y') <- tableRow cellStyle lh (Point x y) tableWidth (tableColumns tbl) row
      Right (acc ++ els, y')
