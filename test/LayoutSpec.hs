module LayoutSpec (spec) where



import Test.Hspec

import PdfKit.Layout
import PdfKit.Types

fs :: Double -> FontSize
fs d = case mkFontSize d of
  Right f -> f
  Left e -> error (show e)

courier10 :: TextStyle
courier10 = TextStyle Courier (fs 10) black

bold10 :: TextStyle
bold10 = TextStyle HelveticaBold (fs 10) black

-- | Render layout output, failing the test on Left.
ok :: Either PdfError a -> a
ok (Right a) = a
ok (Left e) = error (show e)

spec :: Spec
spec = describe "PdfKit.Layout" $ do
  describe "wrapText" $ do
    it "wraps on word boundaries using real font metrics (Courier 10pt = 6pt/char)" $ do
      -- "aa bb cc" = 8 chars + 2 spaces = 10 chars = 60pt; adding "dd" would be 66pt > 60
      wrapText Courier (fs 10) 60 "aa bb cc dd ee ff"
        `shouldBe` Right ["aa bb cc", "dd ee ff"]
    it "puts an over-long word on its own line" $ do
      wrapText Courier (fs 10) 20 "aa bbbbbb cc"
        `shouldBe` Right ["aa", "bbbbbb", "cc"]
    it "returns no lines for empty text" $ do
      wrapText Courier (fs 10) 60 "" `shouldBe` Right []
    it "fails on unrepresentable characters" $ do
      wrapText Courier (fs 10) 60 "a → b" `shouldSatisfy` isLeft
  describe "wrappedText" $ do
    it "draws each line at advancing baselines and returns the y below the last line" $ do
      let (els, y) = ok (wrappedText courier10 12 (Point 50 100) 60 "aa bb cc dd ee ff")
      y `shouldBe` 124 -- 100 + 2 lines * 12
      els `shouldBe`
        [ ElementText courier10 (Point 50 100) "aa bb cc"
        , ElementText courier10 (Point 50 112) "dd ee ff"
        ]
    it "separates paragraphs (newlines) with an extra line of gap" $ do
      let (els, y) = ok (wrappedText courier10 12 (Point 50 100) 60 "aa\nbb")
      y `shouldBe` 136 -- 100 + 3 * 12 (line + gap + line)
      els `shouldBe`
        [ ElementText courier10 (Point 50 100) "aa"
        , ElementText courier10 (Point 50 124) "bb"
        ]
  describe "textBox" $ do
    it "draws a stroked border and the wrapped text inside, returning the bottom-right corner" $ do
      let (els, corner) = ok (textBox courier10 12 (Rect 50 100 220 60) "hello")
      corner `shouldBe` Point 270 160
      case els of
        (ElementRect (RectShape r Nothing (Just (Stroke c 0.5))) : rest) -> do
          r `shouldBe` Rect 50 100 220 60
          c `shouldBe` black
          rest `shouldBe` [ElementText courier10 (Point 55 117) "hello"] -- padding 5 + lineHeight
        other -> expectationFailure ("unexpected elements: " ++ show other)
  describe "textBoxHeight" $ do
    it "computes the box height needed for the wrapped text (plus 5pt padding top and bottom)" $ do
      textBoxHeight courier10 12 60 "aa bb cc dd ee ff" `shouldBe` Right 34 -- 2*12 + 10
  describe "sideBySide" $ do
    it "draws two boxes and returns the maximum of their bottom y (the Go side-by-side pattern)" $ do
      let (els, y) = ok (sideBySide courier10 12 (Rect 50 100 220 60) "a" (Rect 300 100 220 100) "b")
      y `shouldBe` 200 -- max(100+60, 100+100)
      length els `shouldBe` 4 -- 2 borders + 2 texts
  describe "mkTable" $ do
    it "accepts a consistent table" $ do
      mkTable [0.5, 0.5] ["a", "b"] [["1", "2"]] (Just ["", "t"]) `shouldSatisfy` isRight
    it "rejects column widths that do not sum to 1" $ do
      mkTable [0.5, 0.6] ["a", "b"] [] Nothing `shouldSatisfy` isLeft
    it "rejects empty column lists" $ do
      mkTable [] [] [] Nothing `shouldSatisfy` isLeft
    it "rejects non-positive column widths" $ do
      mkTable [0, 1] ["a", "b"] [] Nothing `shouldSatisfy` isLeft
    it "rejects rows with the wrong cell count" $ do
      mkTable [0.5, 0.5] ["a", "b"] [["1"]] Nothing `shouldSatisfy` isLeft
      mkTable [0.5, 0.5] ["a"] [] Nothing `shouldSatisfy` isLeft
      mkTable [0.5, 0.5] ["a", "b"] [] (Just ["t"]) `shouldSatisfy` isLeft
  describe "renderTable" $ do
    it "lays out header, rule, rows and a totals row with a rule above it" $ do
      let tbl = ok (mkTable [0.5, 0.5] ["N", "Descrizione"] [["1", "alpha"], ["2", "beta"]] (Just ["", "Totale"]))
          ts = TableStyle courier10 bold10 12 0.3
          (els, y) = ok (renderTable ts (Point 50 100) 500 tbl)
      y `shouldBe` 160 -- header(12) + gap(12) + 2 rows(24) + totals(12) from y=100
      -- 2 header texts + 1 rule + 4 row texts + 1 rule + 1 totals text
      -- (the empty first totals cell produces no text element)
      length els `shouldBe` 9
      -- the header uses the head style, the cells the cell style
      els `shouldContain` [ElementText bold10 (Point 50 100) "N"]
      els `shouldContain` [ElementText bold10 (Point 300 100) "Descrizione"]
      els `shouldContain` [ElementText courier10 (Point 50 124) "1"]
      els `shouldContain` [ElementText courier10 (Point 300 124) "alpha"]
      els `shouldContain` [ElementText bold10 (Point 300 148) "Totale"]
      -- the rules span the full table width
      els `shouldContain` [ElementLine (Stroke black 0.3) (Point 50 112) (Point 550 112)]
      els `shouldContain` [ElementLine (Stroke black 0.3) (Point 50 148) (Point 550 148)]
    it "omits the totals rule when there is no totals row" $ do
      let tbl = ok (mkTable [1] ["h"] [["a"]] Nothing)
          ts = TableStyle courier10 bold10 12 0.3
          (els, y) = ok (renderTable ts (Point 50 100) 500 tbl)
      y `shouldBe` 136 -- header(12) + gap(12) + row(12)
      length (filter isRule els) `shouldBe` 1
  where
    isLeft (Left _) = True
    isLeft _ = False
    isRight (Right _) = True
    isRight _ = False
    isRule (ElementLine _ _ _) = True
    isRule _ = False
