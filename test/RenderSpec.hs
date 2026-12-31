module RenderSpec (spec) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec

import PdfKit.Render
import PdfKit.Types

fs :: Double -> FontSize
fs d = case mkFontSize d of
  Right f -> f
  Left e -> error (show e)

style :: TextStyle
style = TextStyle Helvetica (fs 10) black

textEl :: Text -> Element
textEl t = ElementText style (Point 50 100) t

onePageDoc :: [Element] -> Document
onePageDoc els = Document (Page els :| []) Nothing

-- | Render, failing the test on Left.
renderOk :: Document -> ByteString
renderOk doc = case renderDocument doc of
  Right bs -> bs
  Left e -> error ("render failed: " ++ show e)

-- | Parse the xref table of a PDF per the PDF 1.4 spec: returns the
-- (object number, byte offset) pairs of the entries (offset -1 for the
-- free entry). Strict: malformed entries are errors. Independent of
-- the renderer implementation.
parseXref :: ByteString -> Either String [(Int, Int)]
parseXref bs = do
  -- startxref (near the end of the file) points at the "xref" keyword
  let tailBs = BS.drop (max 0 (BS.length bs - 64)) bs
      (_, afterStart) = B8.breakSubstring "startxref" tailBs
  offset <- case B8.readInteger (B8.dropWhile isSpace (B8.drop 9 afterStart)) of
    Just (n, _) -> Right (fromIntegral n)
    Nothing -> Left "no startxref offset"
  if offset < 0 || offset >= BS.length bs
    then Left "startxref offset out of range"
    else Right ()
  let atXref = BS.drop offset bs
  if B8.isPrefixOf "xref" atXref
    then Right ()
    else Left "startxref does not point at xref"
  -- parse "xref\n<start> <count>\n" then <count> 20-byte entries
  let afterXref = B8.dropWhile (== '\n') (B8.drop 4 atXref)
      (subLine, rest1) = B8.break (== '\n') afterXref
      rest2 = B8.drop 1 rest1
  (start, count) <- case B8.words subLine of
    [a, b] -> case (B8.readInteger a, B8.readInteger b) of
      (Just (s, _), Just (c, _)) -> Right (fromIntegral s, fromIntegral c)
      _ -> Left "bad xref subsection header"
    _ -> Left "bad xref subsection header"
  if start /= (0 :: Int) || count < 1
    then Left "xref subsection must start at object 0 with count >= 1"
    else Right ()
  let entries = take count (chunksOf 20 rest2)
  if length entries < count
    then Left "truncated xref"
    else Right ()
  mapM (uncurry parseEntry) (zip [start ..] entries)
  where
    parseEntry n e
      | B8.length e < 20 = Left ("xref entry " ++ show n ++ " is shorter than 20 bytes")
      | B8.index e 17 == 'f' = Right (n, -1) -- free entry
      | B8.index e 17 /= 'n' = Left ("xref entry " ++ show n ++ " has a bad type char")
      | otherwise = case B8.readInteger (B8.take 10 e) of
          Just (off, _) -> Right (n, fromIntegral off)
          Nothing -> Left ("xref entry " ++ show n ++ " has a bad offset")
    chunksOf k b = [BS.take k (BS.drop (k * i) b) | i <- [0 .. BS.length b `div` k - 1]]

-- | The /Size declared in the trailer.
trailerSize :: ByteString -> Either String Int
trailerSize bs = do
  let (_, afterTrailer) = B8.breakSubstring "trailer" bs
  if BS.null afterTrailer then Left "no trailer" else Right ()
  case B8.readInteger (B8.dropWhile isSpace (B8.drop 6 (snd (B8.breakSubstring "/Size" afterTrailer)))) of
    Just (n, _) -> Right (fromIntegral n)
    Nothing -> Left "no /Size in trailer"

spec :: Spec
spec = describe "PdfKit.Render" $ do
  describe "document structure" $ do
    it "starts with the PDF 1.4 header and ends with %%EOF" $ do
      let bs = renderOk (onePageDoc [textEl "Hello"])
      B8.isPrefixOf "%PDF-1.4" bs `shouldBe` True
      B8.isSuffixOf "%%EOF\n" bs `shouldBe` True
    it "has a catalog, a pages tree and a trailer with /Root" $ do
      let bs = renderOk (onePageDoc [textEl "Hello"])
      B8.isInfixOf "/Type /Catalog" bs `shouldBe` True
      B8.isInfixOf "/Type /Pages" bs `shouldBe` True
      B8.isInfixOf "trailer" bs `shouldBe` True
      B8.isInfixOf "/Root 1 0 R" bs `shouldBe` True
    it "every xref offset points at its object header and /Size matches the entry count" $ do
      let bs = renderOk (onePageDoc [textEl "Hello", textEl "World"])
      case parseXref bs of
        Left err -> expectationFailure err
        Right entries -> do
          length entries `shouldSatisfy` (> 2)
          mapM_ (checkObj bs) entries
          case trailerSize bs of
            Left err -> expectationFailure err
            Right size -> length entries `shouldBe` size
    it "a multi-page document declares /Count and one /Page per page" $ do
      let doc = Document (Page [textEl "one"] :| [Page [textEl "two"], Page [textEl "three"]]) Nothing
          bs = renderOk doc
      B8.isInfixOf "/Count 3" bs `shouldBe` True
      B8.breakSubstring "/Type /Page " bs `shouldSatisfy` (not . BS.null . snd)
      -- 3 page objects: count the "/Type /Page" occurrences (not /Pages)
      countOccurrences "/Type /Page " bs `shouldBe` 3
  describe "content stream operators" $ do
    it "draws text with BT/Tf/Tm/Tj and flips y to the PDF origin" $ do
      -- point (50, 100) top-left origin on A4 (841.89 high) -> PDF y 741.89
      let bs = renderOk (onePageDoc [textEl "Hello"])
      B8.isInfixOf "BT" bs `shouldBe` True
      B8.isInfixOf "/F1 10 Tf" bs `shouldBe` True
      B8.isInfixOf "1 0 0 1 50 741.89 Tm" bs `shouldBe` True
      B8.isInfixOf "(Hello) Tj" bs `shouldBe` True
    it "escapes ( ) and \\ in text strings" $ do
      let bs = renderOk (onePageDoc [textEl "a(b)c\\d"])
      B8.isInfixOf "(a\\(b\\)c\\\\d) Tj" bs `shouldBe` True
    it "declares the used base-14 font with WinAnsiEncoding" $ do
      let bs = renderOk (onePageDoc [textEl "Hello"])
      B8.isInfixOf "/BaseFont /Helvetica" bs `shouldBe` True
      B8.isInfixOf "/Encoding /WinAnsiEncoding" bs `shouldBe` True
    it "only embeds the fonts actually used" $ do
      let bs = renderOk (onePageDoc [textEl "Hello"])
      B8.isInfixOf "/BaseFont /Courier" bs `shouldBe` False
      let doc2 = onePageDoc
            [ ElementText (TextStyle Courier (fs 10) black) (Point 50 100) "mono"
            ]
          bs2 = renderOk doc2
      B8.isInfixOf "/BaseFont /Courier" bs2 `shouldBe` True
      B8.isInfixOf "/BaseFont /Helvetica" bs2 `shouldBe` False
    it "draws a stroked line with flipped y" $ do
      let bs = renderOk (onePageDoc [ElementLine (Stroke black 0.5) (Point 50 100) (Point 200 100)])
      B8.isInfixOf "0.5 w" bs `shouldBe` True
      B8.isInfixOf "50 741.89 m 200 741.89 l S" bs `shouldBe` True
    it "draws a filled rect (y is the bottom edge in PDF space)" $ do
      -- rect at top y=100, height 50 -> PDF bottom edge y = 841.89-100-50 = 691.89
      let bs = renderOk (onePageDoc [ElementRect (RectShape (Rect 50 100 100 50) (Just black) Nothing)])
      B8.isInfixOf "50 691.89 100 50 re f" bs `shouldBe` True
    it "draws a stroked rect with S and a fill+stroke rect with B" $ do
      let bs = renderOk (onePageDoc
            [ ElementRect (RectShape (Rect 50 100 100 50) Nothing (Just (Stroke black 1)))
            , ElementRect (RectShape (Rect 50 200 100 50) (Just white) (Just (Stroke black 1)))
            ])
      B8.isInfixOf "50 691.89 100 50 re S" bs `shouldBe` True
      B8.isInfixOf "50 591.89 100 50 re B" bs `shouldBe` True
    it "draws a path with m/l/c/h and the fill operator" $ do
      let path = PathShape
            [ MoveTo (Point 50 100)
            , LineTo (Point 100 100)
            , CurveTo (Point 120 100) (Point 140 120) (Point 160 100)
            , ClosePath
            ]
            (Just black) Nothing False
          bs = renderOk (onePageDoc [ElementPath path])
      B8.isInfixOf "50 741.89 m" bs `shouldBe` True
      B8.isInfixOf "100 741.89 l" bs `shouldBe` True
      B8.isInfixOf "120 741.89 140 721.89 160 741.89 c" bs `shouldBe` True
      B8.isInfixOf "h f" bs `shouldBe` True
    it "uses f* for the even-odd fill rule" $ do
      let path = PathShape [MoveTo (Point 50 100), ClosePath] (Just black) Nothing True
          bs = renderOk (onePageDoc [ElementPath path])
      B8.isInfixOf "f*" bs `shouldBe` True
  describe "validation at the boundary" $ do
    it "rejects text with characters WinAnsi cannot represent" $ do
      renderDocument (onePageDoc [textEl "arrow →"]) `shouldSatisfy` isLeft
    it "rejects a document title with unrepresentable characters" $ do
      renderDocument (Document (Page [] :| []) (Just "→")) `shouldSatisfy` isLeft
  describe "document title" $ do
    it "writes an Info dictionary with /Title when a title is set" $ do
      let bs = renderOk (Document (Page [textEl "x"] :| []) (Just "Fattura 1"))
      B8.isInfixOf "/Title (Fattura 1)" bs `shouldBe` True
      B8.isInfixOf "/Info " bs `shouldBe` True
    it "omits the Info dictionary when there is no title" $ do
      let bs = renderOk (onePageDoc [textEl "x"])
      B8.isInfixOf "/Info " bs `shouldBe` False
  where
    isLeft (Left _) = True
    isLeft _ = False
    checkObj bs (n, off)
      | off < 0 = pure () -- free entry
      | otherwise =
          let at = BS.drop off bs
              expected = B8.pack (show n ++ " 0 obj")
          in if B8.isPrefixOf expected at
               then pure ()
               else expectationFailure ("object " ++ show n ++ " offset " ++ show off ++ " does not point at its header")
    countOccurrences :: ByteString -> ByteString -> Int
    countOccurrences needle bs = go 0 bs
      where
        go acc rest
          | BS.null rest = acc
          | otherwise = case B8.breakSubstring needle rest of
              (_, restAfter)
                | BS.null restAfter -> acc
                | otherwise -> go (acc + 1) (B8.drop (B8.length needle) restAfter)
