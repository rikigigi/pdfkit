-- | The PDF 1.4 writer: renders a typed 'Document' to PDF bytes.
-- Hand-rolled and minimal: catalog/pages tree, base-14
-- font objects with WinAnsiEncoding, per-page content streams, image
-- XObjects, xref table and trailer. No compression of content streams,
-- no TTF embedding, no encryption.
module PdfKit.Render
  ( renderDocument
  ) where

import qualified Codec.Compression.Zlib as Zlib
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.List (mapAccumL, nub, sortOn)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (mapMaybe)
import qualified Data.Text as T
import Text.Printf (printf)

import PdfKit.Font (baseFontName, encodeWinAnsi)
import PdfKit.Types

-- | Render a document to PDF 1.4 bytes. The only failures are the
-- boundary validations (unrepresentable characters in text or title,
-- invalid image data).
renderDocument :: Document -> Either PdfError ByteString
renderDocument (Document pages title) = do
  titleBytes <- mapM encodeWinAnsi title
  let allPages = NE.toList pages
      -- fonts actually used, in canonical order
      usedFonts = nub [styleFont st | Page els <- allPages, ElementText st _ _ <- els]
      fontsUsed = filter (`elem` usedFonts) [Helvetica, HelveticaBold, Courier]
      imagesUsed = nub [d | Page els <- allPages, ElementImage (ImagePlacement _ d) <- els]
      fontObjs = zip fontsUsed [3 ..]
      fontRes = zip fontsUsed (map (("F" <>) . B8.pack . show) ([1 ..] :: [Int]))
      pageBase = 3 + length fontsUsed
      pageObjNum i = pageBase + 2 * i
      contentObjNum i = pageBase + 2 * i + 1
      imageBase = pageBase + 2 * length allPages
      imageObjs = zip imagesUsed [imageBase ..]
      imageRes = zip imagesUsed (map (("Im" <>) . B8.pack . show) ([1 ..] :: [Int]))
      infoObjNum = imageBase + length imagesUsed
      hasInfo = maybe False (const True) titleBytes
      -- the highest object number in the file (the Info object when
      -- present, otherwise the last image/content object)
      totalObjs = if hasInfo then infoObjNum else infoObjNum - 1
  contents <- mapM (renderPage fontRes imageRes) allPages
  imageBodies <- mapM imageObjectBody imagesUsed
  let kids = B8.unwords [B8.pack (show (pageObjNum i)) <> " 0 R" | i <- [0 .. length allPages - 1]]
      pageObjects = concat
        [ [ (pageObjNum i, pageObjectBody fontObjs imageObjs fontRes imageRes page (contentObjNum i))
          , (contentObjNum i, streamObject content)
          ]
        | (i, page, content) <- zip3 [0 ..] allPages contents
        ]
      objects =
        [ (1, "<< /Type /Catalog /Pages 2 0 R >>")
        , (2, "<< /Type /Pages /Kids [" <> kids <> "] /Count " <> B8.pack (show (length allPages)) <> " >>")
        ]
          ++ [(n, fontObjectBody f) | (f, n) <- fontObjs]
          ++ pageObjects
          ++ zip [imageBase ..] imageBodies
          ++ [(infoObjNum, infoObjectBody titleBytes) | hasInfo]
  pure (assemble totalObjs infoObjNum hasInfo objects)

-- | The content stream of one page.
renderPage :: [(Font, ByteString)] -> [(ImageData, ByteString)] -> Page -> Either PdfError ByteString
renderPage fontRes imageRes (Page els) =
  BS.concat <$> mapM (renderElement fontRes imageRes) els

-- | Look up a resource name in a table built from the same document:
-- a miss is an internal invariant violation, reported as a typed error.
lookupRes :: (Eq a, Show a) => String -> [(a, ByteString)] -> a -> Either PdfError ByteString
lookupRes what table key =
  maybe
    (Left (LayoutError ("internal: " <> T.pack what <> " not registered: " <> T.pack (show key))))
    Right
    (lookup key table)

renderElement :: [(Font, ByteString)] -> [(ImageData, ByteString)] -> Element -> Either PdfError ByteString
renderElement fontRes imageRes el = case el of
  ElementText st (Point x y) t -> do
    bytes <- encodeWinAnsi t
    fRes <- lookupRes "font" fontRes (styleFont st)
    pure $
      "BT /" <> fRes <> " " <> fmtDouble (unFontSize (styleSize st)) <> " Tf "
        <> fmtColor (styleColor st) <> " rg 1 0 0 1 "
        <> fmtPoint x y <> " Tm (" <> escapePdfString bytes <> ") Tj ET\n"
  ElementLine (Stroke c w) (Point x1 y1) (Point x2 y2) ->
    pure $
      fmtDouble w <> " w " <> fmtColor c <> " RG "
        <> fmtPoint x1 y1 <> " m " <> fmtPoint x2 y2 <> " l S\n"
  ElementRect (RectShape (Rect x y w h) fill stroke) ->
    pure $
      paintOps fill stroke <> fmtDouble x <> " " <> fmtDouble (flipY y - h) <> " "
        <> fmtDouble w <> " " <> fmtDouble h <> " re" <> paintOp fill stroke False <> "\n"
  ElementPath (PathShape cmds fill stroke evenOdd) ->
    pure $
      paintOps fill stroke <> BS.intercalate " " (map renderCmd cmds) <> paintOp fill stroke evenOdd <> "\n"
  ElementImage (ImagePlacement (Rect x y w h) dat) -> do
    iRes <- lookupRes "image" imageRes dat
    pure $
      "q " <> fmtDouble w <> " 0 0 " <> fmtDouble h <> " "
        <> fmtDouble x <> " " <> fmtDouble (flipY y - h) <> " cm /" <> iRes <> " Do Q\n"
  where
    renderCmd c = case c of
      MoveTo (Point x y) -> fmtPoint x y <> " m"
      LineTo (Point x y) -> fmtPoint x y <> " l"
      CurveTo (Point x1 y1) (Point x2 y2) (Point x3 y3) ->
        fmtPoint x1 y1 <> " " <> fmtPoint x2 y2 <> " " <> fmtPoint x3 y3 <> " c"
      ClosePath -> "h"

-- | Color/width operators preceding a painting operator.
paintOps :: Maybe Color -> Maybe Stroke -> ByteString
paintOps fill stroke = fillOps <> strokeOps
  where
    fillOps = case fill of
      Just c -> fmtColor c <> " rg "
      Nothing -> ""
    strokeOps = case stroke of
      Just (Stroke c w) -> fmtDouble w <> " w " <> fmtColor c <> " RG "
      Nothing -> ""

-- | The painting operator: f/S/B and their even-odd variants. A shape
-- with neither fill nor stroke paints nothing.
paintOp :: Maybe Color -> Maybe Stroke -> Bool -> ByteString
paintOp fill stroke evenOdd = case (fill, stroke) of
  (Just _, Just _) -> if evenOdd then " B*" else " B"
  (Just _, Nothing) -> if evenOdd then " f*" else " f"
  (Nothing, Just _) -> " S"
  (Nothing, Nothing) -> ""

-- | y flip: page coordinates are top-left origin, PDF is bottom-left.
flipY :: Double -> Double
flipY y = a4Height - y

fmtPoint :: Double -> Double -> ByteString
fmtPoint x y = fmtDouble x <> " " <> fmtDouble (flipY y)

-- | Format a number for a PDF content stream: at most 4 decimals,
-- trailing zeros trimmed, never exponent notation.
fmtDouble :: Double -> ByteString
fmtDouble d
  | d == 0 = "0"
  | otherwise = B8.pack (trimZeros (printf "%.4f" d))
  where
    trimZeros s =
      let s' = reverse (dropWhile (== '0') (reverse s))
      in if not (null s') && last s' == '.' then init s' else s'

fmtColor :: Color -> ByteString
fmtColor (Color r g b) =
  fmtDouble (fromIntegral r / 255) <> " "
    <> fmtDouble (fromIntegral g / 255) <> " "
    <> fmtDouble (fromIntegral b / 255)

-- | Escape ( ) and \ inside a PDF literal string.
escapePdfString :: ByteString -> ByteString
escapePdfString = BS.concatMap esc
  where
    esc 0x28 = "\\(" -- (
    esc 0x29 = "\\)" -- )
    esc 0x5C = "\\\\" -- backslash
    esc w = BS.singleton w

fontObjectBody :: Font -> ByteString
fontObjectBody f =
  "<< /Type /Font /Subtype /Type1 /BaseFont /" <> B8.pack (T.unpack (baseFontName f))
    <> " /Encoding /WinAnsiEncoding >>"

pageObjectBody :: [(Font, Int)] -> [(ImageData, Int)] -> [(Font, ByteString)] -> [(ImageData, ByteString)] -> Page -> Int -> ByteString
pageObjectBody fontObjs imageObjs fontRes imageRes (Page els) contentObj =
  "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 " <> fmtDouble a4Width <> " " <> fmtDouble a4Height <> "] "
    <> "/Resources " <> resourcesDict <> " /Contents " <> B8.pack (show contentObj) <> " 0 R >>"
  where
    pageFonts = nub [styleFont st | ElementText st _ _ <- els]
    pageImages = nub [d | ElementImage (ImagePlacement _ d) <- els]
    fontEntries = mapMaybe (entry fontObjs fontRes) pageFonts
    imageEntries = mapMaybe (entry imageObjs imageRes) pageImages
    entry objs res key = do
      n <- lookup key objs
      r <- lookup key res
      pure ("/" <> r <> " " <> B8.pack (show n) <> " 0 R")
    resourcesDict =
      "<< "
        <> (if null fontEntries then "" else "/Font << " <> B8.unwords fontEntries <> " >> ")
        <> (if null imageEntries then "" else "/XObject << " <> B8.unwords imageEntries <> " >> ")
        <> ">>"

-- | A stream object body: dict + stream data. /Length is the exact
-- number of data bytes.
streamObject :: ByteString -> ByteString
streamObject dat =
  "<< /Length " <> B8.pack (show (BS.length dat)) <> " >>\nstream\n"
    <> dat <> "\nendstream"

imageObjectBody :: ImageData -> Either PdfError ByteString
imageObjectBody dat = case dat of
  JpegData bytes info -> do
    cs <- jpegColorSpace (jpegComponents info)
    pure (imageDict (jpegWidth info) (jpegHeight info) cs "DCTDecode" bytes)
  RgbData w h bytes ->
    pure (imageDict w h "/DeviceRGB" "FlateDecode" (BL.toStrict (Zlib.compress (BL.fromStrict bytes))))
  where
    jpegColorSpace n = case n of
      1 -> Right "/DeviceGray"
      3 -> Right "/DeviceRGB"
      _ -> Left (UnsupportedJpegComponents n)
    imageDict w h colorSpace filterName streamData =
      "<< /Type /XObject /Subtype /Image /Width " <> B8.pack (show w)
        <> " /Height " <> B8.pack (show h)
        <> " /ColorSpace " <> colorSpace
        <> " /BitsPerComponent 8 /Filter /" <> filterName
        <> " /Length " <> B8.pack (show (BS.length streamData)) <> " >>\nstream\n"
        <> streamData <> "\nendstream"

infoObjectBody :: Maybe ByteString -> ByteString
infoObjectBody titleBytes =
  "<< /Producer (pdfkit)"
    <> case titleBytes of
      Just t -> " /Title (" <> escapePdfString t <> ")"
      Nothing -> ""
    <> " >>"

-- | Assemble header, objects, xref table and trailer.
assemble :: Int -> Int -> Bool -> [(Int, ByteString)] -> ByteString
assemble totalObjs infoObjNum hasInfo objects =
  header <> BS.concat (map (\(_, _, ob) -> ob) objectBytesList) <> xrefSection <> trailerSection
  where
    header = "%PDF-1.4\n" <> BS.pack [0x25, 0xE2, 0xE3, 0xCF, 0xD3, 0x0A]
    sorted = sortOn fst objects
    (xrefOffset, objectBytesList) = mapAccumL step (BS.length header) sorted
    step offset (n, body) =
      let ob = B8.pack (show n) <> " 0 obj\n" <> body <> "\nendobj\n"
      in (offset + BS.length ob, (n, offset, ob))
    xrefSection =
      "xref\n0 " <> B8.pack (show (totalObjs + 1)) <> "\n"
        <> "0000000000 65535 f \n"
        <> BS.concat [padOffset off <> " 00000 n \n" | (n, off, _) <- objectBytesList, n >= 1]
    trailerSection =
      "trailer\n<< /Size " <> B8.pack (show (totalObjs + 1)) <> " /Root 1 0 R"
        <> (if hasInfo then " /Info " <> B8.pack (show infoObjNum) <> " 0 R" else "")
        <> " >>\nstartxref\n" <> B8.pack (show xrefOffset) <> "\n%%EOF\n"
    padOffset off = B8.pack (printf "%010d" off)
