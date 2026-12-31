-- | The typed document model of pdfkit: a 'Document' is a
-- non-empty list of A4 'Page's, each a list of 'Element's. Illegal states are
-- unrepresentable (NonEmpty pages, Word8 color components, validated
-- 'FontSize'); validation happens at the boundaries ('mkFontSize',
-- 'PdfKit.Image.mkJpegImage', 'PdfKit.Image.mkPngImage') and the core works on
-- typed values only.
--
-- COORDINATES: all points are in PDF points (1/72 inch) with the origin at
-- the TOP-LEFT corner of the page, x growing right and y growing DOWN.
-- The renderer flips y to the PDF bottom-left origin.
module PdfKit.Types
  ( -- * Pages and documents
    Document (..)
  , Page (..)
  , a4Width
  , a4Height
    -- * Elements
  , Element (..)
  , Point (..)
  , Rect (..)
  , TextStyle (..)
  , Stroke (..)
  , RectShape (..)
  , PathShape (..)
  , PathCommand (..)
  , ImagePlacement (..)
    -- * Fonts and colors
  , Font (..)
  , FontSize (..)
  , mkFontSize
  , Color (..)
  , black
  , white
    -- * Images
  , ImageData (..)
  , JpegInfo (..)
    -- * Errors
  , PdfError (..)
  , renderPdfError
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8)

-- | A4 page width in points (210 mm).
a4Width :: Double
a4Width = 595.28

-- | A4 page height in points (297 mm).
a4Height :: Double
a4Height = 841.89

-- | A point in page coordinates (top-left origin, y down).
data Point = Point
  { pointX :: Double
  , pointY :: Double
  }
  deriving (Eq, Show)

-- | An axis-aligned rectangle in page coordinates (top-left origin, y down).
data Rect = Rect
  { rectX :: Double
  , rectY :: Double
  , rectWidth :: Double
  , rectHeight :: Double
  }
  deriving (Eq, Show)

-- | An RGB color. Word8 components make out-of-range colors
-- unrepresentable.
data Color = Color
  { colorRed :: Word8
  , colorGreen :: Word8
  , colorBlue :: Word8
  }
  deriving (Eq, Show)

black :: Color
black = Color 0 0 0

white :: Color
white = Color 255 255 255

-- | The base-14 PDF fonts supported by pdfkit (no TTF embedding).
data Font
  = Helvetica
  | HelveticaBold
  | Courier
  deriving (Eq, Ord, Show)

-- | A font size in points. Construct with 'mkFontSize' (validated);
-- the constructor is exported for internal modules only.
newtype FontSize = FontSize
  { unFontSize :: Double
  }
  deriving (Eq, Show)

-- | Smart constructor: a font size must be positive.
mkFontSize :: Double -> Either PdfError FontSize
mkFontSize d
  | d > 0 = Right (FontSize d)
  | otherwise = Left (InvalidFontSize d)

-- | Text styling of a 'ElementText'.
data TextStyle = TextStyle
  { styleFont :: Font
  , styleSize :: FontSize
  , styleColor :: Color
  }
  deriving (Eq, Show)

-- | Stroke styling of lines, rects and paths.
data Stroke = Stroke
  { strokeColor :: Color
  , strokeWidth :: Double
  }
  deriving (Eq, Show)

-- | A stroked and/or filled rectangle.
data RectShape = RectShape
  { shapeRect :: Rect
  , shapeFill :: Maybe Color
  , shapeStroke :: Maybe Stroke
  }
  deriving (Eq, Show)

-- | A path drawing command (page coordinates).
data PathCommand
  = MoveTo Point
  | LineTo Point
  | CurveTo Point Point Point
  | ClosePath
  deriving (Eq, Show)

-- | A stroked and/or filled path. 'pathEvenOdd' selects the even-odd
-- fill rule (SVG @fill-rule="evenodd"@) instead of nonzero winding.
data PathShape = PathShape
  { pathCommands :: [PathCommand]
  , pathFill :: Maybe Color
  , pathStroke :: Maybe Stroke
  , pathEvenOdd :: Bool
  }
  deriving (Eq, Show)

-- | Parsed JPEG header facts needed for the DCTDecode passthrough.
data JpegInfo = JpegInfo
  { jpegWidth :: Int
  , jpegHeight :: Int
  , jpegComponents :: Int
  }
  deriving (Eq, Show)

-- | Image data of an 'ElementImage'. Construct only through the validated
-- smart constructors 'PdfKit.Image.mkJpegImage' / 'PdfKit.Image.mkPngImage'.
data ImageData
  = -- | Raw JPEG file bytes, passed through with /DCTDecode.
    JpegData ByteString JpegInfo
  | -- | Raw RGB samples (row-major, 3 bytes per pixel, top row first),
    -- compressed with /FlateDecode at render time. Produced from PNG
    -- (and any other JuicyPixels-decodable format) via 'convertRGB8'.
    RgbData Int Int ByteString
  deriving (Eq, Show)

-- | An image placed in a page rectangle.
data ImagePlacement = ImagePlacement
  { placementRect :: Rect
  , placementData :: ImageData
  }
  deriving (Eq, Show)

-- | One drawable element of a page.
data Element
  = -- | Text drawn with its baseline starting at the given point.
    ElementText TextStyle Point Text
  | -- | A stroked line between two points.
    ElementLine Stroke Point Point
  | -- | A stroked and/or filled rectangle.
    ElementRect RectShape
  | -- | A stroked and/or filled path.
    ElementPath PathShape
  | -- | An image drawn into the given rectangle.
    ElementImage ImagePlacement
  deriving (Eq, Show)

-- | One A4 page: a list of elements drawn in order.
newtype Page = Page
  { pageElements :: [Element]
  }
  deriving (Eq, Show)

-- | A PDF document: at least one page (NonEmpty makes the empty document
-- unrepresentable) plus an optional title for the Info dictionary.
data Document = Document
  { documentPages :: NonEmpty Page
  , documentTitle :: Maybe Text
  }
  deriving (Eq, Show)

-- | Errors of the pdfkit boundary validations and of the renderer.
data PdfError
  = -- | A character WinAnsiEncoding cannot represent.
    UnsupportedChar Char
  | -- | A non-positive font size.
    InvalidFontSize Double
  | -- | The JPEG bytes are not a parseable JPEG file.
    InvalidJpeg Text
  | -- | JPEG component counts other than 1 (gray) and 3 (RGB) are unsupported.
    UnsupportedJpegComponents Int
  | -- | The PNG bytes could not be decoded.
    InvalidPng Text
  | -- | The SVG could not be parsed as XML.
    SvgParseError Text
  | -- | A well-formed SVG feature outside the supported subset.
    SvgUnsupported Text
  | -- | A layout helper received inconsistent input.
    LayoutError Text
  deriving (Eq, Show)

-- | Human-readable message of a 'PdfError' (the "clear error" of the
-- unsupported-SVG-feature failures).
renderPdfError :: PdfError -> Text
renderPdfError e = case e of
  UnsupportedChar c -> "character " <> showText c <> " is not representable in WinAnsiEncoding"
  InvalidFontSize d -> "font size must be positive, got " <> showText d
  InvalidJpeg t -> "invalid JPEG: " <> t
  UnsupportedJpegComponents n -> "unsupported JPEG component count " <> showText n <> " (only 1=gray and 3=RGB are supported)"
  InvalidPng t -> "invalid PNG: " <> t
  SvgParseError t -> "SVG parse error: " <> t
  SvgUnsupported t -> "unsupported SVG feature: " <> t
  LayoutError t -> "layout error: " <> t
  where
    showText :: Show a => a -> Text
    showText = T.pack . show
