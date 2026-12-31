-- | Base-14 font support: PDF font names, WinAnsiEncoding of text and
-- width measurement from the Adobe AFM metrics (the generated
-- "PdfKit.Font.WinAnsi" tables).
module PdfKit.Font
  ( baseFontName
  , encodeWinAnsi
  , charWidth
  , textWidth
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8)

import PdfKit.Font.WinAnsi (courierCharWidth, helveticaBoldCharWidth, helveticaCharWidth, winAnsiEncode)
import PdfKit.Types

-- | The /BaseFont name of a supported base-14 font.
baseFontName :: Font -> Text
baseFontName f = case f of
  Helvetica -> "Helvetica"
  HelveticaBold -> "Helvetica-Bold"
  Courier -> "Courier"

-- | Encode text to WinAnsiEncoding bytes. Characters WinAnsi cannot
-- represent (and control characters: newlines are the job of the layout
-- helpers, not of a Tj string) are rejected with 'UnsupportedChar'.
encodeWinAnsi :: Text -> Either PdfError ByteString
encodeWinAnsi t = BS.pack <$> mapM encodeChar (T.unpack t)
  where
    encodeChar c = case winAnsiEncode c of
      Just w -> Right w
      Nothing -> Left (UnsupportedChar c)

-- | Width of one WinAnsi byte in 1/1000 em units, from the Adobe AFM
-- metrics of the base-14 fonts.
charWidth :: Font -> Word8 -> Int
charWidth f = case f of
  Helvetica -> helveticaCharWidth
  HelveticaBold -> helveticaBoldCharWidth
  Courier -> courierCharWidth

-- | Width of a text in points at the given font size (for wrapping and
-- measurement). Fails on characters WinAnsi cannot represent.
textWidth :: Font -> FontSize -> Text -> Either PdfError Double
textWidth f (FontSize size) t = do
  bytes <- encodeWinAnsi t
  pure $ size * fromIntegral (BS.foldl' (\acc w -> acc + charWidth f w) 0 bytes) / 1000
