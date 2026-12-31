-- | SVG paint parsing for the supported subset: solid colors only
-- (#rgb, #rrggbb, rgb(), basic named colors). Paint servers
-- (url(#...) references: gradients, patterns) fail with a clear error.
module PdfKit.Svg.Paint
  ( parseColor
  , parsePaint
  , parseLength
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import PdfKit.Types

-- | Parse a solid color. Supported: #rgb, #rrggbb, rgb(r,g,b) with
-- integer or percentage components, and the basic named colors.
parseColor :: Text -> Either PdfError Color
parseColor t = case T.strip t of
  s
    | "#" `T.isPrefixOf` s -> parseHex (T.drop 1 s)
    | "rgb(" `T.isPrefixOf` s && ")" `T.isSuffixOf` s -> parseRgb (T.drop 4 (T.dropEnd 1 s))
    | otherwise -> case lookup (T.toLower s) namedColors of
        Just c -> Right c
        Nothing -> Left (SvgUnsupported ("unknown color: " <> s))

parseHex :: Text -> Either PdfError Color
parseHex s = case T.length s of
  3 -> case mapM hexVal (T.unpack s) of
    Just [r, g, b] -> Right (Color (fromIntegral (r * 16 + r)) (fromIntegral (g * 16 + g)) (fromIntegral (b * 16 + b)))
    _ -> Left (SvgParseError ("bad hex color: #" <> s))
  6 -> case mapM hexVal (T.unpack s) of
    Just [r1, r2, g1, g2, b1, b2] ->
      Right
        ( Color
            (fromIntegral (r1 * 16 + r2))
            (fromIntegral (g1 * 16 + g2))
            (fromIntegral (b1 * 16 + b2))
        )
    _ -> Left (SvgParseError ("bad hex color: #" <> s))
  _ -> Left (SvgParseError ("hex colors must have 3 or 6 digits: #" <> s))
  where
    hexVal :: Char -> Maybe Int
    hexVal c
      | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
      | c >= 'a' && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
      | c >= 'A' && c <= 'F' = Just (fromEnum c - fromEnum 'A' + 10)
      | otherwise = Nothing

parseRgb :: Text -> Either PdfError Color
parseRgb s = case map T.strip (T.split (== ',') s) of
  [r, g, b] -> Color <$> rgbComponent r <*> rgbComponent g <*> rgbComponent b
  _ -> Left (SvgParseError ("rgb() expects 3 components: " <> s))
  where
    rgbComponent c
      | "%" `T.isSuffixOf` c = do
          n <- readNum (T.dropEnd 1 c)
          if n < 0 || n > 100
            then Left (SvgParseError ("rgb() percentage out of range: " <> c))
            else Right (round (n * 255 / 100))
      | otherwise = do
          n <- readNum c
          if n < 0 || n > 255
            then Left (SvgParseError ("rgb() component out of range: " <> c))
            else Right (round n)
    readNum x = case readMaybe (T.unpack x) of
      Just d -> Right (d :: Double)
      Nothing -> Left (SvgParseError ("not a number in rgb(): " <> x))

-- | The CSS basic named colors plus orange and the grey alias (the
-- colors that actually appear in vector logos).
namedColors :: [(Text, Color)]
namedColors =
  [ ("black", Color 0 0 0)
  , ("silver", Color 192 192 192)
  , ("gray", Color 128 128 128)
  , ("grey", Color 128 128 128)
  , ("white", Color 255 255 255)
  , ("maroon", Color 128 0 0)
  , ("red", Color 255 0 0)
  , ("purple", Color 128 0 128)
  , ("fuchsia", Color 255 0 255)
  , ("green", Color 0 128 0)
  , ("lime", Color 0 255 0)
  , ("olive", Color 128 128 0)
  , ("yellow", Color 255 255 0)
  , ("navy", Color 0 0 128)
  , ("blue", Color 0 0 255)
  , ("teal", Color 0 128 128)
  , ("aqua", Color 0 255 255)
  , ("orange", Color 255 165 0)
  ]

-- | Parse a paint value: a solid color, or "none"/"transparent" for no
-- paint. url(#...) paint servers (gradients, patterns) are out of scope
-- and fail with a clear error.
parsePaint :: Text -> Either PdfError (Maybe Color)
parsePaint t = case T.strip t of
  "none" -> Right Nothing
  "transparent" -> Right Nothing
  s
    | "url(" `T.isPrefixOf` s ->
        Left (SvgUnsupported ("paint server references url(#...) (gradients, patterns) are out of scope: " <> s))
    | otherwise -> Just <$> parseColor s

-- | Parse an SVG length: unitless user units or px. Other units
-- (pt, mm, cm, in, em, ex) and percentages are out of scope and fail
-- with a clear error.
parseLength :: Text -> Either PdfError Double
parseLength t = case T.strip t of
  s
    | "px" `T.isSuffixOf` s -> readNum (T.dropEnd 2 s)
    | any (`T.isSuffixOf` s) ["pt", "mm", "cm", "in", "em", "ex", "%"] ->
        Left (SvgUnsupported ("length unit in '" <> s <> "' is not supported; use unitless user units or px"))
    | otherwise -> readNum s
  where
    readNum x = case readMaybe (T.unpack x) of
      Just d -> Right d
      Nothing -> Left (SvgParseError ("not a length: " <> x))
