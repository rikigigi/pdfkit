-- | SVG affine transforms (the supported subset: translate, scale,
-- matrix). A 'Matrix' is the SVG/PDF affine matrix [a c e; b d f]
-- mapping (x, y) to (a*x + c*y + e, b*x + d*y + f).
module PdfKit.Svg.Matrix
  ( Matrix (..)
  , identityMatrix
  , translateMatrix
  , scaleMatrix
  , multiplyMatrix
  , applyMatrix
  , parseTransform
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import PdfKit.Types

-- | The SVG affine matrix (a b c d e f).
data Matrix = Matrix Double Double Double Double Double Double
  deriving (Eq, Show)

identityMatrix :: Matrix
identityMatrix = Matrix 1 0 0 1 0 0

translateMatrix :: Double -> Double -> Matrix
translateMatrix tx ty = Matrix 1 0 0 1 tx ty

scaleMatrix :: Double -> Double -> Matrix
scaleMatrix sx sy = Matrix sx 0 0 sy 0 0

-- | Matrix composition: @m1 \`multiplyMatrix\` m2@ applies @m2@ first,
-- then @m1@ (standard affine composition).
multiplyMatrix :: Matrix -> Matrix -> Matrix
multiplyMatrix (Matrix a1 b1 c1 d1 e1 f1) (Matrix a2 b2 c2 d2 e2 f2) =
  Matrix
    (a1 * a2 + c1 * b2)
    (b1 * a2 + d1 * b2)
    (a1 * c2 + c1 * d2)
    (b1 * c2 + d1 * d2)
    (a1 * e2 + c1 * f2 + e1)
    (b1 * e2 + d1 * f2 + f1)

applyMatrix :: Matrix -> Point -> Point
applyMatrix (Matrix a b c d e f) (Point x y) =
  Point (a * x + c * y + e) (b * x + d * y + f)

-- | Parse an SVG @transform@ attribute value into a single consolidated
-- matrix. Supported functions: translate, scale, matrix. Anything else
-- (rotate, skewX, skewY) fails with a clear 'SvgUnsupported' error.
--
-- Per the SVG spec, in a list "T1 T2" the consolidated matrix is
-- T1·T2, i.e. T2 applies to the point first.
parseTransform :: Text -> Either PdfError Matrix
parseTransform t = go identityMatrix (T.strip t)
  where
    go acc rest
      | T.null rest = Right acc
      | otherwise = do
          (m, rest') <- parseOne rest
          go (acc `multiplyMatrix` m) (T.strip rest')
    parseOne s = do
      let (name, afterName) = T.span (\c -> c /= '(' && c /= ' ' && c /= '\t' && c /= '\n' && c /= ',') s
          afterOpen = T.drop 1 (T.dropWhile (\c -> c == ' ' || c == '\t') afterName)
      if T.null name || T.null afterName || T.head afterName /= '('
        then Left (SvgUnsupported ("cannot parse transform near: " <> T.take 20 s))
        else Right ()
      let (args, afterClose) = T.break (== ')') afterOpen
      if T.null afterClose
        then Left (SvgUnsupported ("unclosed transform function: " <> name))
        else Right ()
      nums <- parseNumList args
      m <- case name of
        "translate" -> case nums of
          [tx] -> Right (translateMatrix tx 0)
          [tx, ty] -> Right (translateMatrix tx ty)
          _ -> Left (SvgParseError "translate() expects 1 or 2 arguments")
        "scale" -> case nums of
          [sx] -> Right (scaleMatrix sx sx)
          [sx, sy] -> Right (scaleMatrix sx sy)
          _ -> Left (SvgParseError "scale() expects 1 or 2 arguments")
        "matrix" -> case nums of
          [a, b, c, d, e, f] -> Right (Matrix a b c d e f)
          _ -> Left (SvgParseError "matrix() expects exactly 6 arguments")
        other -> Left (SvgUnsupported ("transform function '" <> other <> "' is not supported; supported: translate, scale, matrix"))
      pure (m, T.drop 1 afterClose)

-- | Parse a list of numbers separated by commas and/or whitespace.
parseNumList :: Text -> Either PdfError [Double]
parseNumList t = mapM parseNum (filter (not . T.null) (T.split (\c -> c == ',' || c == ' ' || c == '\t' || c == '\n') t))
  where
    parseNum s = case readMaybe (T.unpack s) of
      Just d -> Right d
      Nothing -> Left (SvgParseError ("not a number in transform: " <> s))
