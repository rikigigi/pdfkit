-- | The minimal SVG-subset renderer for vector logos.
--
-- Supported: <path> (M/L/C/Z commands, absolute and relative), <rect>,
-- <circle>, <polygon>, <g> groups, solid fill/stroke colors (with
-- inheritance through groups), fill-rule, stroke-width, the style
-- attribute for those same properties, and transforms (translate,
-- scale, matrix). <defs> content is validated but not rendered.
--
-- Out of scope and failing with a clear 'SvgUnsupported' error:
-- gradients, patterns, clips, masks, filters, SVG text, images, nested
-- <svg>, <use>, ellipse/line/polyline, rotate/skew transforms, path
-- commands other than M/L/C/Z, url(#...) paint references, opacity and
-- other rendering-affecting attributes, non-px length units.
--
-- SVG user units map 1:1 to PDF points and the y axis already points
-- down, matching the pdfkit page coordinates.
module PdfKit.Svg
  ( svgElements
  , svgLogo
  ) where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)
import qualified Text.XML as XML

import PdfKit.Svg.Matrix
import PdfKit.Svg.Paint
import PdfKit.Svg.PathData
import PdfKit.Types

-- | The inherited drawing state while walking the SVG tree.
data Ctx = Ctx
  { ctxMatrix :: Matrix
  , ctxFill :: Maybe Color
  , ctxStrokeColor :: Maybe Color
  , ctxStrokeWidth :: Double
  , ctxEvenOdd :: Bool
  }

defCtx :: Ctx
defCtx = Ctx identityMatrix (Just black) Nothing 1 False

-- | Render an SVG document to pdfkit elements in SVG user coordinates
-- (1 unit = 1 PDF point, origin top-left, y down).
svgElements :: ByteString -> Either PdfError [Element]
svgElements bytes = do
  root <- parseRoot bytes
  ctx <- applyCommonAttrs defCtx root
  walkChildren ctx (XML.elementNodes root)

-- | Render an SVG document scaled into a target page rectangle
-- (aspect ratio preserved, centered) — the vector-logo placement
-- helper. The SVG size comes from the viewBox, or from width/height.
svgLogo :: Rect -> ByteString -> Either PdfError [Element]
svgLogo target bytes = do
  root <- parseRoot bytes
  (minX, minY, w, h) <- svgViewport root
  if w <= 0 || h <= 0
    then Left (SvgParseError "SVG viewport has non-positive size")
    else Right ()
  let s = min (rectWidth target / w) (rectHeight target / h)
      -- the position where the viewBox min-x/min-y maps to; the matrix
      -- below already translates by (-minX, -minY) before scaling
      offsetX = rectX target + (rectWidth target - w * s) / 2
      offsetY = rectY target + (rectHeight target - h * s) / 2
      m =
        translateMatrix offsetX offsetY
          `multiplyMatrix` (scaleMatrix s s `multiplyMatrix` translateMatrix (-minX) (-minY))
  ctx <- applyCommonAttrs (defCtx {ctxMatrix = m}) root
  walkChildren ctx (XML.elementNodes root)

parseRoot :: ByteString -> Either PdfError XML.Element
parseRoot bytes = case XML.parseLBS XML.def (BL.fromStrict bytes) of
  Left e -> Left (SvgParseError (T.pack (show e)))
  Right doc ->
    let root = XML.documentRoot doc
        n = XML.nameLocalName (XML.elementName root)
    in if n == "svg"
        then Right root
        else Left (SvgParseError ("root element is <" <> n <> ">, expected <svg>"))

-- | The SVG viewport (min-x, min-y, width, height) from the viewBox or
-- the width/height attributes.
svgViewport :: XML.Element -> Either PdfError (Double, Double, Double, Double)
svgViewport root = case attr "viewBox" root of
  Just vb -> do
    nums <- mapM readNum (T.words (T.map (\c -> if c == ',' then ' ' else c) vb))
    case nums of
      [minX, minY, w, h] -> Right (minX, minY, w, h)
      _ -> Left (SvgParseError ("viewBox must have exactly 4 numbers: " <> vb))
  Nothing -> do
    w <- requiredLength "width"
    h <- requiredLength "height"
    Right (0, 0, w, h)
  where
    readNum s = case readMaybe (T.unpack s) of
      Just d -> Right d
      Nothing -> Left (SvgParseError ("not a number in viewBox: " <> s))
    requiredLength name = case attr name root of
      Just v -> parseLength v
      Nothing -> Left (SvgParseError ("SVG has no viewBox and no " <> name <> " attribute; cannot scale the logo"))

-- | Look up an attribute by local name (namespace-agnostic).
attr :: Text -> XML.Element -> Maybe Text
attr local el =
  listToMaybe
    [v | (k, v) <- M.toList (XML.elementAttributes el), XML.nameLocalName k == local]

localName :: XML.Element -> Text
localName el = XML.nameLocalName (XML.elementName el)

requireAttr :: Text -> XML.Element -> Either PdfError Text
requireAttr name el = case attr name el of
  Just v -> Right v
  Nothing -> Left (SvgParseError ("<" <> localName el <> "> requires a '" <> name <> "' attribute"))

lengthAttr :: Text -> XML.Element -> Either PdfError Double
lengthAttr name el = case attr name el of
  Nothing -> Right 0
  Just v -> parseLength v

-- | Rendering-affecting attributes outside the subset: failing is
-- better than silently misrendering.
deniedAttrs :: [Text]
deniedAttrs =
  [ "opacity"
  , "fill-opacity"
  , "stroke-opacity"
  , "filter"
  , "clip-path"
  , "mask"
  , "stroke-dasharray"
  , "stroke-linecap"
  , "stroke-linejoin"
  , "marker-start"
  , "marker-mid"
  , "marker-end"
  ]

checkDeniedAttrs :: XML.Element -> Either PdfError ()
checkDeniedAttrs el =
  case filter (`elem` deniedAttrs) (map XML.nameLocalName (M.keys (XML.elementAttributes el))) of
    [] -> Right ()
    (a : _) ->
      Left
        ( SvgUnsupported
            ("attribute '" <> a <> "' is not supported (rendering-affecting attributes are out of the SVG subset)")
        )

-- | Apply the common attributes (transform, fill, stroke, stroke-width,
-- fill-rule, style) of an element to the inherited context.
applyCommonAttrs :: Ctx -> XML.Element -> Either PdfError Ctx
applyCommonAttrs ctx el = do
  checkDeniedAttrs el
  ctx1 <- applyTransform ctx
  ctx2 <- applyFill ctx1
  ctx3 <- applyStroke ctx2
  ctx4 <- applyStrokeWidth ctx3
  ctx5 <- applyFillRule ctx4
  applyStyle ctx5
  where
    applyTransform c = case attr "transform" el of
      Nothing -> Right c
      Just t -> do
        m <- parseTransform t
        Right c {ctxMatrix = ctxMatrix c `multiplyMatrix` m}
    applyFill c = case attr "fill" el of
      Nothing -> Right c
      Just "inherit" -> Right c
      Just v -> do
        p <- parsePaint v
        Right c {ctxFill = p}
    applyStroke c = case attr "stroke" el of
      Nothing -> Right c
      Just "inherit" -> Right c
      Just v -> do
        p <- parsePaint v
        Right c {ctxStrokeColor = p}
    applyStrokeWidth c = case attr "stroke-width" el of
      Nothing -> Right c
      Just v -> do
        w <- parseLength v
        Right c {ctxStrokeWidth = w}
    applyFillRule c = case attr "fill-rule" el of
      Nothing -> Right c
      Just "nonzero" -> Right c {ctxEvenOdd = False}
      Just "evenodd" -> Right c {ctxEvenOdd = True}
      Just v -> Left (SvgParseError ("unknown fill-rule: " <> v))
    applyStyle c = case attr "style" el of
      Nothing -> Right c
      Just s -> foldM applyStylePiece c (T.split (== ';') s)
    applyStylePiece c piece
      | T.null (T.strip piece) = Right c
      | otherwise = case T.break (== ':') piece of
          (k, v)
            | T.null v -> Left (SvgParseError ("bad style declaration: " <> piece))
            | otherwise -> applyStyleProp c (T.strip k) (T.strip (T.drop 1 v))
    applyStyleProp c k v = case k of
      "fill" -> if v == "inherit" then Right c else do
        p <- parsePaint v
        Right c {ctxFill = p}
      "stroke" -> if v == "inherit" then Right c else do
        p <- parsePaint v
        Right c {ctxStrokeColor = p}
      "stroke-width" -> do
        w <- parseLength v
        Right c {ctxStrokeWidth = w}
      "fill-rule" -> case v of
        "nonzero" -> Right c {ctxEvenOdd = False}
        "evenodd" -> Right c {ctxEvenOdd = True}
        _ -> Left (SvgParseError ("unknown fill-rule: " <> v))
      other ->
        Left
          ( SvgUnsupported
              ("style property '" <> other <> "' is not supported; supported: fill, stroke, stroke-width, fill-rule")
          )

walkChildren :: Ctx -> [XML.Node] -> Either PdfError [Element]
walkChildren ctx nodes = concat <$> mapM (walkNode ctx) nodes

walkNode :: Ctx -> XML.Node -> Either PdfError [Element]
walkNode ctx node = case node of
  XML.NodeElement el -> walkElement ctx el
  XML.NodeContent _ -> Right []
  XML.NodeComment _ -> Right []
  XML.NodeInstruction _ -> Right []

-- | Elements that are well-formed SVG but outside the supported subset.
unsupportedElements :: [Text]
unsupportedElements =
  [ "linearGradient"
  , "radialGradient"
  , "clipPath"
  , "mask"
  , "pattern"
  , "text"
  , "tspan"
  , "textPath"
  , "image"
  , "foreignObject"
  , "style"
  , "script"
  , "ellipse"
  , "line"
  , "polyline"
  , "use"
  , "symbol"
  , "marker"
  , "filter"
  , "animate"
  , "animateTransform"
  , "animateMotion"
  , "set"
  ]

walkElement :: Ctx -> XML.Element -> Either PdfError [Element]
walkElement ctx el = case localName el of
  "g" -> do
    ctx' <- applyCommonAttrs ctx el
    walkChildren ctx' (XML.elementNodes el)
  "defs" -> do
    -- definition containers are not rendered directly, but their
    -- content is validated so unsupported features (gradients, clips,
    -- filters) fail with a clear error
    ctx' <- applyCommonAttrs ctx el
    _ <- walkChildren ctx' (XML.elementNodes el)
    Right []
  "path" -> do
    ctx' <- applyCommonAttrs ctx el
    d <- requireAttr "d" el
    cmds <- parsePathData d
    pure (mkShape ctx' cmds)
  "rect" -> do
    ctx' <- applyCommonAttrs ctx el
    mCmds <- rectCommands el
    pure (maybe [] (mkShape ctx') mCmds)
  "circle" -> do
    ctx' <- applyCommonAttrs ctx el
    mCmds <- circleCommands el
    pure (maybe [] (mkShape ctx') mCmds)
  "polygon" -> do
    ctx' <- applyCommonAttrs ctx el
    mCmds <- polygonCommands el
    pure (maybe [] (mkShape ctx') mCmds)
  "svg" -> Left (SvgUnsupported "nested <svg> elements are out of scope")
  name
    | name `elem` unsupportedElements ->
        Left (SvgUnsupported ("<" <> name <> "> is out of the supported SVG subset"))
    | "fe" `T.isPrefixOf` name ->
        Left (SvgUnsupported ("<" <> name <> "> (filter primitive) is out of the supported SVG subset"))
    | otherwise -> Left (SvgUnsupported ("unknown SVG element <" <> name <> ">"))

-- | Build the element(s) of a shape: apply the consolidated transform,
-- resolve fill/stroke from the context, skip shapes that paint nothing.
mkShape :: Ctx -> [PathCommand] -> [Element]
mkShape ctx cmds =
  let cmds' = map (applyCmd (ctxMatrix ctx)) cmds
      fill = ctxFill ctx
      stroke = case ctxStrokeColor ctx of
        Nothing -> Nothing
        Just c -> Just (Stroke c (ctxStrokeWidth ctx))
  in if isNothing fill && isNothing stroke
      then []
      else [ElementPath (PathShape cmds' fill stroke (ctxEvenOdd ctx))]

applyCmd :: Matrix -> PathCommand -> PathCommand
applyCmd m c = case c of
  MoveTo p -> MoveTo (applyMatrix m p)
  LineTo p -> LineTo (applyMatrix m p)
  CurveTo p1 p2 p3 -> CurveTo (applyMatrix m p1) (applyMatrix m p2) (applyMatrix m p3)
  ClosePath -> ClosePath

rectCommands :: XML.Element -> Either PdfError (Maybe [PathCommand])
rectCommands el = do
  x <- lengthAttr "x" el
  y <- lengthAttr "y" el
  w <- lengthAttr "width" el
  h <- lengthAttr "height" el
  if w <= 0 || h <= 0
    then Right Nothing -- a zero-size rect renders nothing (SVG semantics)
    else
      Right
        ( Just
            [ MoveTo (Point x y)
            , LineTo (Point (x + w) y)
            , LineTo (Point (x + w) (y + h))
            , LineTo (Point x (y + h))
            , ClosePath
            ]
        )

-- | A circle as four cubic bezier arcs (the standard kappa
-- approximation, exact enough for logo rendering).
circleCommands :: XML.Element -> Either PdfError (Maybe [PathCommand])
circleCommands el = do
  cx <- lengthAttr "cx" el
  cy <- lengthAttr "cy" el
  r <- case attr "r" el of
    Nothing -> Left (SvgParseError "<circle> requires an 'r' attribute")
    Just v -> parseLength v
  if r <= 0
    then Right Nothing
    else Right (Just (circlePath cx cy r))

circlePath :: Double -> Double -> Double -> [PathCommand]
circlePath cx cy r =
  [ MoveTo (Point (cx + r) cy)
  , CurveTo (Point (cx + r) (cy + k)) (Point (cx + k) (cy + r)) (Point cx (cy + r))
  , CurveTo (Point (cx - k) (cy + r)) (Point (cx - r) (cy + k)) (Point (cx - r) cy)
  , CurveTo (Point (cx - r) (cy - k)) (Point (cx - k) (cy - r)) (Point cx (cy - r))
  , CurveTo (Point (cx + k) (cy - r)) (Point (cx + r) (cy - k)) (Point (cx + r) cy)
  , ClosePath
  ]
  where
    k = kappa * r
    kappa = 0.5522847498307936

polygonCommands :: XML.Element -> Either PdfError (Maybe [PathCommand])
polygonCommands el = do
  pts <- case attr "points" el of
    Nothing -> Left (SvgParseError "<polygon> requires a 'points' attribute")
    Just v -> parsePoints v
  case pts of
    [] -> Right Nothing
    [_] -> Right Nothing
    (p : ps) -> Right (Just (MoveTo p : map LineTo ps ++ [ClosePath]))

parsePoints :: Text -> Either PdfError [Point]
parsePoints t = do
  nums <- mapM readNum (filter (not . T.null) (T.split (\c -> c == ',' || c == ' ' || c == '\t' || c == '\n') t))
  if odd (length nums)
    then Left (SvgParseError "polygon points must be x,y pairs")
    else Right (pairUp nums)
  where
    readNum s = case readMaybe (T.unpack s) of
      Just d -> Right d
      Nothing -> Left (SvgParseError ("not a number in points: " <> s))
    pairUp [] = []
    pairUp (x : y : rest) = Point x y : pairUp rest
    pairUp _ = [] -- unreachable: even count validated
