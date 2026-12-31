module SvgSpec (spec) where

import Data.ByteString (ByteString)
import qualified Data.Text as T
import Test.Hspec

import PdfKit.Svg
import PdfKit.Types

-- | Parse SVG bytes, failing the test on Left.
svgOk :: ByteString -> [Element]
svgOk bs = case svgElements bs of
  Right els -> els
  Left e -> error ("svgElements failed: " ++ show e)

-- | The single path shape of a one-shape SVG.
onePath :: ByteString -> PathShape
onePath bs = case svgOk bs of
  [ElementPath p] -> p
  other -> error ("expected one path element, got: " ++ show other)

spec :: Spec
spec = describe "PdfKit.Svg" $ do
  describe "supported shapes" $ do
    it "renders a rect as a closed path with its fill color" $ do
      let p = onePath "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect x=\"10\" y=\"20\" width=\"30\" height=\"40\" fill=\"#ff0000\"/></svg>"
      pathCommands p `shouldBe`
        [ MoveTo (Point 10 20)
        , LineTo (Point 40 20)
        , LineTo (Point 40 60)
        , LineTo (Point 10 60)
        , ClosePath
        ]
      pathFill p `shouldBe` Just (Color 255 0 0)
      pathStroke p `shouldBe` Nothing
    it "renders a circle as four cubic beziers" $ do
      let p = onePath "<svg><circle cx=\"50\" cy=\"50\" r=\"10\"/></svg>"
          cmds = pathCommands p
      length cmds `shouldBe` 6 -- MoveTo + 4 CurveTo + ClosePath
      case cmds of
        (MoveTo (Point x y) : rest) -> do
          (x, y) `shouldBe` (60, 50)
          let endpoints = [q | CurveTo _ _ q <- rest]
          endpoints `shouldBe` [Point 50 60, Point 40 50, Point 50 40, Point 60 50]
        other -> expectationFailure ("unexpected first command: " ++ show other)
      case reverse cmds of
        (ClosePath : _) -> pure ()
        _ -> expectationFailure "circle path must end with ClosePath"
      pathFill p `shouldBe` Just black -- SVG default fill is black
    it "renders a polygon as a closed polyline" $ do
      let p = onePath "<svg><polygon points=\"0,0 10,0 10,10\" fill=\"blue\"/></svg>"
      pathCommands p `shouldBe`
        [MoveTo (Point 0 0), LineTo (Point 10 0), LineTo (Point 10 10), ClosePath]
      pathFill p `shouldBe` Just (Color 0 0 255)
    it "renders a path with M/L/C/Z commands" $ do
      let p = onePath "<svg><path d=\"M 0 0 L 10 0 C 10 5 15 5 15 10 Z\" fill=\"#123456\"/></svg>"
      pathCommands p `shouldBe`
        [ MoveTo (Point 0 0)
        , LineTo (Point 10 0)
        , CurveTo (Point 10 5) (Point 15 5) (Point 15 10)
        , ClosePath
        ]
      pathFill p `shouldBe` Just (Color 0x12 0x34 0x56)
  describe "transforms" $ do
    it "applies translate to the shape points" $ do
      let p = onePath "<svg><path d=\"M 0 0 L 10 0\" transform=\"translate(5,5)\"/></svg>"
      pathCommands p `shouldBe` [MoveTo (Point 5 5), LineTo (Point 15 5)]
    it "composes nested group and element transforms" $ do
      let p = onePath "<svg><g transform=\"translate(10,0)\"><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" transform=\"scale(2)\"/></g></svg>"
      pathCommands p `shouldBe`
        [ MoveTo (Point 10 0)
        , LineTo (Point 30 0)
        , LineTo (Point 30 20)
        , LineTo (Point 10 20)
        , ClosePath
        ]
    it "applies matrix() transforms" $ do
      let p = onePath "<svg><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" transform=\"matrix(1 0 0 1 7 8)\"/></svg>"
      pathCommands p `shouldBe`
        [ MoveTo (Point 7 8)
        , LineTo (Point 17 8)
        , LineTo (Point 17 18)
        , LineTo (Point 7 18)
        , ClosePath
        ]
  describe "paint and inheritance" $ do
    it "inherits fill from a group" $ do
      let p = onePath "<svg><g fill=\"#00ff00\"><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\"/></g></svg>"
      pathFill p `shouldBe` Just (Color 0 255 0)
    it "supports fill=none with a stroked outline" $ do
      let p = onePath "<svg><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" fill=\"none\" stroke=\"#000000\" stroke-width=\"2\"/></svg>"
      pathFill p `shouldBe` Nothing
      pathStroke p `shouldBe` Just (Stroke black 2)
    it "defaults stroke-width to 1" $ do
      let p = onePath "<svg><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" fill=\"none\" stroke=\"red\"/></svg>"
      pathStroke p `shouldBe` Just (Stroke (Color 255 0 0) 1)
    it "supports fill-rule=evenodd" $ do
      let p = onePath "<svg><path d=\"M0 0L1 1Z\" fill-rule=\"evenodd\"/></svg>"
      pathEvenOdd p `shouldBe` True
    it "supports the style attribute for the supported properties" $ do
      let p = onePath "<svg><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" style=\"fill:#ff0000;stroke:none\"/></svg>"
      pathFill p `shouldBe` Just (Color 255 0 0)
      pathStroke p `shouldBe` Nothing
    it "skips shapes that paint nothing (fill=none, no stroke)" $ do
      svgOk "<svg><rect x=\"0\" y=\"0\" width=\"10\" height=\"10\" fill=\"none\"/></svg>" `shouldBe` []
  describe "unsupported features fail with a clear error" $ do
    it "rejects linearGradient elements" $ do
      svgElements "<svg><defs><linearGradient id=\"g\"/></defs><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\"/></svg>"
        `shouldSatisfy` isUnsupported "linearGradient"
    it "rejects gradient paint references url(#...)" $ do
      svgElements "<svg><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\" fill=\"url(#g)\"/></svg>"
        `shouldSatisfy` isUnsupported "url"
    it "rejects clipPath" $ do
      svgElements "<svg><clipPath id=\"c\"><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\"/></clipPath></svg>"
        `shouldSatisfy` isUnsupported "clipPath"
    it "rejects SVG text elements" $ do
      svgElements "<svg><text x=\"0\" y=\"0\">hi</text></svg>"
        `shouldSatisfy` isUnsupported "text"
    it "rejects ellipse, line and polyline (out of the supported subset)" $ do
      svgElements "<svg><ellipse cx=\"1\" cy=\"1\" rx=\"1\" ry=\"1\"/></svg>" `shouldSatisfy` isUnsupported "ellipse"
      svgElements "<svg><line x1=\"0\" y1=\"0\" x2=\"1\" y2=\"1\"/></svg>" `shouldSatisfy` isUnsupported "line"
      svgElements "<svg><polyline points=\"0,0 1,1\"/></svg>" `shouldSatisfy` isUnsupported "polyline"
    it "rejects nested svg elements" $ do
      svgElements "<svg><svg x=\"0\" y=\"0\"></svg></svg>" `shouldSatisfy` isUnsupported "svg"
    it "rejects unsupported path commands" $ do
      svgElements "<svg><path d=\"M 0 0 A 5 5 0 0 1 10 10\"/></svg>" `shouldSatisfy` isUnsupported "A"
    it "rejects rendering-affecting attributes (opacity, clip-path, filters)" $ do
      svgElements "<svg><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\" opacity=\"0.5\"/></svg>"
        `shouldSatisfy` isUnsupported "opacity"
      svgElements "<svg><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\" clip-path=\"url(#c)\"/></svg>"
        `shouldSatisfy` isUnsupported "clip-path"
    it "rejects unsupported style properties" $ do
      svgElements "<svg><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\" style=\"opacity:0.5\"/></svg>"
        `shouldSatisfy` isUnsupported "opacity"
    it "rejects rotate transforms" $ do
      svgElements "<svg><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\" transform=\"rotate(45)\"/></svg>"
        `shouldSatisfy` isUnsupported "rotate"
    it "rejects malformed XML" $ do
      svgElements "<svg><rect></svg>" `shouldSatisfy` isLeft
    it "rejects a non-svg root element" $ do
      svgElements "<html></html>" `shouldSatisfy` isLeft
  describe "svgLogo" $ do
    it "scales an SVG with width/height into a target rect (contain, centered)" $ do
      let els = case svgLogo (Rect 0 0 200 200) "<svg width=\"100\" height=\"50\"><rect x=\"0\" y=\"0\" width=\"100\" height=\"50\" fill=\"#123456\"/></svg>" of
            Right e -> e
            Left err -> error (show err)
      case els of
        [ElementPath p] -> pathCommands p `shouldBe`
          [ MoveTo (Point 0 50)
          , LineTo (Point 200 50)
          , LineTo (Point 200 150)
          , LineTo (Point 0 150)
          , ClosePath
          ]
        other -> expectationFailure ("unexpected: " ++ show other)
    it "uses the viewBox when present (including min-x/min-y)" $ do
      let els = svgLogo (Rect 0 0 200 200) "<svg viewBox=\"10 10 100 50\"><rect x=\"10\" y=\"10\" width=\"100\" height=\"50\" fill=\"#123456\"/></svg>"
      case els of
        Right [ElementPath p] -> pathCommands p `shouldBe`
          [ MoveTo (Point 0 50)
          , LineTo (Point 200 50)
          , LineTo (Point 200 150)
          , LineTo (Point 0 150)
          , ClosePath
          ]
        other -> expectationFailure ("unexpected: " ++ show other)
    it "fails clearly when the SVG has no viewBox and no width/height" $ do
      svgLogo (Rect 0 0 200 200) "<svg><rect x=\"0\" y=\"0\" width=\"1\" height=\"1\"/></svg>"
        `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _ = False
    isUnsupported :: T.Text -> Either PdfError a -> Bool
    isUnsupported needle (Left (SvgUnsupported msg)) = needle `T.isInfixOf` msg
    isUnsupported _ _ = False
