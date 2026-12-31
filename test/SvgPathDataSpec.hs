module SvgPathDataSpec (spec) where

import Test.Hspec

import PdfKit.Svg.PathData
import PdfKit.Types

spec :: Spec
spec = describe "PdfKit.Svg.PathData" $ do
  it "parses absolute M/L/Z" $ do
    parsePathData "M 10 20 L 30 40 Z"
      `shouldBe` Right [MoveTo (Point 10 20), LineTo (Point 30 40), ClosePath]
  it "parses relative m/l/z" $ do
    parsePathData "m 10 20 l 5 5 z"
      `shouldBe` Right [MoveTo (Point 10 20), LineTo (Point 15 25), ClosePath]
  it "treats extra pairs after M as implicit L" $ do
    parsePathData "M 0 0 10 10 20 20"
      `shouldBe` Right [MoveTo (Point 0 0), LineTo (Point 10 10), LineTo (Point 20 20)]
  it "treats extra pairs after m as implicit relative l" $ do
    parsePathData "m 1 1 2 2"
      `shouldBe` Right [MoveTo (Point 1 1), LineTo (Point 3 3)]
  it "parses absolute C curves" $ do
    parsePathData "M 0 0 C 10 0 10 10 20 10"
      `shouldBe` Right [MoveTo (Point 0 0), CurveTo (Point 10 0) (Point 10 10) (Point 20 10)]
  it "parses relative c curves against the current point" $ do
    parsePathData "M 10 10 c 1 1 2 2 3 3"
      `shouldBe` Right [MoveTo (Point 10 10), CurveTo (Point 11 11) (Point 12 12) (Point 13 13)]
  it "parses multi-segment C (each segment relative to the previous end)" $ do
    parsePathData "M 0 0 c 1 1 2 2 3 3 4 4 5 5 6 6"
      `shouldBe` Right
        [ MoveTo (Point 0 0)
        , CurveTo (Point 1 1) (Point 2 2) (Point 3 3)
        , CurveTo (Point 7 7) (Point 8 8) (Point 9 9)
        ]
  it "parses numbers without separators (sign acts as separator)" $ do
    parsePathData "M-10-20L30.5.5"
      `shouldBe` Right [MoveTo (Point (-10) (-20)), LineTo (Point 30.5 0.5)]
  it "parses comma-separated coordinates" $ do
    parsePathData "M10,20L30,40"
      `shouldBe` Right [MoveTo (Point 10 20), LineTo (Point 30 40)]
  it "rejects unsupported commands (A arcs, H, V, S, Q, T) with a clear error" $ do
    parsePathData "M 0 0 A 5 5 0 0 1 10 10" `shouldSatisfy` isLeft
    parsePathData "M 0 0 H 10" `shouldSatisfy` isLeft
    parsePathData "M 0 0 Q 1 1 2 2" `shouldSatisfy` isLeft
  it "rejects a wrong parameter count" $ do
    parsePathData "M 0 0 L 10" `shouldSatisfy` isLeft
    parsePathData "M 0 0 C 1 1 2 2" `shouldSatisfy` isLeft
  it "rejects empty path data" $ do
    parsePathData "" `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _ = False
