module SvgPaintSpec (spec) where

import Test.Hspec

import PdfKit.Svg.Paint
import PdfKit.Types

spec :: Spec
spec = describe "PdfKit.Svg.Paint" $ do
  describe "parseColor" $ do
    it "parses #rrggbb" $ do
      parseColor "#ff0000" `shouldBe` Right (Color 255 0 0)
      parseColor "#123456" `shouldBe` Right (Color 0x12 0x34 0x56)
    it "parses #rgb" $ do
      parseColor "#f00" `shouldBe` Right (Color 255 0 0)
    it "parses rgb() with integers and percentages" $ do
      parseColor "rgb(255, 0, 0)" `shouldBe` Right (Color 255 0 0)
      parseColor "rgb(100%,0%,0%)" `shouldBe` Right (Color 255 0 0)
    it "parses basic named colors" $ do
      parseColor "red" `shouldBe` Right (Color 255 0 0)
      parseColor "white" `shouldBe` Right (Color 255 255 255)
      parseColor "blue" `shouldBe` Right (Color 0 0 255)
      parseColor "orange" `shouldBe` Right (Color 255 165 0)
    it "rejects unknown colors" $ do
      parseColor "rebeccapurple" `shouldSatisfy` isLeft
      parseColor "#12345" `shouldSatisfy` isLeft
      parseColor "rgb(1,2)" `shouldSatisfy` isLeft
  describe "parsePaint" $ do
    it "maps none to Nothing" $ do
      parsePaint "none" `shouldBe` Right Nothing
      parsePaint "transparent" `shouldBe` Right Nothing
    it "maps a color to Just" $ do
      parsePaint "#00ff00" `shouldBe` Right (Just (Color 0 255 0))
    it "rejects url(#...) paint servers (gradients/patterns) with a clear error" $ do
      parsePaint "url(#grad)" `shouldSatisfy` isLeft
  describe "parseLength" $ do
    it "parses unitless numbers and px" $ do
      parseLength "10" `shouldBe` Right 10
      parseLength "10.5" `shouldBe` Right 10.5
      parseLength "10px" `shouldBe` Right 10
      parseLength "-3" `shouldBe` Right (-3)
    it "rejects other units and percentages with a clear error" $ do
      parseLength "10pt" `shouldSatisfy` isLeft
      parseLength "50%" `shouldSatisfy` isLeft
      parseLength "abc" `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _ = False
