module TypesSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import PdfKit.Types

spec :: Spec
spec = describe "PdfKit.Types" $ do
  describe "mkFontSize" $ do
    it "accepts a positive size" $ do
      mkFontSize 10 `shouldBe` Right (FontSize 10)
    it "rejects zero" $ do
      mkFontSize 0 `shouldSatisfy` isLeft
    it "rejects a negative size" $ do
      mkFontSize (-3) `shouldSatisfy` isLeft
  describe "Document" $ do
    it "requires at least one page (NonEmpty)" $ do
      let doc = Document (Page [] :| [Page []]) Nothing
      length (documentPages doc) `shouldBe` 2
  describe "Color" $ do
    it "components are Word8 (out-of-range unrepresentable)" $ do
      colorRed (Color 255 128 0) `shouldBe` 255
  describe "a4 page constants" $ do
    it "A4 is 595.28 x 841.89 pt" $ do
      a4Width `shouldBe` 595.28
      a4Height `shouldBe` 841.89
  where
    isLeft (Left _) = True
    isLeft _ = False
