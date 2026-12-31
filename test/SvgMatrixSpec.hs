module SvgMatrixSpec (spec) where

import Test.Hspec

import PdfKit.Svg.Matrix
import PdfKit.Types

spec :: Spec
spec = describe "PdfKit.Svg.Matrix" $ do
  describe "applyMatrix" $ do
    it "identity leaves points unchanged" $ do
      applyMatrix identityMatrix (Point 3 4) `shouldBe` Point 3 4
    it "translate moves points" $ do
      applyMatrix (translateMatrix 10 20) (Point 1 2) `shouldBe` Point 11 22
    it "scale scales points" $ do
      applyMatrix (scaleMatrix 2 3) (Point 1 2) `shouldBe` Point 2 6
  describe "multiplyMatrix" $ do
    it "composes so the right matrix applies first" $ do
      -- translate . scale: scale first, then translate
      applyMatrix (translateMatrix 10 20 `multiplyMatrix` scaleMatrix 2 2) (Point 1 1)
        `shouldBe` Point 12 22
  describe "parseTransform" $ do
    it "parses translate with one or two args" $ do
      parseTransform "translate(10,20)" `shouldBe` Right (translateMatrix 10 20)
      parseTransform "translate(10)" `shouldBe` Right (translateMatrix 10 0)
    it "parses scale with one or two args" $ do
      parseTransform "scale(2)" `shouldBe` Right (scaleMatrix 2 2)
      parseTransform "scale(2,3)" `shouldBe` Right (scaleMatrix 2 3)
    it "parses matrix(a b c d e f)" $ do
      parseTransform "matrix(1 0 0 1 5 5)" `shouldBe` Right (Matrix 1 0 0 1 5 5)
    it "consolidates a list of transforms (first listed applies last)" $ do
      parseTransform "translate(10,20) scale(2)" `shouldBe` Right (translateMatrix 10 20 `multiplyMatrix` scaleMatrix 2 2)
    it "accepts comma and whitespace separators" $ do
      parseTransform "translate(10 20)scale(2)" `shouldBe` Right (translateMatrix 10 20 `multiplyMatrix` scaleMatrix 2 2)
    it "rejects rotate/skew (out of scope) with a clear error" $ do
      parseTransform "rotate(45)" `shouldSatisfy` isLeft
      parseTransform "skewX(10)" `shouldSatisfy` isLeft
    it "rejects garbage" $ do
      parseTransform "translate(10" `shouldSatisfy` isLeft
      parseTransform "foo(1)" `shouldSatisfy` isLeft
      parseTransform "matrix(1 2 3)" `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _ = False
