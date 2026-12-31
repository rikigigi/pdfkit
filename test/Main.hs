module Main (main) where

import Test.Hspec
import qualified FontSpec
import qualified ImageSpec
import qualified LayoutSpec
import qualified RenderSpec
import qualified SvgMatrixSpec
import qualified SvgPaintSpec
import qualified SvgPathDataSpec
import qualified SvgSpec
import qualified TypesSpec
import qualified ValidateSpec

main :: IO ()
main = hspec $ do
  TypesSpec.spec
  FontSpec.spec
  RenderSpec.spec
  ImageSpec.spec
  LayoutSpec.spec
  SvgMatrixSpec.spec
  SvgPathDataSpec.spec
  SvgPaintSpec.spec
  SvgSpec.spec
  ValidateSpec.spec
