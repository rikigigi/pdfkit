module ImageSpec (spec) where

import Codec.Picture.Jpg (encodeJpegAtQuality)
import Codec.Picture.Png.Internal.Export (encodeDynamicPng)
import Codec.Picture.Types
  ( DynamicImage (..)
  , Image
  , Pixel8
  , PixelRGB8 (..)
  , PixelYCbCr8 (..)
  , generateImage
  )
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import PdfKit.Image
import PdfKit.Render
import PdfKit.Types

-- | A small RGB test image with position-dependent colors.
rgbImage :: Int -> Int -> Image PixelRGB8
rgbImage w h = generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 7) w h

-- | A small JPEG (3 components) generated in-memory.
jpegBytes :: Int -> Int -> ByteString
jpegBytes w h =
  BL.toStrict (encodeJpegAtQuality 90 (generateImage (\x y -> PixelYCbCr8 (fromIntegral x) (fromIntegral y) 128) w h))

-- | Hand-crafted minimal JPEG header with the given SOF component count
-- (parser-level fixture: jpegInfo only reads the header segments).
fakeJpeg :: Int -> ByteString
fakeJpeg comps =
  BS.pack $
    [0xFF, 0xD8, 0xFF, 0xC0] -- SOI, SOF0
      <> [0x00, fromIntegral (8 + 3 * comps)] -- segment length
      <> [0x08, 0x00, 0x10, 0x00, 0x20, fromIntegral comps] -- precision, height=16, width=32, comps
      <> concat (replicate comps [0x01, 0x11, 0x00]) -- component specs
      <> [0xFF, 0xD9] -- EOI

spec :: Spec
spec = describe "PdfKit.Image" $ do
  describe "jpegInfo" $ do
    it "parses the SOF of a real JPEG (width, height, components)" $ do
      jpegInfo (jpegBytes 40 30) `shouldBe` Right (JpegInfo 40 30 3)
    it "parses a hand-crafted grayscale SOF" $ do
      jpegInfo (fakeJpeg 1) `shouldBe` Right (JpegInfo 32 16 1)
    it "rejects non-JPEG bytes" $ do
      jpegInfo "this is not a jpeg" `shouldSatisfy` isLeft
    it "rejects a truncated JPEG" $ do
      jpegInfo (BS.take 6 (jpegBytes 40 30)) `shouldSatisfy` isLeft
    it "rejects a JPEG without a SOF before the scan" $ do
      jpegInfo (BS.pack [0xFF, 0xD8, 0xFF, 0xD9]) `shouldSatisfy` isLeft
  describe "mkJpegImage" $ do
    it "accepts RGB and grayscale JPEGs" $ do
      mkJpegImage (jpegBytes 40 30) `shouldSatisfy` isRight
      mkJpegImage (fakeJpeg 1) `shouldSatisfy` isRight
    it "rejects CMYK (4-component) JPEGs with a clear error" $ do
      mkJpegImage (fakeJpeg 4) `shouldBe` Left (UnsupportedJpegComponents 4)
  describe "mkPngImage" $ do
    it "decodes a PNG to raw RGB samples with the right dimensions" $ do
      let png = encodeDynamicPng (ImageRGB8 (rgbImage 5 4))
      case png of
        Left err -> expectationFailure err
        Right lbs -> do
          case mkPngImage (BL.toStrict lbs) of
            Left e -> expectationFailure (show e)
            Right (RgbData w h samples) -> do
              (w, h) `shouldBe` (5, 4)
              BS.length samples `shouldBe` 5 * 4 * 3
              -- pixel (x=2, y=1) is at byte offset (1*5+2)*3 = 21: R=2, G=1, B=7
              BS.index samples 21 `shouldBe` 2
              BS.index samples 22 `shouldBe` 1
              BS.index samples 23 `shouldBe` 7
            Right other -> expectationFailure ("unexpected image data: " ++ show other)
    it "converts non-RGB PNGs (grayscale) to RGB" $ do
      let gray = generateImage (\x _ -> fromIntegral x) 3 2 :: Image Pixel8
          png = encodeDynamicPng (ImageY8 gray)
      case png of
        Left err -> expectationFailure err
        Right lbs -> mkPngImage (BL.toStrict lbs) `shouldSatisfy` isRight
    it "rejects invalid PNG bytes with a clear error" $ do
      mkPngImage "not a png" `shouldSatisfy` isLeft
  describe "rendering image XObjects" $ do
    it "emits a DCTDecode passthrough object for JPEG and a FlateDecode object for PNG" $ do
      jpeg <- either (error . show) pure (mkJpegImage (jpegBytes 40 30))
      png <- case encodeDynamicPng (ImageRGB8 (rgbImage 5 4)) of
        Left err -> expectationFailure err >> pure (RgbData 0 0 "")
        Right lbs -> either (error . show) pure (mkPngImage (BL.toStrict lbs))
      let doc = Document
            ( Page
                [ ElementImage (ImagePlacement (Rect 50 100 40 30) jpeg)
                , ElementImage (ImagePlacement (Rect 50 200 5 4) png)
                ] :| []
            )
            Nothing
      case renderDocument doc of
        Left e -> expectationFailure (show e)
        Right bs -> do
          B8.isInfixOf "/Filter /DCTDecode" bs `shouldBe` True
          B8.isInfixOf "/Filter /FlateDecode" bs `shouldBe` True
          B8.isInfixOf "/Width 40" bs `shouldBe` True
          B8.isInfixOf "/Height 30" bs `shouldBe` True
          B8.isInfixOf "/ColorSpace /DeviceRGB" bs `shouldBe` True
          -- the JPEG bytes are passed through verbatim
          B8.isInfixOf (jpegBytes 40 30) bs `shouldBe` True
          -- placement: q w 0 0 h x y cm /ImN Do Q with flipped y
          B8.isInfixOf "q 40 0 0 30 50 711.89 cm /Im1 Do Q" bs `shouldBe` True
          B8.isInfixOf "q 5 0 0 4 50 637.89 cm /Im2 Do Q" bs `shouldBe` True
          -- the page resources declare both XObjects
          B8.isInfixOf "/XObject << /Im1 " bs `shouldBe` True
          B8.isInfixOf "/Im2 " bs `shouldBe` True
    it "uses DeviceGray for grayscale JPEGs" $ do
      jpeg <- either (error . show) pure (mkJpegImage (fakeJpeg 1))
      let doc = Document (Page [ElementImage (ImagePlacement (Rect 50 100 32 16) jpeg)] :| []) Nothing
      case renderDocument doc of
        Left e -> expectationFailure (show e)
        Right bs -> B8.isInfixOf "/ColorSpace /DeviceGray" bs `shouldBe` True
  where
    isLeft (Left _) = True
    isLeft _ = False
    isRight (Right _) = True
    isRight _ = False
