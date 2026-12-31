-- | Image XObject data at the boundary: JPEG passthrough
-- (DCTDecode, header parsed from the SOF marker) and PNG decoded to raw
-- RGB samples via JuicyPixels (FlateDecode at render time).
--
-- Validation happens here, at the edge: 'mkJpegImage' and 'mkPngImage'
-- return 'Either' and only validated 'ImageData' reaches the renderer.
module PdfKit.Image
  ( mkJpegImage
  , mkPngImage
  , jpegInfo
  ) where

import Codec.Picture (convertRGB8)
import Codec.Picture.Png (decodePng)
import Codec.Picture.Types (imageData, imageHeight, imageWidth)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Vector.Storable as VS

import PdfKit.Types

-- | Validate and wrap raw JPEG file bytes for a DCTDecode passthrough.
-- Only 1-component (DeviceGray) and 3-component (DeviceRGB) JPEGs are
-- supported; anything else fails with 'UnsupportedJpegComponents'.
mkJpegImage :: ByteString -> Either PdfError ImageData
mkJpegImage bytes = do
  info <- jpegInfo bytes
  case jpegComponents info of
    1 -> Right (JpegData bytes info)
    3 -> Right (JpegData bytes info)
    n -> Left (UnsupportedJpegComponents n)

-- | Decode PNG bytes (via JuicyPixels) to raw RGB samples for a
-- FlateDecode image XObject. Any JuicyPixels-decodable pixel format is
-- converted with 'convertRGB8'; the alpha channel is dropped (documented
-- limitation: no SMask transparency).
mkPngImage :: ByteString -> Either PdfError ImageData
mkPngImage bytes = case decodePng bytes of
  Left err -> Left (InvalidPng (T.pack err))
  Right dyn ->
    let img = convertRGB8 dyn
        w = imageWidth img
        h = imageHeight img
        samples = BS.pack (VS.toList (imageData img))
    in if w <= 0 || h <= 0
        then Left (InvalidPng "non-positive dimensions")
        else
          if BS.length samples /= w * h * 3
            then Left (InvalidPng "unexpected RGB sample count")
            else Right (RgbData w h samples)

-- | Parse the JPEG header segments up to the SOF marker and return the
-- facts the PDF image dictionary needs (width, height, components).
jpegInfo :: ByteString -> Either PdfError JpegInfo
jpegInfo bs = do
  if BS.length bs < 4 || BS.take 2 bs /= BS.pack [0xFF, 0xD8]
    then Left (InvalidJpeg "missing SOI marker")
    else Right ()
  go 2
  where
    len = BS.length bs
    byte p = BS.index bs p
    -- big-endian 16-bit at p
    be16 p = fromIntegral (byte p) * 256 + fromIntegral (byte (p + 1))
    go pos
      | pos + 1 >= len = Left (InvalidJpeg "no SOF marker found")
      | byte pos /= 0xFF = Left (InvalidJpeg ("expected a marker at offset " <> T.pack (show pos)))
      | otherwise = case byte (pos + 1) of
          0xFF -> go (pos + 1) -- fill byte
          0xD8 -> go (pos + 2) -- SOI (unexpected here, but harmless)
          0xD9 -> Left (InvalidJpeg "EOI before any SOF marker")
          0xDA -> Left (InvalidJpeg "SOS before any SOF marker")
          0x00 -> Left (InvalidJpeg "stuffed byte outside scan data")
          0x01 -> go (pos + 2) -- TEM: standalone, no length
          m
            | m >= 0xD0 && m <= 0xD7 -> go (pos + 2) -- RSTn: standalone
            | isSof m -> parseSof (pos + 2)
            | otherwise -> skipSegment (pos + 2)
    isSof m =
      (m >= 0xC0 && m <= 0xC3)
        || (m >= 0xC5 && m <= 0xC7)
        || (m >= 0xC9 && m <= 0xCB)
        || (m >= 0xCD && m <= 0xCF)
    -- p points at the 2-byte segment length (which includes itself)
    skipSegment p = do
      segLen <- segmentLength p
      go (p + segLen)
    segmentLength p
      | p + 2 > len = Left (InvalidJpeg "truncated segment length")
      | otherwise =
          let l = be16 p
          in if l < 2 then Left (InvalidJpeg "invalid segment length") else Right l
    parseSof p = do
      segLen <- segmentLength p
      if p + segLen > len
        then Left (InvalidJpeg "truncated SOF segment")
        else Right ()
      let d = p + 2 -- precision byte, then height, width, components
      if d + 6 > len
        then Left (InvalidJpeg "truncated SOF data")
        else Right ()
      let height = be16 (d + 1)
          width = be16 (d + 3)
          comps = fromIntegral (byte (d + 5))
      if width <= 0 || height <= 0
        then Left (InvalidJpeg "non-positive image dimensions")
        else Right (JpegInfo width height comps)
