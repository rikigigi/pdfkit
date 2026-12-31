module ValidateSpec (spec) where

import Codec.Picture.Jpg (encodeJpegAtQuality)
import Codec.Picture.Png.Internal.Export (encodeDynamicPng)
import Codec.Picture.Types
  ( DynamicImage (..)
  , PixelRGB8 (..)
  , PixelYCbCr8 (..)
  , generateImage
  )
import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import System.Directory (findExecutable, removeFile)
import System.Exit (ExitCode (..))
import System.IO (hClose, openTempFile)
import System.Process (readProcessWithExitCode)
import Test.Hspec

import PdfKit.Image
import PdfKit.Layout
import PdfKit.Render
import PdfKit.Svg
import PdfKit.Types

fs :: Double -> FontSize
fs d = case mkFontSize d of
  Right f -> f
  Left e -> error (show e)

-- | The acceptance-test document: one A4 page with text
-- (including WinAnsi accents), a rect, a line, a JPEG, a PNG and an
-- SVG-subset logo.
acceptanceDocument :: IO Document
acceptanceDocument = do
  let jpegBytes = BL.toStrict (encodeJpegAtQuality 90 (generateImage (\x y -> PixelYCbCr8 (fromIntegral x) (fromIntegral y) 128) 40 30))
      pngBytes = case encodeDynamicPng (ImageRGB8 (generateImage (\x y -> PixelRGB8 (fromIntegral x) (fromIntegral y) 7) 8 8)) of
        Left err -> error err
        Right lbs -> BL.toStrict lbs
  jpeg <- either (error . show) pure (mkJpegImage jpegBytes)
  png <- either (error . show) pure (mkPngImage pngBytes)
  logo <- either (error . show) pure (svgLogo (Rect 420 60 120 120) logoSvg)
  let (layoutEls, _) = either (error . show) id (wrappedText (TextStyle Courier (fs 10) black) 12 (Point 50 260) 400 "Ragione Sociale: Esempio SRL — Partita IVA: 00000000000 — Caffè àèéìòù")
  pure
    ( Document
        ( Page
            ([ ElementText (TextStyle HelveticaBold (fs 16) black) (Point 50 80) "FATTURA ELETTRONICA"
             , ElementText (TextStyle Courier (fs 10) black) (Point 50 110) "Numero: 42 — data: 2026-12-14 — totale: 1.234,56 EUR"
             , ElementRect (RectShape (Rect 50 130 200 80) (Just (Color 240 240 240)) (Just (Stroke black 0.5)))
             , ElementLine (Stroke black 0.3) (Point 50 220) (Point 545 220)
             , ElementImage (ImagePlacement (Rect 50 240 40 30) jpeg)
             , ElementImage (ImagePlacement (Rect 100 240 32 32) png)
             ]
              ++ layoutEls
              ++ logo
            )
              :| []
        )
        (Just "Fattura di prova")
    )

-- | A logo exercising the whole supported SVG subset: rect, circle,
-- path (M/L/Z), polygon, group transform, solid fills.
logoSvg :: BS.ByteString
logoSvg =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 100 100\">\
  \<rect x=\"10\" y=\"10\" width=\"80\" height=\"80\" fill=\"#1a3a5a\"/>\
  \<circle cx=\"50\" cy=\"50\" r=\"25\" fill=\"#ffffff\"/>\
  \<g transform=\"translate(5,5)\">\
  \<path d=\"M 20 80 L 50 20 L 80 80 Z\" fill=\"#cc0000\"/>\
  \<polygon points=\"30,30 70,30 50,70\" fill=\"#00aa00\"/>\
  \</g>\
  \</svg>"

-- | Run an action with the tool's executable path and the PDF file if
-- the tool is available on this machine; otherwise skip silently (the
-- structural tests cover the format).
withTool :: String -> (FilePath -> FilePath -> IO ()) -> FilePath -> IO ()
withTool name action fp = do
  found <- findExecutable name
  case found of
    Nothing -> pure ()
    Just exe -> action exe fp

runTool :: FilePath -> [String] -> IO (ExitCode, String, String)
runTool exe args = readProcessWithExitCode exe args ""

spec :: Spec
spec = describe "PdfKit validation with real PDF tools" $ do
  it "a one-page PDF with text + rect + JPEG + PNG + SVG logo opens in qpdf/pdfinfo/pdftotext" $ do
    doc <- acceptanceDocument
    bytes <- case renderDocument doc of
      Left e -> expectationFailure (show e) >> pure BS.empty
      Right b -> pure b
    bracket
      (do (fp, h) <- openTempFile "/tmp" "pdfkit-acceptance.pdf"; hClose h; BS.writeFile fp bytes; pure fp)
      removeFile
      ( \fp -> do
          withTool "qpdf" (\exe fp' -> do
            -- exit 0 means no errors and no warnings; 2 = errors, 3 = warnings
            (code, _, _) <- runTool exe ["--check", fp']
            code `shouldBe` ExitSuccess) fp
          withTool "pdfinfo" (\exe fp' -> do
            (code, out, _) <- runTool exe [fp']
            code `shouldBe` ExitSuccess
            -- pdfinfo pads its columns: check the words of the Pages line
            let pagesLine = filter ("Pages:" `isPrefixOf`) (lines out)
            map words pagesLine `shouldBe` [["Pages:", "1"]]
            out `shouldContain` "595.28 x 841.89") fp
          withTool "pdftotext" (\exe fp' -> do
            (code, out, _) <- runTool exe [fp', "-"]
            code `shouldBe` ExitSuccess
            out `shouldContain` "FATTURA ELETTRONICA"
            out `shouldContain` "Numero: 42"
            -- the WinAnsi accents round-trip back to UTF-8
            out `shouldContain` "Caffè") fp
      )
  it "a multi-page document with a table passes qpdf --check" $ do
    tbl <- either (error . show) pure (mkTable [0.1, 0.6, 0.3] ["N", "Descrizione", "Totale"] [["1", "alpha", "10,00"], ["2", "beta", "20,00"]] (Just ["", "Totale", "30,00"]))
    let ts = TableStyle (TextStyle Courier (fs 10) black) (TextStyle HelveticaBold (fs 10) black) 12 0.3
        (tableEls, _) = either (error . show) id (renderTable ts (Point 50 100) 500 tbl)
        page n = Page (ElementText (TextStyle Helvetica (fs 12) black) (Point 50 60) ("Page " <> n) : tableEls)
        doc = Document (page "1" :| [page "2", page "3"]) Nothing
    bytes <- case renderDocument doc of
      Left e -> expectationFailure (show e) >> pure BS.empty
      Right b -> pure b
    bracket
      (do (fp, h) <- openTempFile "/tmp" "pdfkit-multipage.pdf"; hClose h; BS.writeFile fp bytes; pure fp)
      removeFile
      ( \fp ->
          withTool "qpdf" (\exe fp' -> do
            (code, _, _) <- runTool exe ["--check", fp']
            code `shouldBe` ExitSuccess) fp
      )
