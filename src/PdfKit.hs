-- | pdfkit — a minimal hand-rolled PDF writer.
--
-- FACADE module: this is the public API of the library; the
-- implementation lives in the "PdfKit.*" submodules. Depend on this
-- module only.
--
-- The model is typed: a 'Document' is a non-empty list of A4
-- 'Page's of 'Element's, rendered to PDF 1.4 bytes by
-- 'renderDocument'. Validation happens at the boundaries with 'Either'
-- ('mkFontSize', 'mkJpegImage', 'mkPngImage', 'mkTable', the SVG
-- parsers); the core works on typed values only. Page coordinates are
-- PDF points with the origin at the TOP-LEFT corner, y growing down
-- (the renderer flips y to the PDF bottom-left origin).
--
-- Supported subset (see README.md for the full list): A4 pages; base-14
-- fonts Helvetica/Helvetica-Bold/Courier with WinAnsiEncoding (Italian
-- accents included; no TTF embedding); lines, rects, paths; text with
-- width measurement; JPEG passthrough (DCTDecode) and PNG via
-- JuicyPixels (FlateDecode); a minimal SVG-subset renderer for vector
-- logos; invoice-style layout helpers (ported from a Go reference implementation).
module PdfKit
  ( -- * Document model
    Document (..)
  , Page (..)
  , Element (..)
  , Point (..)
  , Rect (..)
  , TextStyle (..)
  , Stroke (..)
  , RectShape (..)
  , PathShape (..)
  , PathCommand (..)
  , ImagePlacement (..)
  , a4Width
  , a4Height
    -- * Fonts, sizes and colors
  , Font (..)
  , FontSize
  , mkFontSize
  , unFontSize
  , Color (..)
  , black
  , white
    -- * Rendering and errors
  , renderDocument
  , PdfError (..)
  , renderPdfError
    -- * Text encoding and measurement
  , baseFontName
  , encodeWinAnsi
  , charWidth
  , textWidth
    -- * Images (validated at the boundary)
  , ImageData
  , JpegInfo (..)
  , mkJpegImage
  , mkPngImage
  , jpegInfo
    -- * SVG subset (vector logos)
  , svgElements
  , svgLogo
    -- * Layout helpers
  , wrapText
  , wrappedText
  , textBox
  , textBoxHeight
  , sideBySide
  , Table
  , mkTable
  , TableStyle (..)
  , renderTable
  ) where

import PdfKit.Font (baseFontName, charWidth, encodeWinAnsi, textWidth)
import PdfKit.Image (jpegInfo, mkJpegImage, mkPngImage)
import PdfKit.Layout
  ( Table
  , TableStyle (..)
  , mkTable
  , renderTable
  , sideBySide
  , textBox
  , textBoxHeight
  , wrapText
  , wrappedText
  )
import PdfKit.Render (renderDocument)
import PdfKit.Svg (svgElements, svgLogo)
import PdfKit.Types
  ( Color (..)
  , Document (..)
  , Element (..)
  , Font (..)
  , FontSize
  , ImageData
  , ImagePlacement (..)
  , JpegInfo (..)
  , Page (..)
  , PathCommand (..)
  , PathShape (..)
  , PdfError (..)
  , Point (..)
  , Rect (..)
  , RectShape (..)
  , Stroke (..)
  , TextStyle (..)
  , a4Height
  , a4Width
  , black
  , mkFontSize
  , renderPdfError
  , unFontSize
  , white
  )
