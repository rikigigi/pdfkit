# pdfkit

A minimal, hand-rolled PDF writer for Haskell. It renders a typed
`Document` / `Page` / `Element` model to PDF 1.4 bytes with no heavy PDF
dependency: the writer itself is a few hundred lines over `bytestring`, with
`JuicyPixels` for PNG decoding and `xml-conduit` for a small SVG subset.

## Features

- **Typed model first.** A `Document` is a non-empty list of A4 `Page`s of
  `Element`s, rendered to PDF 1.4 bytes by `renderDocument`. Illegal states
  are unrepresentable (`NonEmpty` pages, `Word8` color components, validated
  `FontSize`); validation happens at the boundaries with `Either`
  (`mkFontSize`, `mkJpegImage`, `mkPngImage`, `mkTable`, the SVG parsers) and
  the core works on typed values only.
- **Coordinates.** PDF points (1/72 inch), origin at the **top-left** corner
  of the page, y growing **down**. The renderer flips y to the PDF bottom-left
  origin. A4 = `a4Width` x `a4Height` = 595.28 x 841.89 pt.
- **Depend on the facade.** `import PdfKit` only; the implementation lives in
  the `PdfKit.*` submodules.

### Supported subset

| Feature | Support |
| --- | --- |
| Pages | A4 only, PDF 1.4, xref table + trailer, optional Info `/Title` |
| Fonts | base-14 `Helvetica`, `HelveticaBold`, `Courier` with `/WinAnsiEncoding` — covers Italian accents (à è é ì ò ù), the Euro sign, curly quotes, em dash. **No TTF embedding** (base-14 Courier reproduces the monospace look) |
| Text | placement at a baseline point + width measurement (`textWidth`) from the Adobe AFM metrics (generated tables, see below) |
| Shapes | stroked lines, stroked/filled rects, stroked/filled paths (move/line/cubic-curve/close, nonzero or even-odd fill rule) |
| Images | JPEG passthrough (`/DCTDecode`, gray and RGB; CMYK rejected with a clear error) and PNG via JuicyPixels (decoded to raw RGB, `/FlateDecode`) |
| SVG | minimal subset renderer for vector logos (see below) |
| Layout | wrapped text, text boxes, side-by-side sections, lines table with totals row |

### Known limitations (deliberate)

- PNG alpha channels are **dropped** (`convertRGB8`): no SMask transparency.
  Logos needing transparency should be SVG.
- Content streams are uncompressed; no encryption, no TTF embedding, no PDF/A.
- JPEGs with component counts other than 1 (gray) and 3 (RGB) are rejected.

## Requirements and build

Built with [Stack](https://haskellstack.org). The included `stack.yaml` pins
the Stackage snapshot (GHC 9.12) and the extra-deps for a reproducible build.

```bash
stack build    # library; compiles with zero warnings (-Werror is on)
stack test     # hspec suite in test/
```

Haskell dependencies: `base`, `bytestring`, `text`, `containers`,
`JuicyPixels`, `vector`, `zlib`, `xml-conduit` (plus `hspec`, `process` and
`directory` for the tests).

## Usage

Import the facade module `PdfKit`, build a `Document`, and render it:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty (..))
import PdfKit

main :: IO ()
main = do
  size <- either (fail . show) pure (mkFontSize 12)
  let
    header = ElementText (TextStyle HelveticaBold size black) (Point 50 80) "Hello, pdfkit"
    rule   = ElementLine (Stroke black 0.5) (Point 50 95) (Point 545 95)
    doc    = Document (Page [header, rule] :| []) (Just "Hello")
  case renderDocument doc of
    Left err    -> print err
    Right bytes -> BS.writeFile "hello.pdf" bytes
```

`renderDocument :: Document -> Either PdfError ByteString` returns the PDF
bytes or a `PdfError` (render it with `renderPdfError`). Images are validated
at the boundary with `mkJpegImage` / `mkPngImage`, and SVG logos with
`svgElements` / `svgLogo`. See the haddocks of `PdfKit` and the `PdfKit.*`
submodules for the full API, and `test/` for more examples.

## The SVG subset

Parsed with `xml-conduit`. Supported: `<path>` (M/m, L/l, C/c, Z/z, absolute
and relative, with implicit repetition), `<rect>`, `<circle>`, `<polygon>`,
`<g>` groups, solid `fill`/`stroke` colors (`#rgb`, `#rrggbb`, `rgb(...)`,
basic named colors, `none`/`transparent`) with inheritance through groups,
`stroke-width`, `fill-rule` (nonzero/evenodd), the `style` attribute for those
same properties, and `transform` (translate, scale, matrix).

Everything else **fails with a clear `SvgUnsupported` error** (never silently
misrendered): gradients, patterns, clips, masks, filters, SVG `<text>`,
`<image>`, nested `<svg>`, `<use>`, `<defs>` content is validated but not
rendered, `ellipse`/`line`/`polyline`, rotate/skew transforms, path commands
other than M/L/C/Z, `url(#...)` paint references, opacity and other
rendering-affecting attributes, non-px length units, and unknown elements or
style properties.

`svgElements` renders in SVG user units (1 unit = 1 pt, y down, matching the
page coordinates); `svgLogo targetRect` scales an SVG into a page rectangle
(aspect ratio preserved, centered) using the `viewBox` or `width`/`height`.

## Layout helpers

`wrapText`, `wrappedText`, `textBox`, `textBoxHeight`, `sideBySide`, and
`mkTable` / `renderTable` build invoice-style layouts: word-wrapped text, text
boxes, side-by-side sections, and a lines table with a header row and an
optional totals row. The layout logic follows a Go reference implementation
(the layout only, not its PDF dependency), and wrapping uses the real base-14
font metrics rather than character-count estimates. Helpers return the
elements they produced plus the y just below the last line, so sections stack
by threading y; y coordinates are baselines.

## Font metrics (generated file)

`src/PdfKit/Font/WinAnsi.hs` is **generated** by `tools/generate_winansi.py`
from authoritative sources — no hand-typed numbers:

- the WinAnsi byte <-> char mapping from Python's `cp1252` codec;
- char -> Adobe glyph name from fontTools' Adobe Glyph List;
- glyph widths from the Adobe core-14 AFM files bundled with matplotlib
  (`mpl-data/fonts/pdfcorefonts`), joined by glyph **name** (the AFM `C` codes
  are AdobeStandardEncoding, not WinAnsi).

Re-run it with `python3 tools/generate_winansi.py` from the package root
(requires `fontTools` and `matplotlib`). The AFM directory is auto-detected
from matplotlib's data path; override it with the `PDFKIT_AFM_DIR`
environment variable if needed.

## Tests

`stack test` runs the hspec suite in `test/`: the typed model, WinAnsi
encoding and AFM widths, PDF structure (a strict independent xref/trailer
parser), content-stream operators, JPEG/PNG image objects, the SVG subset
(including every unsupported-feature error), and the layout helpers. When
`qpdf`, `pdfinfo` and `pdftotext` are available on the machine, an end-to-end
acceptance test also validates a generated one-page PDF (text + rect + JPEG +
PNG + an SVG logo) with the real tools; otherwise those checks are skipped.

## Dependencies and acknowledgments

- Haskell libraries: `JuicyPixels` (PNG decoding), `xml-conduit` (SVG
  parsing), `zlib` (FlateDecode), `vector`, `containers`, `bytestring`,
  `text`.
- The generated WinAnsi width tables derive from the **Adobe core-14 AFM font
  metrics** (bundled with matplotlib) and the **Adobe Glyph List** (via
  fontTools).
- The layout helpers follow a Go reference implementation (layout only).

No third-party source files are vendored in this repository.

## License

MIT — see [LICENSE](LICENSE). Copyright (c) 2026 Riccardo Bertossa.
