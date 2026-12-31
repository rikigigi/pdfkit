module FontSpec (spec) where


import qualified Data.ByteString as BS
import Test.Hspec

import PdfKit.Font
import PdfKit.Types

-- | Build a FontSize in tests (the smart constructor is validated).
fs :: Double -> FontSize
fs d = case mkFontSize d of
  Right f -> f
  Left e -> error (show e)

spec :: Spec
spec = describe "PdfKit.Font" $ do
  describe "baseFontName" $ do
    it "maps the base-14 fonts to their PDF names" $ do
      baseFontName Helvetica `shouldBe` "Helvetica"
      baseFontName HelveticaBold `shouldBe` "Helvetica-Bold"
      baseFontName Courier `shouldBe` "Courier"
  describe "encodeWinAnsi" $ do
    it "encodes plain ASCII unchanged" $ do
      encodeWinAnsi "Hello, World!" `shouldBe` Right "Hello, World!"
    it "encodes Italian accents as single WinAnsi bytes" $ do
      -- à è é ì ò ù are Latin-1 identities in cp1252
      encodeWinAnsi "àèéìòù" `shouldBe` Right (BS.pack [0xE0, 0xE8, 0xE9, 0xEC, 0xF2, 0xF9])
    it "encodes the Euro sign at 0x80 (cp1252 special)" $ do
      encodeWinAnsi "€" `shouldBe` Right (BS.pack [0x80])
    it "encodes curly quotes and the em dash (cp1252 specials)" $ do
      encodeWinAnsi "“x”–" `shouldBe` Right (BS.pack [0x93, 0x78, 0x94, 0x96])
    it "rejects characters WinAnsi cannot represent" $ do
      encodeWinAnsi "arrow → here" `shouldSatisfy` isLeft
    it "rejects CJK characters" $ do
      encodeWinAnsi "日本語" `shouldSatisfy` isLeft
    it "rejects control characters (newline must be handled by layout)" $ do
      encodeWinAnsi "a\nb" `shouldSatisfy` isLeft
  describe "charWidth" $ do
    it "Courier is monospace: every char is 600/1000 em" $ do
      map (charWidth Courier) [32, 65, 97, 0xE0, 0x80] `shouldBe` [600, 600, 600, 600, 600]
    it "Helvetica widths come from the Adobe AFM metrics" $ do
      charWidth Helvetica 32 `shouldBe` 278 -- space
      charWidth Helvetica 65 `shouldBe` 667 -- A
      charWidth Helvetica 97 `shouldBe` 556 -- a
      charWidth HelveticaBold 65 `shouldBe` 722 -- A bold
  describe "textWidth" $ do
    it "Courier at 10pt: 6pt per character" $ do
      textWidth Courier (fs 10) "abc" `shouldBe` Right 18.0
    it "Helvetica sums the per-char AFM widths scaled by the size" $ do
      -- "A" = 667/1000 em, at 10pt -> 6.67pt; space = 278 -> 2.78pt
      case textWidth Helvetica (fs 10) "A A" of
        Left e -> expectationFailure (show e)
        Right w -> abs (w - (6.67 + 2.78 + 6.67)) `shouldSatisfy` (< 1e-9)
    it "scales linearly with the font size" $ do
      textWidth Courier (fs 20) "ab" `shouldBe` Right 24.0
    it "fails on unrepresentable characters" $ do
      textWidth Helvetica (fs 10) "→" `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _ = False
