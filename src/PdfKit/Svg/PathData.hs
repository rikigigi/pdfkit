-- | Parser for the SVG path @d@ attribute, limited to the supported
-- subset: M/m (moveto), L/l (lineto), C/c (cubic curveto), Z/z
-- (closepath), with implicit repetition (extra pairs after M are
-- implicit L, extra segments after C are implicit C). Any other command
-- (H, V, S, Q, T, A, ...) fails with a clear 'SvgUnsupported' error.
module PdfKit.Svg.PathData
  ( parsePathData
  ) where

import Control.Monad (foldM)
import Data.Char (isAlpha, isDigit, toUpper)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import PdfKit.Types

data Token = TCmd Char | TNum Double
  deriving (Eq, Show)

-- | Parse path data into page-coordinate path commands.
parsePathData :: Text -> Either PdfError [PathCommand]
parsePathData t = do
  tokens <- tokenize t
  if null tokens
    then Left (SvgParseError "empty path data")
    else Right ()
  groups <- groupTokens tokens
  interpret groups

-- | Split the input into command/number tokens. Numbers may be
-- separated by commas, whitespace or a sign ("M-10-20"); a second dot
-- starts a new number ("30.5.5" = 30.5, 0.5).
tokenize :: Text -> Either PdfError [Token]
tokenize t = go (T.unpack t)
  where
    go [] = Right []
    go (c : cs)
      | c `elem` (" \t\n\r," :: String) = go cs
      | isAlpha c = do
          rest <- go cs
          pure (TCmd c : rest)
      | otherwise = do
          (d, rest) <- number (c : cs)
          rest' <- go rest
          pure (TNum d : rest')
    number s = do
      let (sign, rest1) = case s of
            ('-' : r) -> ("-", r)
            ('+' : r) -> ("", r)
            _ -> ("", s)
          (intPart, rest2) = span isDigit rest1
          (dotPart, rest3) = case rest2 of
            ('.' : r) -> let (frac, rest') = span isDigit r in ('.' : frac, rest')
            _ -> ("", rest2)
      if null intPart && null dotPart
        then Left (SvgParseError ("expected a number in path data near: " <> T.pack (take 10 s)))
        else Right ()
      let (expPart, rest4) = case rest3 of
            (e : r) | e == 'e' || e == 'E' ->
              let (esign, r2) = case r of
                    ('-' : r') -> ("-", r')
                    ('+' : r') -> ("", r')
                    _ -> ("", r)
                  (edigits, rest') = span isDigit r2
              in if null edigits
                  then ("", rest3) -- not an exponent: leave the 'e' for the tokenizer
                  else ("e" <> esign <> edigits, rest')
            _ -> ("", rest3)
          reconstructed =
            sign
              <> (if null intPart then "0" else intPart)
              <> (if null dotPart then "" else if dotPart == "." then ".0" else dotPart)
              <> expPart
      case readMaybe reconstructed of
        Just d -> Right (d, rest4)
        Nothing -> Left (SvgParseError ("bad number in path data: " <> T.pack reconstructed))

-- | Group tokens into (command, parameters) chunks and validate the
-- command letters.
groupTokens :: [Token] -> Either PdfError [(Char, [Double])]
groupTokens tokens = go tokens []
  where
    go [] acc = Right (reverse acc)
    go (TCmd c : rest) acc
      | c `elem` ("MmLlCcZz" :: String) = spanNums rest (c, []) acc
      | otherwise =
          Left
            ( SvgUnsupported
                ( "path command '" <> T.singleton c <> "' is not supported; supported commands: M, L, C, Z (absolute and relative)"
                )
            )
    go (TNum _ : _) _ = Left (SvgParseError "path data must start with a command letter")
    spanNums [] (c, params) acc = go [] ((c, reverse params) : acc)
    spanNums (TCmd c' : rest) (c, params) acc = go (TCmd c' : rest) ((c, reverse params) : acc)
    spanNums (TNum d : rest) (c, params) acc = spanNums rest (c, d : params) acc

-- | Interpret the command groups, tracking the current point and the
-- subpath start (for relative commands and Z).
interpret :: [(Char, [Double])] -> Either PdfError [PathCommand]
interpret groups = do
  (cmds, _, _) <- foldM step ([], Point 0 0, Point 0 0) groups
  pure cmds
  where
    step (acc, cur, start) (c, params) = case toUpper c of
      'M' -> do
        ps <- requirePairs c params
        case ps of
          [] -> Left (SvgParseError "M requires at least one coordinate pair")
          (p : ps') -> do
            let first = rel c cur p
                (lineCmds, endCur) = foldLines c first ps'
            Right (acc ++ [MoveTo first] ++ lineCmds, endCur, first)
      'L' -> do
        ps <- requirePairs c params
        let (lineCmds, endCur) = foldLines c cur ps
        Right (acc ++ lineCmds, endCur, start)
      'C' -> do
        segs <- requireChunks c 6 params
        let (curveCmds, endCur) = foldCurves c cur segs
        Right (acc ++ curveCmds, endCur, start)
      'Z' ->
        if null params
          then Right (acc ++ [ClosePath], start, start)
          else Left (SvgParseError "Z takes no parameters")
      _ -> Left (SvgParseError ("unexpected command: " <> T.singleton c))
    isRel c = c `elem` ("mlc" :: String)
    rel c cur (Point x y)
      | isRel c = Point (pointX cur + x) (pointY cur + y)
      | otherwise = Point x y
    foldLines c cur0 ps = foldl (\(acc2, cur2) p -> let p' = rel c cur2 p in (acc2 ++ [LineTo p'], p')) ([], cur0) ps
    foldCurves c cur0 segs = foldl step1 ([], cur0) segs
      where
        step1 (acc2, cur2) [x1, y1, x2, y2, x, y] =
          let c1 = rel c cur2 (Point x1 y1)
              c2 = rel c cur2 (Point x2 y2)
              end = rel c cur2 (Point x y)
          in (acc2 ++ [CurveTo c1 c2 end], end)
        step1 (acc2, cur2) _ = (acc2, cur2) -- unreachable: requireChunks validated
    requirePairs c params
      | null params = Right []
      | odd (length params) = Left (SvgParseError ("command " <> T.singleton c <> " expects coordinate pairs, got " <> T.pack (show (length params)) <> " parameters"))
      | otherwise = Right (pairUp params)
    pairUp [] = []
    pairUp (x : y : rest) = Point x y : pairUp rest
    pairUp _ = [] -- unreachable: even count validated
    requireChunks c n params
      | null params = Left (SvgParseError ("command " <> T.singleton c <> " expects at least one group of " <> T.pack (show n) <> " parameters"))
      | length params `mod` n /= 0 = Left (SvgParseError ("command " <> T.singleton c <> " expects groups of " <> T.pack (show n) <> " parameters, got " <> T.pack (show (length params))))
      | otherwise = Right (chunks n params)
    chunks n xs = [take n (drop (n * i) xs) | i <- [0 .. length xs `div` n - 1]]
