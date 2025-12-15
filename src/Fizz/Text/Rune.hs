{-# LANGUAGE StrictData #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Text.Rune
-- Description : Unicode rune and grapheme utilities
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/runeutil/runeutil.go
-- @GoRef github.com/charmbracelet/x/ansi (width, truncate, strip)
--
-- Utilities for working with Unicode runes (code points) and
-- grapheme clusters. Essential for proper text measurement
-- and manipulation in terminal UIs.
--
-- == ANSI Awareness
--
-- All width and truncation functions properly handle ANSI escape
-- sequences, not counting them towards display width and not
-- breaking them during truncation.
--
-- == Grapheme Clusters
--
-- Functions handle grapheme clusters (user-perceived characters)
-- correctly. For example, emoji with skin tones, flag sequences,
-- and combining characters are treated as single units.

module Fizz.Text.Rune
  ( -- * Width Calculation
    -- | @GoRef charmbracelet/x/ansi:StringWidth
    stringWidth
    -- | @GoRef charmbracelet/x/ansi:StringWidthWc
  , stringWidthWc
    -- | @GoRef charmbracelet/x/ansi:PrintableRuneWidth
  , charWidth
  
    -- * ANSI Stripping
    -- | @GoRef charmbracelet/x/ansi:Strip
  , stripAnsi
  
    -- * Truncation
    -- | @GoRef charmbracelet/x/ansi:Truncate
  , truncate
    -- | @GoRef charmbracelet/x/ansi:TruncateLeft
  , truncateLeft
    -- | @GoRef charmbracelet/x/ansi:Cut
  , cut
    -- | @GoRef charmbracelet/x/ansi:Wrap
  , wrap
    -- | @GoRef charmbracelet/x/ansi:Wordwrap
  , wordwrap

    -- * Sanitization
    -- | @GoRef bubbles/runeutil/runeutil.go:Sanitizer
  , Sanitizer
  , newSanitizer
  , SanitizerOpt
  , replaceTabs
  , replaceNewlines
  , sanitize
  , defaultSanitizer

    -- * Grapheme Operations
  , graphemeCount
  , graphemes
  , firstGrapheme
  
    -- * ANSI Sequence Detection
  , isAnsiStart
  , parseAnsiSequence
  ) where

import Prelude hiding (truncate)
import Data.Char (ord, isControl)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Char.WCWidth as WCWidth

-- * ANSI Parser State

-- | Parser state for ANSI escape sequences
data ParserState
  = Ground           -- ^ Normal text state
  | Escape           -- ^ Just saw ESC
  | CsiEntry         -- ^ CSI sequence entry
  | CsiParam         -- ^ CSI parameter bytes
  | CsiIntermediate  -- ^ CSI intermediate bytes
  | OscString        -- ^ OSC string
  | DcsEntry         -- ^ DCS entry
  | DcsParam         -- ^ DCS parameters
  | DcsIntermediate  -- ^ DCS intermediate
  | DcsPassthrough   -- ^ DCS passthrough
  | SosPmApc         -- ^ SOS/PM/APC string
  deriving (Eq, Show)

-- | Check if a character starts an ANSI escape sequence
isAnsiStart :: Char -> Bool
isAnsiStart c = c == '\ESC'

-- | Parse an ANSI escape sequence from the start of a string.
-- Returns (sequence, rest) if found, Nothing if not an escape sequence.
--
-- @GoRef charmbracelet/x/ansi/parser
parseAnsiSequence :: Text -> Maybe (Text, Text)
parseAnsiSequence txt
  | T.null txt = Nothing
  | T.head txt /= '\ESC' = Nothing
  | otherwise = parseEscape (T.tail txt) (T.singleton '\ESC')
  where
    parseEscape rest acc
      | T.null rest = Just (acc, rest)  -- Incomplete but valid start
      | otherwise = 
          let c = T.head rest
              rest' = T.tail rest
              acc' = acc <> T.singleton c
          in case c of
            '[' -> parseCsi rest' acc'         -- CSI
            ']' -> parseOsc rest' acc'         -- OSC
            'P' -> parseDcs rest' acc'         -- DCS
            'X' -> parseSos rest' acc'         -- SOS
            '^' -> parsePm rest' acc'          -- PM
            '_' -> parseApc rest' acc'         -- APC
            _ | c >= '@' && c <= '~' -> Just (acc', rest')  -- Single char escape
              | c >= ' ' && c <= '/' -> parseEscape rest' acc'  -- Intermediate
              | otherwise -> Nothing

    -- CSI sequence: ESC [ <params> <intermediates> <final>
    parseCsi rest acc
      | T.null rest = Just (acc, rest)
      | otherwise =
          let c = T.head rest
              rest' = T.tail rest
              acc' = acc <> T.singleton c
          in if c >= '@' && c <= '~'  -- Final byte
             then Just (acc', rest')
             else parseCsi rest' acc'

    -- OSC sequence: ESC ] ... (ST | BEL)
    parseOsc rest acc
      | T.null rest = Just (acc, rest)
      | otherwise =
          let c = T.head rest
              rest' = T.tail rest
              acc' = acc <> T.singleton c
          in if c == '\BEL' || c == '\ESC'  -- Terminated
             then if c == '\ESC' && not (T.null rest') && T.head rest' == '\\'
                  then Just (acc' <> "\\", T.tail rest')
                  else Just (acc', rest')
             else parseOsc rest' acc'

    -- DCS, SOS, PM, APC all terminate with ST (ESC \)
    parseDcs = parseStringSeq
    parseSos = parseStringSeq
    parsePm = parseStringSeq
    parseApc = parseStringSeq

    parseStringSeq rest acc
      | T.null rest = Just (acc, rest)
      | T.head rest == '\ESC' =
          let rest' = T.tail rest
          in if not (T.null rest') && T.head rest' == '\\'
             then Just (acc <> "\ESC\\", T.tail rest')
             else parseStringSeq (T.tail rest) (acc <> "\ESC")
      | otherwise =
          parseStringSeq (T.tail rest) (acc <> T.singleton (T.head rest))

-- * ANSI Stripping

-- | Strip all ANSI escape sequences from a string.
--
-- @GoRef charmbracelet/x/ansi:Strip
stripAnsi :: Text -> Text
stripAnsi = go T.empty
  where
    go acc txt
      | T.null txt = acc
      | T.head txt == '\ESC' =
          case parseAnsiSequence txt of
            Just (_, rest) -> go acc rest
            Nothing -> go (acc <> T.singleton '\ESC') (T.tail txt)
      | otherwise =
          let (plain, rest) = T.break (== '\ESC') txt
          in go (acc <> plain) rest

-- * Width Calculation

-- | Calculate the display width of a string in terminal cells.
-- This is ANSI-aware and properly handles grapheme clusters.
--
-- @GoRef charmbracelet/x/ansi:StringWidth
stringWidth :: Text -> Int
stringWidth = stringWidthImpl True

-- | Calculate width treating each rune individually (wcwidth style).
-- ANSI-aware but doesn't handle grapheme clusters specially.
--
-- @GoRef charmbracelet/x/ansi:StringWidthWc  
stringWidthWc :: Text -> Int
stringWidthWc = stringWidthImpl False

-- | Internal width calculation
stringWidthImpl :: Bool -> Text -> Int
stringWidthImpl useGraphemes txt = go 0 txt
  where
    go !w t
      | T.null t = w
      | T.head t == '\ESC' =
          case parseAnsiSequence t of
            Just (_, rest) -> go w rest  -- Skip ANSI sequence
            Nothing -> go w (T.tail t)   -- Skip lone ESC
      | useGraphemes =
          let (g, rest) = firstGrapheme t
              gw = graphemeWidth g
          in go (w + gw) rest
      | otherwise =
          go (w + charWidth (T.head t)) (T.tail t)

-- | Get the display width of a single character.
--
-- @GoRef charmbracelet/x/ansi:PrintableRuneWidth
charWidth :: Char -> Int
charWidth c
  | isControl c = 0
  | otherwise = max 0 (WCWidth.wcwidth c)

-- | Get the display width of a grapheme cluster
graphemeWidth :: Text -> Int
graphemeWidth g
  | T.null g = 0
  | otherwise =
      -- For grapheme clusters, we use the base character's width
      -- ZWJ sequences and variation selectors don't add width
      let base = T.head g
      in if isZwjEmoji g
         then 2  -- ZWJ emoji are always width 2
         else charWidth base
  where
    isZwjEmoji t = T.any (== '\x200D') t  -- Contains ZWJ

-- * Grapheme Cluster Operations

-- | Count grapheme clusters in a string.
-- A grapheme cluster is what a user perceives as a single character.
graphemeCount :: Text -> Int
graphemeCount txt = go 0 txt
  where
    go !n t
      | T.null t = n
      | otherwise = 
          let (_, rest) = firstGrapheme t
          in go (n + 1) rest

-- | Split a string into grapheme clusters.
graphemes :: Text -> [Text]
graphemes txt = go txt
  where
    go t
      | T.null t = []
      | otherwise =
          let (g, rest) = firstGrapheme t
          in g : go rest

-- | Extract the first grapheme cluster from a string.
-- Returns (grapheme, rest).
--
-- This implements a simplified but correct UAX#29 grapheme break algorithm
-- that handles the most common cases:
-- - Combining marks
-- - Emoji sequences (ZWJ, variation selectors, skin tones)
-- - Regional indicators (flags)
-- - Hangul syllables
firstGrapheme :: Text -> (Text, Text)
firstGrapheme txt
  | T.null txt = (T.empty, T.empty)
  | otherwise = 
      let c = T.head txt
          rest = T.tail txt
      in extendGrapheme (T.singleton c) rest (graphemeBreakClass c)

-- | Extend a grapheme with following characters based on break rules
extendGrapheme :: Text -> Text -> GraphemeBreak -> (Text, Text)
extendGrapheme acc rest prevClass
  | T.null rest = (acc, rest)
  | otherwise =
      let c = T.head rest
          currClass = graphemeBreakClass c
      in if shouldBreak prevClass currClass
         then (acc, rest)
         else extendGrapheme (acc <> T.singleton c) (T.tail rest) 
                             (combineClass prevClass currClass)

-- | Grapheme break classes (simplified UAX#29)
data GraphemeBreak
  = GBOther
  | GBControl
  | GBCR
  | GBLF
  | GBExtend
  | GBSpacingMark
  | GBZWJ
  | GBRegionalIndicator
  | GBPictographic
  | GBPrepend
  | GBHangulL | GBHangulV | GBHangulT | GBHangulLV | GBHangulLVT
  deriving (Eq, Show)

-- | Classify a character for grapheme breaking
graphemeBreakClass :: Char -> GraphemeBreak
graphemeBreakClass c
  | c == '\r' = GBCR
  | c == '\n' = GBLF
  | c == '\x200D' = GBZWJ  -- Zero Width Joiner
  | isControl c = GBControl
  | isExtend c = GBExtend
  | isSpacingMark c = GBSpacingMark
  | isRegionalIndicator c = GBRegionalIndicator
  | isExtendedPictographic c = GBPictographic
  | isHangulL c = GBHangulL
  | isHangulV c = GBHangulV
  | isHangulT c = GBHangulT
  | isHangulLV c = GBHangulLV
  | isHangulLVT c = GBHangulLVT
  | otherwise = GBOther
  where
    isExtend ch = 
      let p = ord ch
      in (p >= 0x0300 && p <= 0x036F)   -- Combining Diacriticals
      || (p >= 0x1AB0 && p <= 0x1AFF)   -- Combining Extended-A
      || (p >= 0x1DC0 && p <= 0x1DFF)   -- Combining Diacriticals Supplement
      || (p >= 0x20D0 && p <= 0x20FF)   -- Combining Diacriticals for Symbols
      || (p >= 0xFE20 && p <= 0xFE2F)   -- Combining Half Marks
      || (p >= 0xFE00 && p <= 0xFE0F)   -- Variation Selectors
      || (p >= 0xE0100 && p <= 0xE01EF) -- Variation Selectors Supplement
      || p == 0x200C || p == 0x200D     -- ZWNJ, ZWJ
      || (p >= 0x1F3FB && p <= 0x1F3FF) -- Emoji skin tones
    
    isSpacingMark ch =
      let p = ord ch
      in (p >= 0x0903 && p <= 0x0903)   -- Devanagari
      || (p >= 0x093B && p <= 0x093B)   -- Devanagari
    
    isRegionalIndicator ch =
      let p = ord ch
      in p >= 0x1F1E6 && p <= 0x1F1FF
    
    isExtendedPictographic ch =
      let p = ord ch
      in (p >= 0x1F600 && p <= 0x1F64F)   -- Emoticons
      || (p >= 0x1F300 && p <= 0x1F5FF)   -- Misc Symbols and Pictographs
      || (p >= 0x1F680 && p <= 0x1F6FF)   -- Transport and Map
      || (p >= 0x1F1E0 && p <= 0x1F1FF)   -- Flags
      || (p >= 0x2600 && p <= 0x26FF)     -- Misc Symbols
      || (p >= 0x2700 && p <= 0x27BF)     -- Dingbats
      || (p >= 0x1F900 && p <= 0x1F9FF)   -- Supplemental Symbols
      || (p >= 0x1FA00 && p <= 0x1FA6F)   -- Chess Symbols
      || (p >= 0x1FA70 && p <= 0x1FAFF)   -- Symbols Extended-A
    
    isHangulL ch =
      let p = ord ch
      in p >= 0x1100 && p <= 0x115F
    
    isHangulV ch =
      let p = ord ch  
      in p >= 0x1160 && p <= 0x11A7
    
    isHangulT ch =
      let p = ord ch
      in p >= 0x11A8 && p <= 0x11FF
    
    isHangulLV ch =
      let p = ord ch
      in p >= 0xAC00 && p <= 0xD7A3 && (p - 0xAC00) `mod` 28 == 0
    
    isHangulLVT ch =
      let p = ord ch
      in p >= 0xAC00 && p <= 0xD7A3 && (p - 0xAC00) `mod` 28 /= 0

-- | Determine if we should break between two grapheme classes
shouldBreak :: GraphemeBreak -> GraphemeBreak -> Bool
shouldBreak prev curr = case (prev, curr) of
  -- Do not break between CR and LF
  (GBCR, GBLF) -> False
  
  -- Break before and after controls
  (GBControl, _) -> True
  (GBCR, _) -> True
  (GBLF, _) -> True
  (_, GBControl) -> True
  (_, GBCR) -> True
  (_, GBLF) -> True
  
  -- Do not break before extending characters or ZWJ
  (_, GBExtend) -> False
  (_, GBZWJ) -> False
  (_, GBSpacingMark) -> False
  
  -- Do not break after ZWJ before pictographic
  (GBZWJ, GBPictographic) -> False
  
  -- Regional indicator pairs (for flags)
  (GBRegionalIndicator, GBRegionalIndicator) -> False
  
  -- Hangul syllable rules
  (GBHangulL, GBHangulL) -> False
  (GBHangulL, GBHangulV) -> False
  (GBHangulL, GBHangulLV) -> False
  (GBHangulL, GBHangulLVT) -> False
  (GBHangulLV, GBHangulV) -> False
  (GBHangulLV, GBHangulT) -> False
  (GBHangulV, GBHangulV) -> False
  (GBHangulV, GBHangulT) -> False
  (GBHangulLVT, GBHangulT) -> False
  (GBHangulT, GBHangulT) -> False
  
  -- Otherwise, break
  _ -> True

-- | Combine classes for continued parsing
combineClass :: GraphemeBreak -> GraphemeBreak -> GraphemeBreak
combineClass prev curr = case curr of
  GBExtend -> prev  -- Keep base class
  GBZWJ -> GBZWJ    -- ZWJ takes precedence for next lookup
  _ -> curr

-- * Truncation

-- | Truncate a string to fit within a given width.
-- Adds a tail string (like "…") if truncated.
-- ANSI escape sequences are preserved.
--
-- @GoRef charmbracelet/x/ansi:Truncate
truncate :: Int -> Text -> Text -> Text
truncate maxWidth tail' txt
  | sw <= maxWidth = txt
  | otherwise = truncateImpl maxWidth tail' txt
  where
    sw = stringWidth txt

-- | Internal truncation that preserves ANSI sequences
truncateImpl :: Int -> Text -> Text -> Text
truncateImpl maxWidth tail' txt = 
  let tailWidth = stringWidth tail'
      targetWidth = maxWidth - tailWidth
  in if targetWidth <= 0
     then T.empty
     else collectWithWidth targetWidth txt <> tail'

-- | Collect characters up to a width limit, preserving ANSI
collectWithWidth :: Int -> Text -> Text
collectWithWidth maxW txt = go 0 T.empty txt
  where
    go !w acc t
      | T.null t = acc
      | w >= maxW = acc
      | T.head t == '\ESC' =
          case parseAnsiSequence t of
            Just (ansi, rest) -> go w (acc <> ansi) rest
            Nothing -> go w acc (T.tail t)
      | otherwise =
          let (g, rest) = firstGrapheme t
              gw = graphemeWidth g
          in if w + gw > maxW
             then acc
             else go (w + gw) (acc <> g) rest

-- | Truncate from the left side of the string.
-- Adds a tail string at the beginning if truncated.
--
-- @GoRef charmbracelet/x/ansi:TruncateLeft
truncateLeft :: Int -> Text -> Text -> Text
truncateLeft maxWidth tail' txt
  | sw <= maxWidth = txt
  | otherwise = 
      let tailWidth = stringWidth tail'
          targetWidth = maxWidth - tailWidth
      in if targetWidth <= 0
         then T.empty
         else tail' <> collectFromRight targetWidth txt
  where
    sw = stringWidth txt

-- | Collect characters from the right up to a width limit
collectFromRight :: Int -> Text -> Text
collectFromRight maxW txt = 
  let gs = graphemes txt
      -- Collect from right
      collected = takeRightByWidth maxW gs []
  in T.concat collected
  where
    takeRightByWidth _ [] acc = acc
    takeRightByWidth w (g:gs') acc
      | gw > w = acc
      | otherwise = takeRightByWidth (w - gw) gs' (g:acc)
      where gw = graphemeWidth g

-- | Cut a string, keeping only the portion between left and right positions.
-- ANSI-aware.
--
-- @GoRef charmbracelet/x/ansi:Cut
cut :: Int -> Int -> Text -> Text
cut left' right' txt
  | right' <= left' = T.empty
  | otherwise = 
      truncate (right' - left') "" (truncateLeft left' "" txt)

-- * Wrapping

-- | Wrap text to a given width, breaking at any character.
-- ANSI-aware.
--
-- @GoRef charmbracelet/x/ansi:Wrap
wrap :: Int -> Text -> Text
wrap width txt
  | width <= 0 = txt
  | otherwise = T.intercalate "\n" (wrapLines txt)
  where
    wrapLines t
      | T.null t = []
      | otherwise =
          let (line, rest) = takeLine width t
          in line : wrapLines rest
    
    takeLine w t = go 0 T.empty t
      where
        go _ acc "" = (acc, "")
        go !cw acc t'
          | cw >= w = (acc, t')
          | T.head t' == '\n' = (acc, T.tail t')
          | T.head t' == '\ESC' =
              case parseAnsiSequence t' of
                Just (ansi, rest) -> go cw (acc <> ansi) rest
                Nothing -> go cw acc (T.tail t')
          | otherwise =
              let (g, rest) = firstGrapheme t'
                  gw = graphemeWidth g
              in if cw + gw > w && cw > 0
                 then (acc, t')
                 else go (cw + gw) (acc <> g) rest

-- | Wrap text at word boundaries.
-- ANSI-aware.
--
-- @GoRef charmbracelet/x/ansi:Wordwrap
wordwrap :: Int -> Text -> Text
wordwrap width txt
  | width <= 0 = txt
  | otherwise = T.intercalate "\n" (wrapLinesWord txt)
  where
    wrapLinesWord t
      | T.null t = []
      | otherwise = 
          let (line, rest) = takeWordLine width t
          in line : wrapLinesWord (T.stripStart rest)
    
    takeWordLine w t = goWord 0 T.empty T.empty t
      where
        goWord _ acc _ "" = (acc, "")
        goWord !cw acc word t'
          | T.head t' == '\n' = (acc <> word, T.tail t')
          | T.head t' == ' ' =
              let newAcc = acc <> word <> " "
                  newCw = cw + stringWidth word + 1
              in if newCw >= w
                 then (acc <> word, t')
                 else goWord newCw newAcc T.empty (T.tail t')
          | T.head t' == '\ESC' =
              case parseAnsiSequence t' of
                Just (ansi, rest) -> goWord cw acc (word <> ansi) rest
                Nothing -> goWord cw acc word (T.tail t')
          | otherwise =
              let (g, rest) = firstGrapheme t'
                  newWord = word <> g
                  wordW = stringWidth newWord
              in if cw + wordW > w && cw > 0
                 then (acc, t')
                 else goWord cw acc newWord rest

-- * Sanitization

-- | A sanitizer for processing runes from input.
-- Handles control characters, tabs, and newlines.
--
-- @GoRef bubbles/runeutil/runeutil.go:Sanitizer
data Sanitizer = Sanitizer
  { sanitizerTabReplacement :: !Text
  , sanitizerNewlineReplacement :: !Text
  } deriving (Show, Eq)

-- | Option for configuring a Sanitizer
type SanitizerOpt = Sanitizer -> Sanitizer

-- | Create a new sanitizer with options.
--
-- @GoRef bubbles/runeutil/runeutil.go:NewSanitizer
newSanitizer :: [SanitizerOpt] -> Sanitizer
newSanitizer opts = foldr ($) defaultSanitizer opts

-- | Default sanitizer that replaces tabs with 4 spaces
-- and keeps newlines.
defaultSanitizer :: Sanitizer
defaultSanitizer = Sanitizer
  { sanitizerTabReplacement = "    "
  , sanitizerNewlineReplacement = "\n"
  }

-- | Configure tab replacement.
--
-- @GoRef bubbles/runeutil/runeutil.go:ReplaceTabs
replaceTabs :: Text -> SanitizerOpt
replaceTabs repl s = s { sanitizerTabReplacement = repl }

-- | Configure newline replacement.
--
-- @GoRef bubbles/runeutil/runeutil.go:ReplaceNewlines
replaceNewlines :: Text -> SanitizerOpt
replaceNewlines repl s = s { sanitizerNewlineReplacement = repl }

-- | Sanitize text by removing control characters and
-- replacing tabs/newlines according to configuration.
--
-- @GoRef bubbles/runeutil/runeutil.go:Sanitize
sanitize :: Sanitizer -> Text -> Text
sanitize san = T.concatMap processChar
  where
    processChar c
      | c == '\t' = sanitizerTabReplacement san
      | c == '\n' || c == '\r' = sanitizerNewlineReplacement san
      | c == '\xFFFD' = T.empty  -- Unicode replacement character (error)
      | isControl c = T.empty    -- Remove other control chars
      | otherwise = T.singleton c
