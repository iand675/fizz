{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Hex.Style
-- Description : Terminal styling DSL
-- License     : BSD-3-Clause
--
-- Declarative terminal styling inspired by lipgloss.
-- Styles compose via Semigroup/Monoid.
--
-- = Usage
--
-- @
-- let style = bold <> foreground red <> background black <> padding 1 2
-- render style "Hello, World!"
-- @

module Hex.Style
  ( -- * Style Type
    Style
  , emptyStyle

    -- * Colors
  , Color(..)
  , NoColor(..)
  , ANSIColor(..)
  , ANSI256Color(..)
  , RGBColor(..)
  
    -- * Basic Colors
  , black, red, green, yellow, blue, magenta, cyan, white
  , brightBlack, brightRed, brightGreen, brightYellow
  , brightBlue, brightMagenta, brightCyan, brightWhite

    -- * Color Application
  , foreground
  , background

    -- * Text Formatting
  , bold
  , italic
  , underline
  , strikethrough
  , blink
  , reverse
  , faint

    -- * Layout
  , width
  , height
  , padding
  , paddingLeft
  , paddingRight
  , paddingTop
  , paddingBottom
  , margin
  , marginLeft
  , marginRight
  , marginTop
  , marginBottom

    -- * Alignment
  , Alignment(..)
  , alignHorizontal
  , alignVertical
  , align

    -- * Borders
  , Border(..)
  , border
  , borderStyle
  , noBorder
  , normalBorder
  , roundedBorder
  , thickBorder
  , doubleBorder

    -- * Rendering
  , render
  , renderWith
  ) where

import Prelude hiding (reverse)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Word (Word8)

import Hex.Sequence (sgr)

-- | A color specification
class Color a where
  toSGRForeground :: a -> ByteString
  toSGRBackground :: a -> ByteString

-- | No color (default terminal color)
data NoColor = NoColor
  deriving (Show, Eq)

instance Color NoColor where
  toSGRForeground _ = ""
  toSGRBackground _ = ""

-- | Basic ANSI colors (0-7, 8-15 for bright)
newtype ANSIColor = ANSIColor Word8
  deriving (Show, Eq)

instance Color ANSIColor where
  toSGRForeground (ANSIColor c)
    | c < 8     = sgr (BS8.pack (show (30 + c)))
    | otherwise = sgr (BS8.pack (show (90 + c - 8)))
  toSGRBackground (ANSIColor c)
    | c < 8     = sgr (BS8.pack (show (40 + c)))
    | otherwise = sgr (BS8.pack (show (100 + c - 8)))

-- | 256-color palette
newtype ANSI256Color = ANSI256Color Word8
  deriving (Show, Eq)

instance Color ANSI256Color where
  toSGRForeground (ANSI256Color c) = sgr ("38;5;" <> BS8.pack (show c))
  toSGRBackground (ANSI256Color c) = sgr ("48;5;" <> BS8.pack (show c))

-- | True color (24-bit RGB)
data RGBColor = RGBColor !Word8 !Word8 !Word8
  deriving (Show, Eq)

instance Color RGBColor where
  toSGRForeground (RGBColor r g b) = 
    sgr ("38;2;" <> BS8.pack (show r) <> ";" <> BS8.pack (show g) <> ";" <> BS8.pack (show b))
  toSGRBackground (RGBColor r g b) = 
    sgr ("48;2;" <> BS8.pack (show r) <> ";" <> BS8.pack (show g) <> ";" <> BS8.pack (show b))

-- Basic ANSI colors
black, red, green, yellow, blue, magenta, cyan, white :: ANSIColor
black   = ANSIColor 0
red     = ANSIColor 1
green   = ANSIColor 2
yellow  = ANSIColor 3
blue    = ANSIColor 4
magenta = ANSIColor 5
cyan    = ANSIColor 6
white   = ANSIColor 7

-- Bright ANSI colors
brightBlack, brightRed, brightGreen, brightYellow :: ANSIColor
brightBlue, brightMagenta, brightCyan, brightWhite :: ANSIColor
brightBlack   = ANSIColor 8
brightRed     = ANSIColor 9
brightGreen   = ANSIColor 10
brightYellow  = ANSIColor 11
brightBlue    = ANSIColor 12
brightMagenta = ANSIColor 13
brightCyan    = ANSIColor 14
brightWhite   = ANSIColor 15

-- | Text alignment
data Alignment = AlignLeft | AlignCenter | AlignRight | AlignTop | AlignMiddle | AlignBottom
  deriving (Show, Eq)

-- | Border style
data Border = Border
  { borderTop         :: !ByteString
  , borderBottom      :: !ByteString
  , borderLeft        :: !ByteString
  , borderRight       :: !ByteString
  , borderTopLeft     :: !ByteString
  , borderTopRight    :: !ByteString
  , borderBottomLeft  :: !ByteString
  , borderBottomRight :: !ByteString
  } deriving (Show, Eq)

-- | No border
noBorder :: Border
noBorder = Border "" "" "" "" "" "" "" ""

-- | Normal border (single line)
normalBorder :: Border
normalBorder = Border "─" "─" "│" "│" "┌" "┐" "└" "┘"

-- | Rounded border
roundedBorder :: Border
roundedBorder = Border "─" "─" "│" "│" "╭" "╮" "╰" "╯"

-- | Thick border
thickBorder :: Border
thickBorder = Border "━" "━" "┃" "┃" "┏" "┓" "┗" "┛"

-- | Double border
doubleBorder :: Border
doubleBorder = Border "═" "═" "║" "║" "╔" "╗" "╚" "╝"

-- | Style configuration
data Style = Style
  { styleForeground    :: !ByteString
  , styleBackground    :: !ByteString
  , styleBold          :: !Bool
  , styleItalic        :: !Bool
  , styleUnderline     :: !Bool
  , styleStrikethrough :: !Bool
  , styleBlink         :: !Bool
  , styleReverse       :: !Bool
  , styleFaint         :: !Bool
  , styleWidth         :: !(Maybe Int)
  , styleHeight        :: !(Maybe Int)
  , stylePaddingLeft   :: !Int
  , stylePaddingRight  :: !Int
  , stylePaddingTop    :: !Int
  , stylePaddingBottom :: !Int
  , styleMarginLeft    :: !Int
  , styleMarginRight   :: !Int
  , styleMarginTop     :: !Int
  , styleMarginBottom  :: !Int
  , styleAlignH        :: !Alignment
  , styleAlignV        :: !Alignment
  , styleBorder        :: !Border
  , styleBorderEnabled :: !Bool
  } deriving (Show, Eq)

-- | Empty style (no modifications)
emptyStyle :: Style
emptyStyle = Style
  { styleForeground    = ""
  , styleBackground    = ""
  , styleBold          = False
  , styleItalic        = False
  , styleUnderline     = False
  , styleStrikethrough = False
  , styleBlink         = False
  , styleReverse       = False
  , styleFaint         = False
  , styleWidth         = Nothing
  , styleHeight        = Nothing
  , stylePaddingLeft   = 0
  , stylePaddingRight  = 0
  , stylePaddingTop    = 0
  , stylePaddingBottom = 0
  , styleMarginLeft    = 0
  , styleMarginRight   = 0
  , styleMarginTop     = 0
  , styleMarginBottom  = 0
  , styleAlignH        = AlignLeft
  , styleAlignV        = AlignTop
  , styleBorder        = noBorder
  , styleBorderEnabled = False
  }

instance Semigroup Style where
  s1 <> s2 = Style
    { styleForeground    = if BS.null (styleForeground s2) then styleForeground s1 else styleForeground s2
    , styleBackground    = if BS.null (styleBackground s2) then styleBackground s1 else styleBackground s2
    , styleBold          = styleBold s1 || styleBold s2
    , styleItalic        = styleItalic s1 || styleItalic s2
    , styleUnderline     = styleUnderline s1 || styleUnderline s2
    , styleStrikethrough = styleStrikethrough s1 || styleStrikethrough s2
    , styleBlink         = styleBlink s1 || styleBlink s2
    , styleReverse       = styleReverse s1 || styleReverse s2
    , styleFaint         = styleFaint s1 || styleFaint s2
    , styleWidth         = styleLast styleWidth s1 s2
    , styleHeight        = styleLast styleHeight s1 s2
    , stylePaddingLeft   = max (stylePaddingLeft s1) (stylePaddingLeft s2)
    , stylePaddingRight  = max (stylePaddingRight s1) (stylePaddingRight s2)
    , stylePaddingTop    = max (stylePaddingTop s1) (stylePaddingTop s2)
    , stylePaddingBottom = max (stylePaddingBottom s1) (stylePaddingBottom s2)
    , styleMarginLeft    = max (styleMarginLeft s1) (styleMarginLeft s2)
    , styleMarginRight   = max (styleMarginRight s1) (styleMarginRight s2)
    , styleMarginTop     = max (styleMarginTop s1) (styleMarginTop s2)
    , styleMarginBottom  = max (styleMarginBottom s1) (styleMarginBottom s2)
    , styleAlignH        = styleAlignH s2
    , styleAlignV        = styleAlignV s2
    , styleBorder        = if styleBorderEnabled s2 then styleBorder s2 else styleBorder s1
    , styleBorderEnabled = styleBorderEnabled s1 || styleBorderEnabled s2
    }
    where
      styleLast f a b = case f b of
        Nothing -> f a
        Just x  -> Just x

instance Monoid Style where
  mempty = emptyStyle

-- Style modifiers

foreground :: Color c => c -> Style
foreground c = emptyStyle { styleForeground = toSGRForeground c }

background :: Color c => c -> Style
background c = emptyStyle { styleBackground = toSGRBackground c }

bold :: Style
bold = emptyStyle { styleBold = True }

italic :: Style
italic = emptyStyle { styleItalic = True }

underline :: Style
underline = emptyStyle { styleUnderline = True }

strikethrough :: Style
strikethrough = emptyStyle { styleStrikethrough = True }

blink :: Style
blink = emptyStyle { styleBlink = True }

reverse :: Style
reverse = emptyStyle { styleReverse = True }

faint :: Style
faint = emptyStyle { styleFaint = True }

width :: Int -> Style
width w = emptyStyle { styleWidth = Just w }

height :: Int -> Style
height h = emptyStyle { styleHeight = Just h }

padding :: Int -> Int -> Style
padding v h = emptyStyle
  { stylePaddingTop = v
  , stylePaddingBottom = v
  , stylePaddingLeft = h
  , stylePaddingRight = h
  }

paddingLeft :: Int -> Style
paddingLeft n = emptyStyle { stylePaddingLeft = n }

paddingRight :: Int -> Style
paddingRight n = emptyStyle { stylePaddingRight = n }

paddingTop :: Int -> Style
paddingTop n = emptyStyle { stylePaddingTop = n }

paddingBottom :: Int -> Style
paddingBottom n = emptyStyle { stylePaddingBottom = n }

margin :: Int -> Int -> Style
margin v h = emptyStyle
  { styleMarginTop = v
  , styleMarginBottom = v
  , styleMarginLeft = h
  , styleMarginRight = h
  }

marginLeft :: Int -> Style
marginLeft n = emptyStyle { styleMarginLeft = n }

marginRight :: Int -> Style
marginRight n = emptyStyle { styleMarginRight = n }

marginTop :: Int -> Style
marginTop n = emptyStyle { styleMarginTop = n }

marginBottom :: Int -> Style
marginBottom n = emptyStyle { styleMarginBottom = n }

alignHorizontal :: Alignment -> Style
alignHorizontal a = emptyStyle { styleAlignH = a }

alignVertical :: Alignment -> Style
alignVertical a = emptyStyle { styleAlignV = a }

align :: Alignment -> Alignment -> Style
align h v = emptyStyle { styleAlignH = h, styleAlignV = v }

border :: Border -> Style
border b = emptyStyle { styleBorder = b, styleBorderEnabled = True }

borderStyle :: Border -> Style
borderStyle = border

-- | Reset SGR sequence
sgrReset :: ByteString
sgrReset = sgr "0"

-- | Render styled text
render :: Style -> ByteString -> ByteString
render = renderWith

-- | Render text with a style applied
renderWith :: Style -> ByteString -> ByteString
renderWith Style{..} content =
  let
    -- Build SGR sequence
    attrs = mconcat
      [ styleForeground
      , styleBackground
      , if styleBold then sgr "1" else ""
      , if styleFaint then sgr "2" else ""
      , if styleItalic then sgr "3" else ""
      , if styleUnderline then sgr "4" else ""
      , if styleBlink then sgr "5" else ""
      , if styleReverse then sgr "7" else ""
      , if styleStrikethrough then sgr "9" else ""
      ]
    
    -- For now, simple rendering without layout
    -- TODO: Implement full layout with padding, margin, borders
  in
    if BS.null attrs
      then content
      else attrs <> content <> sgrReset

