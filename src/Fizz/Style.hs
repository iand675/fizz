{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Style
-- Description : Terminal styling DSL
-- License     : BSD-3-Clause
--
-- @GoRef github.com/charmbracelet/lipgloss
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
--
-- = Composition with Fizz.Layout
--
-- Styles can be applied to Layout boxes:
--
-- @
-- styled :: Style -> Box -> Box
-- styledText :: Style -> ByteString -> Box
-- @

module Fizz.Style
  ( -- * Style Type
    Style
  , emptyStyle

    -- * Style Copying
    -- | @GoRef lipgloss/style.go:Style.Copy
  , copy
  , inherit

    -- * Colors
  , Color(..)
  , AdaptiveColor(..)
  , CompleteColor(..)
  , NoColor(..)
  , ANSIColor(..)
  , ANSI256Color(..)
  , RGBColor(..)
  , ColorProfile(..)
  
    -- * Basic Colors
  , black, red, green, yellow, blue, magenta, cyan, white
  , brightBlack, brightRed, brightGreen, brightYellow
  , brightBlue, brightMagenta, brightCyan, brightWhite

    -- * Color Application
    -- | @GoRef lipgloss/style.go:Style.Foreground
  , foreground
    -- | @GoRef lipgloss/style.go:Style.Background
  , background

    -- * Text Formatting
    -- | @GoRef lipgloss/style.go:Style.Bold
  , bold
    -- | @GoRef lipgloss/style.go:Style.Italic
  , italic
    -- | @GoRef lipgloss/style.go:Style.Underline
  , underline
    -- | @GoRef lipgloss/style.go:Style.Strikethrough
  , strikethrough
    -- | @GoRef lipgloss/style.go:Style.Blink
  , blink
    -- | @GoRef lipgloss/style.go:Style.Reverse
  , reverse
    -- | @GoRef lipgloss/style.go:Style.Faint
  , faint

    -- * Layout
    -- | @GoRef lipgloss/style.go:Style.Width
  , width
    -- | @GoRef lipgloss/style.go:Style.Height
  , height
    -- | @GoRef lipgloss/style.go:Style.MaxWidth
  , maxWidth
    -- | @GoRef lipgloss/style.go:Style.MaxHeight
  , maxHeight
    -- | @GoRef lipgloss/style.go:Style.Padding
  , padding
  , paddingLeft, paddingRight, paddingTop, paddingBottom
    -- | @GoRef lipgloss/style.go:Style.Margin
  , margin
  , marginLeft, marginRight, marginTop, marginBottom
    -- | @GoRef lipgloss/style.go:Style.TabWidth
  , tabWidth

    -- * Alignment
    -- | @GoRef lipgloss/align.go
  , Position(..)
  , posTop, posBottom, posCenter, posLeft, posRight
  , alignHorizontal
  , alignVertical
  , align

    -- * Borders
    -- | @GoRef lipgloss/borders.go
  , Border(..)
  , border
  , borderStyle
  , borderForeground
  , borderBackground
  , borderTop, borderBottom, borderLeft, borderRight
  , noBorder
  , normalBorder
  , roundedBorder
  , thickBorder
  , doubleBorder
  , hiddenBorder
  , blockBorder

    -- * Inline Mode
    -- | @GoRef lipgloss/style.go:Style.Inline
  , inline

    -- * Rendering
    -- | @GoRef lipgloss/style.go:Style.Render
  , render
  , renderWith
  , renderBS

    -- * Block Composition
    -- | @GoRef lipgloss/join.go:JoinHorizontal
  , joinHorizontal
    -- | @GoRef lipgloss/join.go:JoinVertical
  , joinVertical
    -- | @GoRef lipgloss/place.go:Place
  , place
    -- | @GoRef lipgloss/place.go:PlaceHorizontal
  , placeHorizontal
    -- | @GoRef lipgloss/place.go:PlaceVertical
  , placeVertical

    -- * Utilities
    -- | @GoRef lipgloss/size.go:Width
  , getWidth
    -- | @GoRef lipgloss/size.go:Height
  , getHeight
    -- | @GoRef lipgloss/size.go:Size
  , getSize
  , hasDarkBackground

    -- * Getters
    -- | @GoRef lipgloss/get.go
  , getBold
  , getItalic
  , getUnderline
  , getStrikethrough
  , getBlink
  , getReverse
  , getFaint
  , getWidth'
  , getHeight'
  , getMaxWidth
  , getMaxHeight
  , getMarginTop
  , getMarginBottom
  , getMarginLeft
  , getMarginRight
  , getPaddingTop
  , getPaddingBottom
  , getPaddingLeft
  , getPaddingRight
  , getInline
  , getTabWidth
  , getBorderTop
  , getBorderBottom
  , getBorderLeft
  , getBorderRight
  , getBorderStyle

    -- * Unsetters
    -- | @GoRef lipgloss/unset.go
  , unsetBold
  , unsetItalic
  , unsetUnderline
  , unsetStrikethrough
  , unsetBlink
  , unsetReverse
  , unsetFaint
  , unsetWidth
  , unsetHeight
  , unsetMaxWidth
  , unsetMaxHeight
  , unsetMargins
  , unsetPadding
  , unsetBorderStyle

    -- * String Transform
    -- | @GoRef lipgloss/style.go:Style.SetString
  , setString
    -- | @GoRef lipgloss/runes.go:StyleRunes
  , styleRunes
    -- | @GoRef lipgloss/renderer.go
  , Renderer(..)
  , defaultRenderer
  ) where

import Prelude hiding (reverse)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word8)

import Fizz.Sequence (sgr, utf8)
import qualified Fizz.Text.Rune as Rune

-- * Color Types

-- | A color specification
-- 
-- @GoRef lipgloss/color.go:TerminalColor
class Color a where
  toSGRForeground :: a -> ByteString
  toSGRBackground :: a -> ByteString

-- | Terminal color profile capabilities
--
-- @GoRef lipgloss/color.go:Profile
data ColorProfile
  = Ascii      -- ^ No color support
  | ANSI       -- ^ 16 colors
  | ANSI256    -- ^ 256 colors  
  | TrueColor  -- ^ 16 million colors
  deriving (Show, Eq, Ord)

-- | No color (default terminal color)
data NoColor = NoColor
  deriving (Show, Eq)

instance Color NoColor where
  toSGRForeground _ = ""
  toSGRBackground _ = ""

-- | Basic ANSI colors (0-7, 8-15 for bright)
--
-- @GoRef lipgloss/color.go:ANSIColor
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
--
-- @GoRef lipgloss/color.go:Color (when string is 0-255)
newtype ANSI256Color = ANSI256Color Word8
  deriving (Show, Eq)

instance Color ANSI256Color where
  toSGRForeground (ANSI256Color c) = sgr ("38;5;" <> BS8.pack (show c))
  toSGRBackground (ANSI256Color c) = sgr ("48;5;" <> BS8.pack (show c))

-- | True color (24-bit RGB)
--
-- @GoRef lipgloss/color.go:Color (when string is #RRGGBB)
data RGBColor = RGBColor !Word8 !Word8 !Word8
  deriving (Show, Eq)

instance Color RGBColor where
  toSGRForeground (RGBColor r g b) = 
    sgr ("38;2;" <> BS8.pack (show r) <> ";" <> BS8.pack (show g) <> ";" <> BS8.pack (show b))
  toSGRBackground (RGBColor r g b) = 
    sgr ("48;2;" <> BS8.pack (show r) <> ";" <> BS8.pack (show g) <> ";" <> BS8.pack (show b))

-- | Adaptive color that changes based on terminal profile
--
-- @GoRef lipgloss/color.go:AdaptiveColor
data AdaptiveColor = AdaptiveColor
  { adaptiveLight :: !ByteString  -- ^ Color for light backgrounds
  , adaptiveDark  :: !ByteString  -- ^ Color for dark backgrounds
  } deriving (Show, Eq)

-- | Complete color specification for all profiles
--
-- @GoRef lipgloss/color.go:CompleteColor
data CompleteColor = CompleteColor
  { ccTrueColor :: !(Maybe RGBColor)
  , ccANSI256   :: !(Maybe ANSI256Color)
  , ccANSI      :: !(Maybe ANSIColor)
  } deriving (Show, Eq)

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

-- * Alignment

-- | Position for alignment (0.0 = start, 0.5 = center, 1.0 = end)
--
-- @GoRef lipgloss/position.go:Position
newtype Position = Position Double
  deriving (Show, Eq)

-- | Common positions
posTop, posBottom, posCenter, posLeft, posRight :: Position
posTop = Position 0.0
posBottom = Position 1.0
posCenter = Position 0.5
posLeft = Position 0.0
posRight = Position 1.0

-- * Borders

-- | Border style
--
-- @GoRef lipgloss/borders.go:Border
data Border = Border
  { borderTopStr         :: !ByteString
  , borderBottomStr      :: !ByteString
  , borderLeftStr        :: !ByteString
  , borderRightStr       :: !ByteString
  , borderTopLeftStr     :: !ByteString
  , borderTopRightStr    :: !ByteString
  , borderBottomLeftStr  :: !ByteString
  , borderBottomRightStr :: !ByteString
  , borderMiddleLeftStr  :: !ByteString   -- ^ For multi-line content
  , borderMiddleRightStr :: !ByteString
  , borderMiddleStr      :: !ByteString   -- ^ Horizontal divider
  , borderMiddleTopStr   :: !ByteString
  , borderMiddleBottomStr :: !ByteString
  } deriving (Show, Eq)

-- | No border
--
-- @GoRef lipgloss/borders.go:noBorder
noBorder :: Border
noBorder = Border "" "" "" "" "" "" "" "" "" "" "" "" ""

-- | Normal border (single line)
--
-- @GoRef lipgloss/borders.go:normalBorder
normalBorder :: Border
normalBorder = Border
  (utf8 "─") (utf8 "─") (utf8 "│") (utf8 "│")
  (utf8 "┌") (utf8 "┐") (utf8 "└") (utf8 "┘")
  (utf8 "├") (utf8 "┤") (utf8 "─") (utf8 "┬") (utf8 "┴")

-- | Rounded border
--
-- @GoRef lipgloss/borders.go:roundedBorder
roundedBorder :: Border
roundedBorder = Border
  (utf8 "─") (utf8 "─") (utf8 "│") (utf8 "│")
  (utf8 "╭") (utf8 "╮") (utf8 "╰") (utf8 "╯")
  (utf8 "├") (utf8 "┤") (utf8 "─") (utf8 "┬") (utf8 "┴")

-- | Thick border
--
-- @GoRef lipgloss/borders.go:thickBorder
thickBorder :: Border
thickBorder = Border
  (utf8 "━") (utf8 "━") (utf8 "┃") (utf8 "┃")
  (utf8 "┏") (utf8 "┓") (utf8 "┗") (utf8 "┛")
  (utf8 "┣") (utf8 "┫") (utf8 "━") (utf8 "┳") (utf8 "┻")

-- | Double border
--
-- @GoRef lipgloss/borders.go:doubleBorder
doubleBorder :: Border
doubleBorder = Border
  (utf8 "═") (utf8 "═") (utf8 "║") (utf8 "║")
  (utf8 "╔") (utf8 "╗") (utf8 "╚") (utf8 "╝")
  (utf8 "╠") (utf8 "╣") (utf8 "═") (utf8 "╦") (utf8 "╩")

-- | Hidden border (takes space but invisible)
--
-- @GoRef lipgloss/borders.go:hiddenBorder
hiddenBorder :: Border
hiddenBorder = Border " " " " " " " " " " " " " " " " " " " " " " " " " "

-- | Block border (solid characters)
--
-- @GoRef lipgloss/borders.go:blockBorder
blockBorder :: Border
blockBorder = Border
  (utf8 "█") (utf8 "█") (utf8 "█") (utf8 "█")
  (utf8 "█") (utf8 "█") (utf8 "█") (utf8 "█")
  (utf8 "█") (utf8 "█") (utf8 "█") (utf8 "█") (utf8 "█")

-- * Style Type

-- | Style configuration
--
-- @GoRef lipgloss/style.go:Style
data Style = Style
  { styleForeground     :: !ByteString
  , styleBackground     :: !ByteString
  , styleBold           :: !Bool
  , styleItalic         :: !Bool
  , styleUnderline      :: !Bool
  , styleStrikethrough  :: !Bool
  , styleBlink          :: !Bool
  , styleReverse        :: !Bool
  , styleFaint          :: !Bool
  , styleWidth          :: !(Maybe Int)
  , styleHeight         :: !(Maybe Int)
  , styleMaxWidth       :: !(Maybe Int)
  , styleMaxHeight      :: !(Maybe Int)
  , stylePaddingLeft    :: !Int
  , stylePaddingRight   :: !Int
  , stylePaddingTop     :: !Int
  , stylePaddingBottom  :: !Int
  , styleMarginLeft     :: !Int
  , styleMarginRight    :: !Int
  , styleMarginTop      :: !Int
  , styleMarginBottom   :: !Int
  , styleAlignH         :: !Position
  , styleAlignV         :: !Position
  , styleBorder         :: !Border
  , styleBorderEnabled  :: !(Bool, Bool, Bool, Bool) -- ^ top, right, bottom, left
  , styleBorderFg       :: !ByteString
  , styleBorderBg       :: !ByteString
  , styleInline         :: !Bool
  , styleTabWidth       :: !Int
  , styleColorProfile   :: !ColorProfile
  } deriving (Show, Eq)

-- | Empty style (no modifications)
--
-- @GoRef lipgloss/style.go:NewStyle
emptyStyle :: Style
emptyStyle = Style
  { styleForeground     = ""
  , styleBackground     = ""
  , styleBold           = False
  , styleItalic         = False
  , styleUnderline      = False
  , styleStrikethrough  = False
  , styleBlink          = False
  , styleReverse        = False
  , styleFaint          = False
  , styleWidth          = Nothing
  , styleHeight         = Nothing
  , styleMaxWidth       = Nothing
  , styleMaxHeight      = Nothing
  , stylePaddingLeft    = 0
  , stylePaddingRight   = 0
  , stylePaddingTop     = 0
  , stylePaddingBottom  = 0
  , styleMarginLeft     = 0
  , styleMarginRight    = 0
  , styleMarginTop      = 0
  , styleMarginBottom   = 0
  , styleAlignH         = Position 0.0
  , styleAlignV         = Position 0.0
  , styleBorder         = noBorder
  , styleBorderEnabled  = (False, False, False, False)
  , styleBorderFg       = ""
  , styleBorderBg       = ""
  , styleInline         = False
  , styleTabWidth       = 4
  , styleColorProfile   = TrueColor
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
    , styleMaxWidth      = styleLast styleMaxWidth s1 s2
    , styleMaxHeight     = styleLast styleMaxHeight s1 s2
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
    , styleBorder        = if anyBorder (styleBorderEnabled s2) then styleBorder s2 else styleBorder s1
    , styleBorderEnabled = mergeBorders (styleBorderEnabled s1) (styleBorderEnabled s2)
    , styleBorderFg      = if BS.null (styleBorderFg s2) then styleBorderFg s1 else styleBorderFg s2
    , styleBorderBg      = if BS.null (styleBorderBg s2) then styleBorderBg s1 else styleBorderBg s2
    , styleInline        = styleInline s1 || styleInline s2
    , styleTabWidth      = if styleTabWidth s2 /= 4 then styleTabWidth s2 else styleTabWidth s1
    , styleColorProfile  = max (styleColorProfile s1) (styleColorProfile s2)
    }
    where
      styleLast f a b = case f b of
        Nothing -> f a
        Just x  -> Just x
      anyBorder (t, r, b, l) = t || r || b || l
      mergeBorders (t1, r1, b1, l1) (t2, r2, b2, l2) = 
        (t1 || t2, r1 || r2, b1 || b2, l1 || l2)

instance Monoid Style where
  mempty = emptyStyle

-- * Style Copying

-- | Copy a style (in Haskell this is identity since Style is immutable)
copy :: Style -> Style
copy = id

-- | Inherit from a base style, applying new modifications
inherit :: Style -> Style -> Style
inherit base new = base <> new

-- * Style Modifiers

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

maxWidth :: Int -> Style
maxWidth w = emptyStyle { styleMaxWidth = Just w }

maxHeight :: Int -> Style
maxHeight h = emptyStyle { styleMaxHeight = Just h }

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

tabWidth :: Int -> Style
tabWidth n = emptyStyle { styleTabWidth = n }

alignHorizontal :: Position -> Style
alignHorizontal p = emptyStyle { styleAlignH = p }

alignVertical :: Position -> Style
alignVertical p = emptyStyle { styleAlignV = p }

align :: Position -> Position -> Style
align h v = emptyStyle { styleAlignH = h, styleAlignV = v }

border :: Border -> Style
border b = emptyStyle { styleBorder = b, styleBorderEnabled = (True, True, True, True) }

borderStyle :: Border -> Style
borderStyle = border

borderForeground :: Color c => c -> Style
borderForeground c = emptyStyle { styleBorderFg = toSGRForeground c }

borderBackground :: Color c => c -> Style
borderBackground c = emptyStyle { styleBorderBg = toSGRBackground c }

borderTop :: Bool -> Style
borderTop b = emptyStyle { styleBorderEnabled = (b, False, False, False) }

borderRight :: Bool -> Style
borderRight b = emptyStyle { styleBorderEnabled = (False, b, False, False) }

borderBottom :: Bool -> Style
borderBottom b = emptyStyle { styleBorderEnabled = (False, False, b, False) }

borderLeft :: Bool -> Style
borderLeft b = emptyStyle { styleBorderEnabled = (False, False, False, b) }

inline :: Bool -> Style
inline b = emptyStyle { styleInline = b }

-- * Rendering

-- | Calculate display width of a ByteString
-- Strips ANSI codes first, then uses proper Unicode width calculation
displayWidth :: ByteString -> Int
displayWidth bs = 
  let txt = TE.decodeUtf8With TEE.lenientDecode bs
      stripped = Rune.stripAnsi txt
  in Rune.stringWidth stripped

-- | Reset SGR sequence
sgrReset :: ByteString
sgrReset = sgr "0"

-- | Render styled text (takes Text, returns ByteString with ANSI codes)
-- Prefer this over 'renderBS' for proper Unicode support with OverloadedStrings.
--
-- @GoRef lipgloss/style.go:Style.Render
render :: Style -> Text -> ByteString
render = renderWith

-- | Render text with a style applied (takes Text, returns ByteString with ANSI codes)
renderWith :: Style -> Text -> ByteString
renderWith style content = renderImpl style (TE.encodeUtf8 content)

-- | Render styled text from ByteString (internal use)
-- Note: Assumes input is valid UTF-8. For string literals, use 'render' with Text instead.
renderBS :: Style -> ByteString -> ByteString
renderBS = renderImpl

-- | Internal rendering implementation
renderImpl :: Style -> ByteString -> ByteString
renderImpl style@Style{..} content
  -- Inline mode: just apply attributes to content (no layout)
  | styleInline = 
      let expanded = expandTabs styleTabWidth content
      in if BS.null attrs then expanded else attrs <> expanded <> sgrReset
  -- Fast path: empty style with no layout = just expand tabs
  | isEmptyLayout style && BS.null attrs = expandTabs styleTabWidth content
  -- Full layout rendering
  | otherwise = renderFull style attrs content
  where
    attrs = buildAttrs style

-- | Check if style has no layout modifications
isEmptyLayout :: Style -> Bool
isEmptyLayout Style{..} =
  styleWidth == Nothing &&
  styleHeight == Nothing &&
  styleMaxWidth == Nothing &&
  styleMaxHeight == Nothing &&
  stylePaddingLeft == 0 &&
  stylePaddingRight == 0 &&
  stylePaddingTop == 0 &&
  stylePaddingBottom == 0 &&
  styleMarginLeft == 0 &&
  styleMarginRight == 0 &&
  styleMarginTop == 0 &&
  styleMarginBottom == 0 &&
  not (anyBorderEnabled styleBorderEnabled) &&
  styleTabWidth == 4  -- Only "empty" if default tab width

-- | Build SGR attribute sequence
buildAttrs :: Style -> ByteString
buildAttrs Style{..} = mconcat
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

-- | Full layout rendering with padding, borders, etc.
renderFull :: Style -> ByteString -> ByteString -> ByteString
renderFull Style{..} attrs content =
  let
    -- Expand tabs
    expanded = expandTabs styleTabWidth content
    
    -- Split into lines
    contentLines = BS8.lines expanded
    
    -- Apply width constraint
    widthConstrained = case (styleWidth, styleMaxWidth) of
      (Just w, _) -> map (padOrTruncate w) contentLines
      (_, Just mw) -> map (truncateLine mw) contentLines
      _ -> contentLines
    
    -- Apply padding
    padded = applyPadding stylePaddingTop stylePaddingBottom 
                          stylePaddingLeft stylePaddingRight 
                          widthConstrained
    
    -- Apply border
    bordered = if anyBorderEnabled styleBorderEnabled
               then applyBorder styleBorder styleBorderEnabled 
                               styleBorderFg styleBorderBg padded
               else padded
    
    -- Apply margin
    margined = applyMargin styleMarginTop styleMarginBottom
                           styleMarginLeft styleMarginRight bordered
    
    -- Apply height constraint
    heightConstrained = case (styleHeight, styleMaxHeight) of
      (Just h, _) -> take h (margined ++ repeat "")
      (_, Just mh) -> take mh margined
      _ -> margined
    
    -- Join lines (preserving trailing newline behavior)
    joined = joinLines heightConstrained
    
  in if BS.null attrs then joined else applyAttrsToBlock attrs joined

-- | Join lines, adding newline only if there are multiple lines or original had one
joinLines :: [ByteString] -> ByteString
joinLines [] = ""
joinLines [x] = x
joinLines xs = BS8.intercalate "\n" xs <> "\n"

-- | Apply attributes to each line in a block
applyAttrsToBlock :: ByteString -> ByteString -> ByteString
applyAttrsToBlock attrs content =
  let ls = BS8.lines content
      styled = map (\l -> attrs <> l <> sgrReset) ls
  in BS8.unlines styled

-- | Expand tabs to spaces
expandTabs :: Int -> ByteString -> ByteString
expandTabs tw = BS8.concatMap expandChar
  where
    expandChar '\t' = BS8.replicate tw ' '
    expandChar c = BS8.singleton c

-- | Pad or truncate a line to exact width
padOrTruncate :: Int -> ByteString -> ByteString
padOrTruncate w line
  | displayWidth line >= w = truncateToWidth w line
  | otherwise = line <> BS8.replicate (w - displayWidth line) ' '

-- | Truncate a line to max width
truncateLine :: Int -> ByteString -> ByteString
truncateLine w line
  | displayWidth line > w = truncateToWidth w line
  | otherwise = line

-- | Truncate a ByteString to a specific display width
-- This properly handles multi-byte Unicode characters
truncateToWidth :: Int -> ByteString -> ByteString
truncateToWidth maxW bs = 
  let txt = TE.decodeUtf8 bs
      truncated = Rune.truncate maxW "" txt
  in TE.encodeUtf8 truncated

-- | Check if any border side is enabled
anyBorderEnabled :: (Bool, Bool, Bool, Bool) -> Bool
anyBorderEnabled (t, r, b, l) = t || r || b || l

-- | Apply padding
applyPadding :: Int -> Int -> Int -> Int -> [ByteString] -> [ByteString]
applyPadding top bottom left right lines' =
  let padLeft = BS8.replicate left ' '
      padRight = BS8.replicate right ' '
      contentWidth = if null lines' then 0 else maximum (map displayWidth lines')
      emptyLine = BS8.replicate (contentWidth + left + right) ' '
      paddedLines = map (\l -> padLeft <> l <> BS8.replicate (contentWidth - displayWidth l) ' ' <> padRight) lines'
  in replicate top emptyLine ++ paddedLines ++ replicate bottom emptyLine

-- | Apply border
applyBorder :: Border -> (Bool, Bool, Bool, Bool) -> ByteString -> ByteString -> [ByteString] -> [ByteString]
applyBorder Border{..} (top, right, bottom, left) fgAttr _bgAttr lines' =
  let contentWidth = if null lines' then 0 else maximum (map displayWidth lines')
      -- Border characters are 1 cell wide each
      topBorder = if top
        then [fgAttr <> borderTopLeftStr <> BS.concat (replicate contentWidth borderTopStr) <> borderTopRightStr <> sgrReset]
        else []
      bottomBorder = if bottom
        then [fgAttr <> borderBottomLeftStr <> BS.concat (replicate contentWidth borderBottomStr) <> borderBottomRightStr <> sgrReset]
        else []
      addSides l = mconcat
        [ if left then fgAttr <> borderLeftStr <> sgrReset else ""
        , l
        , if right then fgAttr <> borderRightStr <> sgrReset else ""
        ]
  in topBorder ++ map addSides lines' ++ bottomBorder

-- | Apply margin
applyMargin :: Int -> Int -> Int -> Int -> [ByteString] -> [ByteString]
applyMargin top bottom left right lines' =
  let padLeft = BS8.replicate left ' '
      padRight = BS8.replicate right ' '
      emptyLine = ""
      marginedLines = map (\l -> padLeft <> l <> padRight) lines'
  in replicate top emptyLine ++ marginedLines ++ replicate bottom emptyLine

-- * Block Composition

-- | Join blocks horizontally with alignment
--
-- @GoRef lipgloss/join.go:JoinHorizontal
joinHorizontal :: Position -> [ByteString] -> ByteString
joinHorizontal _ [] = ""
joinHorizontal (Position pos) blocks =
  let -- Split each block into lines
      blockLines = map BS8.lines blocks
      -- Get heights and max height
      heights = map length blockLines
      maxH = if null heights then 0 else maximum heights
      -- Get widths of each block (max line width in block)
      widths = map (maximum . (0:) . map displayWidth) blockLines
      -- Align each block vertically to match max height
      aligned = zipWith (alignBlock pos maxH) widths blockLines
      -- Combine lines horizontally
      result = map mconcat (transposeBlocks aligned)
  in if null result then "" else BS8.unlines result
  where
    -- Align a block vertically within maxH, padding to width w
    alignBlock p h w ls =
      let diff = h - length ls
          topPad = floor (p * fromIntegral diff)
          botPad = diff - topPad
          emptyLine = BS8.replicate w ' '
          -- Pad each line to width w (using display width)
          paddedLines = map (\l -> l <> BS8.replicate (w - displayWidth l) ' ') ls
      in replicate topPad emptyLine ++ paddedLines ++ replicate botPad emptyLine
    
    -- Transpose list of blocks (each block is a list of lines)
    transposeBlocks :: [[ByteString]] -> [[ByteString]]
    transposeBlocks xss
      | all null xss = []
      | otherwise = map safeHead xss : transposeBlocks (map safeTail xss)
      where
        safeHead [] = ""
        safeHead (x:_) = x
        safeTail [] = []
        safeTail (_:xs) = xs

-- | Join blocks vertically with alignment
--
-- @GoRef lipgloss/join.go:JoinVertical
joinVertical :: Position -> [ByteString] -> ByteString
joinVertical _ [] = ""
joinVertical (Position pos) blocks =
  let blockLines = map BS8.lines blocks
      widths = map (maximum . (0:) . map displayWidth) blockLines
      maxW = if null widths then 0 else maximum widths
      aligned = map (alignBlockH pos maxW) blockLines
      result = concat aligned
  in if null result then "" else BS8.unlines result
  where
    alignBlockH p w ls = map (padLine p w) ls
    padLine p w l =
      let diff = w - displayWidth l
          leftPad = floor (p * fromIntegral diff)
          rightPad = diff - leftPad
      in BS8.replicate leftPad ' ' <> l <> BS8.replicate rightPad ' '

-- | Place content in a space with alignment
--
-- @GoRef lipgloss/place.go:Place
place :: Int -> Int -> Position -> Position -> ByteString -> ByteString
place w h hPos vPos content =
  placeVertical h vPos (placeHorizontal w hPos content)

-- | Place horizontally in given width
--
-- @GoRef lipgloss/place.go:PlaceHorizontal
placeHorizontal :: Int -> Position -> ByteString -> ByteString
placeHorizontal w (Position pos) content =
  let ls = BS8.lines content
      maxW = if null ls then 0 else maximum (map displayWidth ls)
      diff = max 0 (w - maxW)
      leftPad = floor (pos * fromIntegral diff)
  in BS8.unlines $ map (\l -> BS8.replicate leftPad ' ' <> l <> BS8.replicate (w - leftPad - displayWidth l) ' ') ls

-- | Place vertically in given height
--
-- @GoRef lipgloss/place.go:PlaceVertical
placeVertical :: Int -> Position -> ByteString -> ByteString
placeVertical h (Position pos) content =
  let ls = BS8.lines content
      diff = max 0 (h - length ls)
      topPad = floor (pos * fromIntegral diff)
      botPad = diff - topPad
      w = if null ls then 0 else maximum (map displayWidth ls)
      emptyLine = BS8.replicate w ' '
  in BS8.unlines $ replicate topPad emptyLine ++ ls ++ replicate botPad emptyLine

-- * Utilities

-- | Get the rendered width of styled content
getWidth :: ByteString -> Int
getWidth content = 
  let ls = BS8.lines content
  in if null ls then 0 else maximum (map displayWidth ls)

-- | Get the rendered height of styled content
getHeight :: ByteString -> Int
getHeight = length . BS8.lines

-- | Check if background appears dark (for adaptive colors)
hasDarkBackground :: Style -> Bool
hasDarkBackground _ = True  -- TODO: Implement based on background color analysis

-- | Get width and height of rendered content
--
-- @GoRef lipgloss/size.go:Size
getSize :: ByteString -> (Int, Int)
getSize content = (getWidth content, getHeight content)

-- * Getters

-- | Get bold attribute
--
-- @GoRef lipgloss/get.go:GetBold
getBold :: Style -> Bool
getBold = styleBold

-- | Get italic attribute
getItalic :: Style -> Bool
getItalic = styleItalic

-- | Get underline attribute
getUnderline :: Style -> Bool
getUnderline = styleUnderline

-- | Get strikethrough attribute
getStrikethrough :: Style -> Bool
getStrikethrough = styleStrikethrough

-- | Get blink attribute
getBlink :: Style -> Bool
getBlink = styleBlink

-- | Get reverse attribute
getReverse :: Style -> Bool
getReverse = styleReverse

-- | Get faint attribute
getFaint :: Style -> Bool
getFaint = styleFaint

-- | Get width setting
getWidth' :: Style -> Maybe Int
getWidth' = styleWidth

-- | Get height setting
getHeight' :: Style -> Maybe Int
getHeight' = styleHeight

-- | Get max width setting
getMaxWidth :: Style -> Maybe Int
getMaxWidth = styleMaxWidth

-- | Get max height setting
getMaxHeight :: Style -> Maybe Int
getMaxHeight = styleMaxHeight

-- | Get top margin
getMarginTop :: Style -> Int
getMarginTop = styleMarginTop

-- | Get bottom margin
getMarginBottom :: Style -> Int
getMarginBottom = styleMarginBottom

-- | Get left margin
getMarginLeft :: Style -> Int
getMarginLeft = styleMarginLeft

-- | Get right margin
getMarginRight :: Style -> Int
getMarginRight = styleMarginRight

-- | Get top padding
getPaddingTop :: Style -> Int
getPaddingTop = stylePaddingTop

-- | Get bottom padding
getPaddingBottom :: Style -> Int
getPaddingBottom = stylePaddingBottom

-- | Get left padding
getPaddingLeft :: Style -> Int
getPaddingLeft = stylePaddingLeft

-- | Get right padding
getPaddingRight :: Style -> Int
getPaddingRight = stylePaddingRight

-- | Get inline mode
getInline :: Style -> Bool
getInline = styleInline

-- | Get tab width
getTabWidth :: Style -> Int
getTabWidth = styleTabWidth

-- | Get top border enabled
getBorderTop :: Style -> Bool
getBorderTop s = let (t, _, _, _) = styleBorderEnabled s in t

-- | Get bottom border enabled
getBorderBottom :: Style -> Bool
getBorderBottom s = let (_, _, b, _) = styleBorderEnabled s in b

-- | Get left border enabled
getBorderLeft :: Style -> Bool
getBorderLeft s = let (_, _, _, l) = styleBorderEnabled s in l

-- | Get right border enabled
getBorderRight :: Style -> Bool
getBorderRight s = let (_, r, _, _) = styleBorderEnabled s in r

-- | Get border style
getBorderStyle :: Style -> Border
getBorderStyle = styleBorder

-- * Unsetters

-- | Unset bold attribute
--
-- @GoRef lipgloss/unset.go:UnsetBold
unsetBold :: Style -> Style
unsetBold s = s { styleBold = False }

-- | Unset italic attribute
unsetItalic :: Style -> Style
unsetItalic s = s { styleItalic = False }

-- | Unset underline attribute
unsetUnderline :: Style -> Style
unsetUnderline s = s { styleUnderline = False }

-- | Unset strikethrough attribute
unsetStrikethrough :: Style -> Style
unsetStrikethrough s = s { styleStrikethrough = False }

-- | Unset blink attribute
unsetBlink :: Style -> Style
unsetBlink s = s { styleBlink = False }

-- | Unset reverse attribute
unsetReverse :: Style -> Style
unsetReverse s = s { styleReverse = False }

-- | Unset faint attribute
unsetFaint :: Style -> Style
unsetFaint s = s { styleFaint = False }

-- | Unset width
unsetWidth :: Style -> Style
unsetWidth s = s { styleWidth = Nothing }

-- | Unset height
unsetHeight :: Style -> Style
unsetHeight s = s { styleHeight = Nothing }

-- | Unset max width
unsetMaxWidth :: Style -> Style
unsetMaxWidth s = s { styleMaxWidth = Nothing }

-- | Unset max height
unsetMaxHeight :: Style -> Style
unsetMaxHeight s = s { styleMaxHeight = Nothing }

-- | Unset all margins
unsetMargins :: Style -> Style
unsetMargins s = s 
  { styleMarginTop = 0
  , styleMarginBottom = 0
  , styleMarginLeft = 0
  , styleMarginRight = 0
  }

-- | Unset all padding
unsetPadding :: Style -> Style
unsetPadding s = s
  { stylePaddingTop = 0
  , stylePaddingBottom = 0
  , stylePaddingLeft = 0
  , stylePaddingRight = 0
  }

-- | Unset border style
unsetBorderStyle :: Style -> Style
unsetBorderStyle s = s 
  { styleBorder = noBorder
  , styleBorderEnabled = (False, False, False, False)
  }

-- * String Transform

-- | Create a style with a string value attached (for chained rendering)
--
-- @GoRef lipgloss/style.go:Style.SetString
setString :: ByteString -> Style -> (Style, ByteString)
setString str s = (s, str)

-- | Apply styles to specific rune ranges
--
-- @GoRef lipgloss/runes.go:StyleRunes
styleRunes :: Style -> ByteString -> [(Int, Int)] -> ByteString
styleRunes style content ranges =
  let attrs = buildAttrs style
  in if BS.null attrs 
     then content
     else applyRanges attrs content (sortRanges ranges)
  where
    sortRanges = id  -- Simplified - would sort by start position
    
    applyRanges :: ByteString -> ByteString -> [(Int, Int)] -> ByteString
    applyRanges _ c [] = c
    applyRanges attr c ((start, end):rs) =
      let (before, rest) = BS8.splitAt start c
          (middle, after) = BS8.splitAt (end - start) rest
          styled = before <> attr <> middle <> sgrReset
      in styled <> applyRanges attr after (map (\(s, e) -> (s - end, e - end)) rs)

-- * Renderer

-- | Renderer configuration for terminal output
--
-- @GoRef lipgloss/renderer.go:Renderer
data Renderer = Renderer
  { rendererProfile    :: !ColorProfile  -- ^ Color capability
  , rendererDarkBg     :: !Bool          -- ^ True if dark background
  , rendererOutput     :: ByteString -> IO ()  -- ^ Output function
  }

instance Show Renderer where
  show r = "Renderer { profile = " <> show (rendererProfile r) 
        <> ", darkBg = " <> show (rendererDarkBg r) <> " }"

-- | Default renderer (TrueColor, dark background, stdout)
defaultRenderer :: Renderer
defaultRenderer = Renderer
  { rendererProfile = TrueColor
  , rendererDarkBg = True
  , rendererOutput = BS.putStr
  }
