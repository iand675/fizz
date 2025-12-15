{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Fizz.Bubbles.Viewport
-- Description : Scrollable viewport component
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/viewport/viewport.go
--
-- Scrollable content viewport with vertical and horizontal scrolling,
-- mouse wheel support, and configurable behavior.

module Fizz.Bubbles.Viewport
  ( -- * Types
    Viewport
  , ViewportMsg(..)

    -- * Construction
    -- | @GoRef bubbles/viewport/viewport.go:New
  , newViewport

    -- * Accessors
    -- | @GoRef bubbles/viewport/viewport.go:Model.Content
  , content
    -- | @GoRef bubbles/viewport/viewport.go:Model.YOffset
  , yOffset
    -- | @GoRef bubbles/viewport/viewport.go:Model.XOffset
  , xOffset
    -- | @GoRef bubbles/viewport/viewport.go:Model.Width
  , width
    -- | @GoRef bubbles/viewport/viewport.go:Model.Height
  , height
    -- | @GoRef bubbles/viewport/viewport.go:Model.AtTop
  , atTop
    -- | @GoRef bubbles/viewport/viewport.go:Model.AtBottom
  , atBottom
    -- | @GoRef bubbles/viewport/viewport.go:Model.TotalLineCount
  , totalLineCount
    -- | @GoRef bubbles/viewport/viewport.go:Model.VisibleLineCount
  , visibleLineCount
    -- | @GoRef bubbles/viewport/viewport.go:visibleLines
  , visibleLines
    -- | @GoRef bubbles/viewport/viewport.go:longestLineWidth
  , longestLineWidth
    -- | @GoRef bubbles/viewport/viewport.go:Model.ScrollPercent
  , scrollPercent
    -- | @GoRef bubbles/viewport/viewport.go:Model.PastBottom
  , pastBottom

    -- * Modification
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetContent
  , setContent
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetWidth
  , setWidth
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetHeight
  , setHeight
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetDimensions
  , setDimensions
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetYOffset
  , setYOffset
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetXOffset
  , setXOffset
    -- | @GoRef bubbles/viewport/viewport.go:Model.SetHorizontalStep
  , setHorizontalStep
    -- | @GoRef bubbles/viewport/viewport.go:Model.MouseWheelDelta
  , setMouseWheelDelta
    -- | @GoRef bubbles/viewport/viewport.go:Model.MouseWheelEnabled
  , setMouseWheelEnabled
  , mouseWheelEnabled
  , mouseWheelDelta
  , horizontalStep

    -- * Scrolling
    -- | @GoRef bubbles/viewport/viewport.go:Model.LineDown
  , lineDown
    -- | @GoRef bubbles/viewport/viewport.go:Model.LineUp
  , lineUp
    -- | @GoRef bubbles/viewport/viewport.go:Model.HalfViewDown
  , halfViewDown
    -- | @GoRef bubbles/viewport/viewport.go:Model.HalfViewUp
  , halfViewUp
    -- | @GoRef bubbles/viewport/viewport.go:Model.ViewDown
  , viewDown
    -- | @GoRef bubbles/viewport/viewport.go:Model.ViewUp
  , viewUp
    -- | @GoRef bubbles/viewport/viewport.go:Model.GotoTop
  , gotoTop
    -- | @GoRef bubbles/viewport/viewport.go:Model.GotoBottom
  , gotoBottom

    -- * Update
    -- | @GoRef bubbles/viewport/viewport.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/viewport/viewport.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | A scrollable viewport
--
-- @GoRef bubbles/viewport/viewport.go:Model
data Viewport = Viewport
  { vpContent           :: !Text      -- ^ The full content
  , vpYOffset           :: !Int       -- ^ Vertical scroll offset (lines)
  , vpXOffset           :: !Int       -- ^ Horizontal scroll offset (columns)
  , vpWidth             :: !Int       -- ^ Visible width
  , vpHeight            :: !Int       -- ^ Visible height
  , vpHorizontalStep    :: !Int       -- ^ Horizontal scroll step
  , vpMouseWheelEnabled :: !Bool      -- ^ Mouse wheel scrolling enabled
  , vpMouseWheelDelta   :: !Int       -- ^ Lines to scroll per mouse wheel event
  } deriving (Show, Eq)

-- | Viewport messages
data ViewportMsg
  = ScrollUp !Int
  | ScrollDown !Int
  | ScrollLeft !Int
  | ScrollRight !Int
  | ScrollToTop
  | ScrollToBottom
  | SetContent !Text
  | SetDimensions !Int !Int
  | MouseWheelUp
  | MouseWheelDown
  deriving (Show, Eq)

-- | Create a new viewport
--
-- @GoRef bubbles/viewport/viewport.go:New
newViewport :: Int -> Int -> Viewport
newViewport w h = Viewport
  { vpContent = T.empty
  , vpYOffset = 0
  , vpXOffset = 0
  , vpWidth = w
  , vpHeight = h
  , vpHorizontalStep = 1
  , vpMouseWheelEnabled = True
  , vpMouseWheelDelta = 3
  }

-- | Get the content
content :: Viewport -> Text
content = vpContent

-- | Get vertical offset
yOffset :: Viewport -> Int
yOffset = vpYOffset

-- | Get horizontal offset
xOffset :: Viewport -> Int
xOffset = vpXOffset

-- | Get width
width :: Viewport -> Int
width = vpWidth

-- | Get height
height :: Viewport -> Int
height = vpHeight

-- | Get horizontal step
horizontalStep :: Viewport -> Int
horizontalStep = vpHorizontalStep

-- | Check if mouse wheel is enabled
mouseWheelEnabled :: Viewport -> Bool
mouseWheelEnabled = vpMouseWheelEnabled

-- | Get mouse wheel delta
mouseWheelDelta :: Viewport -> Int
mouseWheelDelta = vpMouseWheelDelta

-- | Check if at top
--
-- @GoRef bubbles/viewport/viewport.go:Model.AtTop
atTop :: Viewport -> Bool
atTop vp = vpYOffset vp == 0

-- | Check if at bottom
--
-- @GoRef bubbles/viewport/viewport.go:Model.AtBottom
atBottom :: Viewport -> Bool
atBottom vp = vpYOffset vp >= maxYOffset vp

-- | Check if scrolled past bottom
--
-- @GoRef bubbles/viewport/viewport.go:Model.PastBottom
pastBottom :: Viewport -> Bool
pastBottom vp = vpYOffset vp > maxYOffset vp

-- | Max valid Y offset
maxYOffset :: Viewport -> Int
maxYOffset vp = max 0 (totalLineCount vp - vpHeight vp)

-- | Count total content lines
--
-- @GoRef bubbles/viewport/viewport.go:Model.TotalLineCount
totalLineCount :: Viewport -> Int
totalLineCount vp = length (T.lines (vpContent vp))

-- | Count visible lines
--
-- @GoRef bubbles/viewport/viewport.go:Model.VisibleLineCount
visibleLineCount :: Viewport -> Int
visibleLineCount vp = min (vpHeight vp) (totalLineCount vp - vpYOffset vp)

-- | Get visible lines
--
-- @GoRef bubbles/viewport/viewport.go:visibleLines
visibleLines :: Viewport -> [Text]
visibleLines vp =
  let allLines = T.lines (vpContent vp)
  in take (vpHeight vp) (drop (vpYOffset vp) allLines)

-- | Get longest line width
--
-- @GoRef bubbles/viewport/viewport.go:longestLineWidth
longestLineWidth :: Viewport -> Int
longestLineWidth vp =
  let allLines = T.lines (vpContent vp)
  in if null allLines then 0 else maximum (map T.length allLines)

-- | Get scroll percentage (0.0 to 1.0)
--
-- @GoRef bubbles/viewport/viewport.go:Model.ScrollPercent
scrollPercent :: Viewport -> Double
scrollPercent vp
  | maxY == 0 = 1.0
  | otherwise = fromIntegral (vpYOffset vp) / fromIntegral maxY
  where maxY = maxYOffset vp

-- | Set content
--
-- @GoRef bubbles/viewport/viewport.go:Model.SetContent
setContent :: Text -> Viewport -> Viewport
setContent c vp = clampOffsets $ vp { vpContent = c }

-- | Set width
setWidth :: Int -> Viewport -> Viewport
setWidth w vp = vp { vpWidth = max 1 w }

-- | Set height
setHeight :: Int -> Viewport -> Viewport
setHeight h vp = clampOffsets $ vp { vpHeight = max 1 h }

-- | Set dimensions
--
-- @GoRef bubbles/viewport/viewport.go:Model.SetDimensions
setDimensions :: Int -> Int -> Viewport -> Viewport
setDimensions w h vp = clampOffsets $ vp { vpWidth = max 1 w, vpHeight = max 1 h }

-- | Set Y offset
--
-- @GoRef bubbles/viewport/viewport.go:Model.SetYOffset
setYOffset :: Int -> Viewport -> Viewport
setYOffset y vp = vp { vpYOffset = max 0 (min y (maxYOffset vp)) }

-- | Set X offset
setXOffset :: Int -> Viewport -> Viewport
setXOffset x vp = vp { vpXOffset = max 0 x }

-- | Set horizontal scroll step
--
-- @GoRef bubbles/viewport/viewport.go:Model.SetHorizontalStep
setHorizontalStep :: Int -> Viewport -> Viewport
setHorizontalStep step vp = vp { vpHorizontalStep = max 1 step }

-- | Set mouse wheel delta
setMouseWheelDelta :: Int -> Viewport -> Viewport
setMouseWheelDelta delta vp = vp { vpMouseWheelDelta = max 1 delta }

-- | Enable/disable mouse wheel scrolling
setMouseWheelEnabled :: Bool -> Viewport -> Viewport
setMouseWheelEnabled enabled vp = vp { vpMouseWheelEnabled = enabled }

-- | Clamp offsets to valid range
clampOffsets :: Viewport -> Viewport
clampOffsets vp = vp
  { vpYOffset = max 0 (min (vpYOffset vp) (maxYOffset vp))
  }

-- | Scroll down by one line
--
-- @GoRef bubbles/viewport/viewport.go:Model.LineDown
lineDown :: Int -> Viewport -> Viewport
lineDown n = scrollY n

-- | Scroll up by one line
--
-- @GoRef bubbles/viewport/viewport.go:Model.LineUp
lineUp :: Int -> Viewport -> Viewport
lineUp n = scrollY (-n)

-- | Scroll down by half view
--
-- @GoRef bubbles/viewport/viewport.go:Model.HalfViewDown
halfViewDown :: Viewport -> Viewport
halfViewDown vp = scrollY (vpHeight vp `div` 2) vp

-- | Scroll up by half view
--
-- @GoRef bubbles/viewport/viewport.go:Model.HalfViewUp
halfViewUp :: Viewport -> Viewport
halfViewUp vp = scrollY (-(vpHeight vp `div` 2)) vp

-- | Scroll down by full view
--
-- @GoRef bubbles/viewport/viewport.go:Model.ViewDown
viewDown :: Viewport -> Viewport
viewDown vp = scrollY (vpHeight vp) vp

-- | Scroll up by full view
--
-- @GoRef bubbles/viewport/viewport.go:Model.ViewUp
viewUp :: Viewport -> Viewport
viewUp vp = scrollY (-(vpHeight vp)) vp

-- | Go to top
--
-- @GoRef bubbles/viewport/viewport.go:Model.GotoTop
gotoTop :: Viewport -> Viewport
gotoTop vp = vp { vpYOffset = 0 }

-- | Go to bottom
--
-- @GoRef bubbles/viewport/viewport.go:Model.GotoBottom
gotoBottom :: Viewport -> Viewport
gotoBottom vp = vp { vpYOffset = maxYOffset vp }

-- | Update the viewport
--
-- @GoRef bubbles/viewport/viewport.go:Update
update :: ViewportMsg -> Viewport -> Viewport
update msg vp = case msg of
  ScrollUp n -> lineUp n vp
  ScrollDown n -> lineDown n vp
  ScrollLeft n -> scrollX (-n) vp
  ScrollRight n -> scrollX n vp
  ScrollToTop -> gotoTop vp
  ScrollToBottom -> gotoBottom vp
  SetContent c -> setContent c vp
  SetDimensions w h -> setDimensions w h vp
  MouseWheelUp | vpMouseWheelEnabled vp -> lineUp (vpMouseWheelDelta vp) vp
  MouseWheelDown | vpMouseWheelEnabled vp -> lineDown (vpMouseWheelDelta vp) vp
  _ -> vp

-- | Scroll vertically
scrollY :: Int -> Viewport -> Viewport
scrollY delta vp =
  let
    newY = max 0 (min (maxYOffset vp) (vpYOffset vp + delta))
  in
    vp { vpYOffset = newY }

-- | Scroll horizontally
scrollX :: Int -> Viewport -> Viewport
scrollX delta vp =
  let
    newX = max 0 (vpXOffset vp + delta)
  in
    vp { vpXOffset = newX }

-- | Render the visible portion
--
-- @GoRef bubbles/viewport/viewport.go:View
view :: Viewport -> ByteString
view vp =
  let
    allLines = T.lines (vpContent vp)
    visible = take (vpHeight vp) (drop (vpYOffset vp) allLines)
    -- Horizontal scrolling and width truncation
    processLine line =
      let dropped = T.drop (vpXOffset vp) line
          truncated = T.take (vpWidth vp) dropped
      in truncated
    processed = fmap processLine visible
    output = T.unlines processed
  in
    TE.encodeUtf8 output
