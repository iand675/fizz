{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Bubbles.Viewport
-- Description : Scrollable viewport component
-- License     : BSD-3-Clause
--
-- Scrollable content viewport. Port of bubbles/viewport.

module Hex.Bubbles.Viewport
  ( -- * Types
    Viewport
  , ViewportMsg(..)

    -- * Construction
  , newViewport

    -- * Accessors
  , content
  , yOffset
  , xOffset
  , width
  , height
  , atTop
  , atBottom

    -- * Modification
  , setContent
  , setDimensions

    -- * Update
  , update

    -- * View
  , view
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | A scrollable viewport
data Viewport = Viewport
  { vpContent :: !Text      -- ^ The full content
  , vpYOffset :: !Int       -- ^ Vertical scroll offset (lines)
  , vpXOffset :: !Int       -- ^ Horizontal scroll offset (columns)
  , vpWidth   :: !Int       -- ^ Visible width
  , vpHeight  :: !Int       -- ^ Visible height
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
  deriving (Show, Eq)

-- | Create a new viewport
newViewport :: Int -> Int -> Viewport
newViewport w h = Viewport
  { vpContent = T.empty
  , vpYOffset = 0
  , vpXOffset = 0
  , vpWidth = w
  , vpHeight = h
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

-- | Check if at top
atTop :: Viewport -> Bool
atTop vp = vpYOffset vp == 0

-- | Check if at bottom
atBottom :: Viewport -> Bool
atBottom vp = vpYOffset vp >= contentLines vp - vpHeight vp

-- | Count content lines
contentLines :: Viewport -> Int
contentLines vp = length (T.lines (vpContent vp))

-- | Set content
setContent :: Text -> Viewport -> Viewport
setContent c vp = vp { vpContent = c, vpYOffset = 0, vpXOffset = 0 }

-- | Set dimensions
setDimensions :: Int -> Int -> Viewport -> Viewport
setDimensions w h vp = vp { vpWidth = w, vpHeight = h }

-- | Update the viewport
update :: ViewportMsg -> Viewport -> Viewport
update msg vp = case msg of
  ScrollUp n -> scrollY (-n) vp
  ScrollDown n -> scrollY n vp
  ScrollLeft n -> scrollX (-n) vp
  ScrollRight n -> scrollX n vp
  ScrollToTop -> vp { vpYOffset = 0 }
  ScrollToBottom -> vp { vpYOffset = max 0 (contentLines vp - vpHeight vp) }
  SetContent c -> setContent c vp
  SetDimensions w h -> setDimensions w h vp

-- | Scroll vertically
scrollY :: Int -> Viewport -> Viewport
scrollY delta vp =
  let
    maxY = max 0 (contentLines vp - vpHeight vp)
    newY = max 0 (min maxY (vpYOffset vp + delta))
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
view :: Viewport -> ByteString
view vp =
  let
    allLines = T.lines (vpContent vp)
    visibleLines = take (vpHeight vp) (drop (vpYOffset vp) allLines)
    -- Horizontal scrolling and width truncation
    processLine line =
      let dropped = T.drop (vpXOffset vp) line
          truncated = T.take (vpWidth vp) dropped
      in truncated
    processed = fmap processLine visibleLines
    output = T.unlines processed
  in
    TE.encodeUtf8 output

