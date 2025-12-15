{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Layout
-- Description : Pure layout primitives for terminal UIs
-- License     : BSD-3-Clause
--
-- A principled layout system for terminal UIs, inspired by modern
-- UI frameworks (flexbox, SwiftUI) but adapted for character-cell
-- terminals.
--
-- == Layout Model
--
-- Layouts are trees where:
--
-- * Leaves contain content (text, styled regions)
-- * Internal nodes define arrangement (horizontal, vertical)
-- * Constraints control sizing (fixed, flexible, min/max)
--
-- == Example
--
-- @
-- import Fizz.Layout
--
-- dashboard :: Box
-- dashboard = vstack
--   [ hfixed 1 $ text "Dashboard"           -- 1-line header
--   , hstack                                 -- main area
--       [ vflex 2 $ text "Content"          -- 2/3 width
--       , vflex 1 $ text "Sidebar"          -- 1/3 width
--       ]
--   , hfixed 1 $ text "Status: OK"          -- 1-line footer
--   ]
-- @

module Fizz.Layout
  ( -- * Core Types
    Box(..)
  , Dimension(..)
  , Alignment(..)
  , Direction(..)
  
    -- * Styling Integration
  , styled
  , styledText
  
    -- * Primitives
  , text
  , space
  , fill
  
    -- * Containers
  , hstack
  , vstack
  , zstack
  
    -- * Sizing
  , hfixed
  , vfixed
  , hflex
  , vflex
  , hmin
  , vmin
  , hmax
  , vmax
  , sized
  
    -- * Alignment
  , align
  , center
  , leading
  , trailing
  
    -- * Padding & Spacing
  , pad
  , padH
  , padV
  , padLeft
  , padRight
  , padTop
  , padBottom
  , spacing
  
    -- * Layout Computation
  , Bounds(..)
  , computeBounds
  , render
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8

import qualified Fizz.Style as Style

-- | Dimension specification
data Dimension
  = Fixed !Int       -- ^ Exact size in cells
  | Flex !Int        -- ^ Flexible with weight (0 = shrink to content)
  | Min !Int         -- ^ Minimum size
  | Max !Int         -- ^ Maximum size
  | MinMax !Int !Int -- ^ Both min and max
  deriving (Show, Eq)

-- | Alignment within a container
data Alignment
  = Start    -- ^ Align to start (left/top)
  | Center   -- ^ Center
  | End      -- ^ Align to end (right/bottom)
  | Stretch  -- ^ Stretch to fill
  deriving (Show, Eq)

-- | Stack direction
data Direction = Horizontal | Vertical
  deriving (Show, Eq)

-- | A box in the layout tree
data Box
  = Text !ByteString
    -- ^ Leaf: text content
  
  | Space !Int !Int
    -- ^ Leaf: empty space (width, height)
  
  | Fill !Char
    -- ^ Leaf: fill with character
  
  | Styled !Style.Style !Box
    -- ^ Apply style to content (colors, borders, etc.)
  
  | Stack !Direction ![Box]
    -- ^ Container: stack children in direction
  
  | ZStack ![Box]
    -- ^ Container: overlay children (last on top)
  
  | Sized !(Maybe Dimension) !(Maybe Dimension) !Box
    -- ^ Constrain width and/or height
  
  | Aligned !Alignment !Alignment !Box
    -- ^ Align within available space (horizontal, vertical)
  
  | Padded !Int !Int !Int !Int !Box
    -- ^ Padding: top, right, bottom, left
  
  | Spaced !Int !Box
    -- ^ Add spacing between stack children
  deriving (Show, Eq)

-- * Primitives

-- | Text content
text :: ByteString -> Box
text = Text

-- | Empty space of given dimensions
space :: Int -> Int -> Box
space = Space

-- | Fill available space with a character
fill :: Char -> Box
fill = Fill

-- | Apply a style to a box
--
-- Styles from Fizz.Style (colors, borders, formatting) can be
-- applied to any layout box.
--
-- @
-- styled (bold <> foreground red) $ text "Error!"
-- @
styled :: Style.Style -> Box -> Box
styled = Styled

-- | Create styled text in one step
--
-- @
-- styledText (italic <> foreground cyan) "Hello"
-- @
styledText :: Style.Style -> ByteString -> Box
styledText s t = Styled s (Text t)

-- * Containers

-- | Horizontal stack (children side by side)
hstack :: [Box] -> Box
hstack = Stack Horizontal

-- | Vertical stack (children top to bottom)
vstack :: [Box] -> Box
vstack = Stack Vertical

-- | Z-stack (overlay, last child on top)
zstack :: [Box] -> Box
zstack = ZStack

-- * Sizing

-- | Fixed width
hfixed :: Int -> Box -> Box
hfixed w = Sized (Just (Fixed w)) Nothing

-- | Fixed height
vfixed :: Int -> Box -> Box
vfixed h = Sized Nothing (Just (Fixed h))

-- | Flexible width with weight
hflex :: Int -> Box -> Box
hflex w = Sized (Just (Flex w)) Nothing

-- | Flexible height with weight
vflex :: Int -> Box -> Box
vflex h = Sized Nothing (Just (Flex h))

-- | Minimum width
hmin :: Int -> Box -> Box
hmin w = Sized (Just (Min w)) Nothing

-- | Minimum height
vmin :: Int -> Box -> Box
vmin h = Sized Nothing (Just (Min h))

-- | Maximum width
hmax :: Int -> Box -> Box
hmax w = Sized (Just (Max w)) Nothing

-- | Maximum height
vmax :: Int -> Box -> Box
vmax h = Sized Nothing (Just (Max h))

-- | Set both width and height constraints
sized :: Maybe Dimension -> Maybe Dimension -> Box -> Box
sized = Sized

-- * Alignment

-- | Align within available space
align :: Alignment -> Alignment -> Box -> Box
align = Aligned

-- | Center both horizontally and vertically
center :: Box -> Box
center = Aligned Center Center

-- | Align to leading edge (left/top)
leading :: Box -> Box
leading = Aligned Start Start

-- | Align to trailing edge (right/bottom)
trailing :: Box -> Box
trailing = Aligned End End

-- * Padding & Spacing

-- | Padding on all sides
pad :: Int -> Box -> Box
pad n = Padded n n n n

-- | Horizontal padding (left and right)
padH :: Int -> Box -> Box
padH n = Padded 0 n 0 n

-- | Vertical padding (top and bottom)
padV :: Int -> Box -> Box
padV n = Padded n 0 n 0

-- | Padding on left only
padLeft :: Int -> Box -> Box
padLeft n = Padded 0 0 0 n

-- | Padding on right only
padRight :: Int -> Box -> Box
padRight n = Padded 0 n 0 0

-- | Padding on top only
padTop :: Int -> Box -> Box
padTop n = Padded n 0 0 0

-- | Padding on bottom only
padBottom :: Int -> Box -> Box
padBottom n = Padded 0 0 n 0

-- | Add spacing between children in a stack
spacing :: Int -> Box -> Box
spacing = Spaced

-- * Layout Computation

-- | Computed bounds after layout
data Bounds = Bounds
  { boundsX      :: !Int
  , boundsY      :: !Int
  , boundsWidth  :: !Int
  , boundsHeight :: !Int
  } deriving (Show, Eq)

-- | Compute bounds for a box given available space
computeBounds :: Int -> Int -> Box -> [(Box, Bounds)]
computeBounds width height box = computeAt 0 0 width height box

-- | Internal: compute bounds at a position
computeAt :: Int -> Int -> Int -> Int -> Box -> [(Box, Bounds)]
computeAt x y w h box = case box of
  Text _ -> [(box, Bounds x y w h)]
  Space _ _ -> [(box, Bounds x y w h)]
  Fill _ -> [(box, Bounds x y w h)]
  
  Styled _ child ->
    -- Style wrapper passes through to child, style applied at render
    let childBounds = computeAt x y w h child
    in [(box, Bounds x y w h)] ++ childBounds
  
  Stack Horizontal children ->
    layoutHStack x y w h children
  
  Stack Vertical children ->
    layoutVStack x y w h children
  
  ZStack children ->
    concatMap (computeAt x y w h) children
  
  Sized mw mh child ->
    let w' = applyDimension w mw
        h' = applyDimension h mh
    in computeAt x y w' h' child
  
  Aligned ha va child ->
    let childBounds = computeAt 0 0 w h child
        (cw, ch) = contentSize childBounds
        x' = alignOffset ha w cw
        y' = alignOffset va h ch
    in map (offsetBounds x' y') childBounds
  
  Padded t r b l child ->
    let innerW = max 0 (w - l - r)
        innerH = max 0 (h - t - b)
    in map (offsetBounds (x + l) (y + t)) $ 
       computeAt 0 0 innerW innerH child
  
  Spaced _ child ->
    computeAt x y w h child  -- Spacing handled in stack layout

-- | Layout horizontal stack
layoutHStack :: Int -> Int -> Int -> Int -> [Box] -> [(Box, Bounds)]
layoutHStack _ _ _ _ [] = []
layoutHStack x y w h children =
  let widths = distributeSpace w (map (getWidthReq w) children)
      go _ [] _ = []
      go cx (child:rest) (cw:ws) =
        let childBounds = computeAt cx y cw h child
        in childBounds ++ go (cx + cw) rest ws
      go _ _ [] = []
  in go x children widths

-- | Layout vertical stack
layoutVStack :: Int -> Int -> Int -> Int -> [Box] -> [(Box, Bounds)]
layoutVStack _ _ _ _ [] = []
layoutVStack x y w h children =
  let heights = distributeSpace h (map (getHeightReq h) children)
      go _ [] _ = []
      go cy (child:rest) (ch:hs) =
        let childBounds = computeAt x cy w ch child
        in childBounds ++ go (cy + ch) rest hs
      go _ _ [] = []
  in go y children heights

-- | Get width requirement for a box
getWidthReq :: Int -> Box -> Dimension
getWidthReq _ (Sized (Just d) _ _) = d
getWidthReq _ (Text bs) = Fixed (BS8.length bs)
getWidthReq _ (Space w _) = Fixed w
getWidthReq available (Styled _ child) = getWidthReq available child
getWidthReq _ _ = Flex 1

-- | Get height requirement for a box
getHeightReq :: Int -> Box -> Dimension
getHeightReq _ (Sized _ (Just d) _) = d
getHeightReq _ (Text _) = Fixed 1
getHeightReq _ (Space _ h) = Fixed h
getHeightReq available (Styled _ child) = getHeightReq available child
getHeightReq _ _ = Flex 1

-- | Distribute space among dimensions
distributeSpace :: Int -> [Dimension] -> [Int]
distributeSpace total dims =
  let fixed = sum [n | Fixed n <- dims]
      flexTotal = sum [w | Flex w <- dims, w > 0]
      remaining = max 0 (total - fixed)
      
      allocate (Fixed n) = n
      allocate (Flex w) 
        | flexTotal > 0 = (remaining * w) `div` flexTotal
        | otherwise = 0
      allocate (Min n) = n
      allocate (Max n) = min n remaining
      allocate (MinMax lo hi) = min hi (max lo remaining)
  in map allocate dims

-- | Apply a dimension constraint
applyDimension :: Int -> Maybe Dimension -> Int
applyDimension available Nothing = available
applyDimension available (Just dim) = case dim of
  Fixed n -> n
  Flex _ -> available
  Min n -> max n available
  Max n -> min n available
  MinMax lo hi -> min hi (max lo available)

-- | Get content size from bounds
contentSize :: [(Box, Bounds)] -> (Int, Int)
contentSize [] = (0, 0)
contentSize bounds =
  let maxX = maximum $ map (\(_, b) -> boundsX b + boundsWidth b) bounds
      maxY = maximum $ map (\(_, b) -> boundsY b + boundsHeight b) bounds
  in (maxX, maxY)

-- | Offset all bounds by dx, dy
offsetBounds :: Int -> Int -> (Box, Bounds) -> (Box, Bounds)
offsetBounds dx dy (box, b) = 
  (box, b { boundsX = boundsX b + dx, boundsY = boundsY b + dy })

-- | Calculate alignment offset
alignOffset :: Alignment -> Int -> Int -> Int
alignOffset Start _ _ = 0
alignOffset Center available content = (available - content) `div` 2
alignOffset End available content = available - content
alignOffset Stretch _ _ = 0

-- | Render a box to a 2D character grid
render :: Int -> Int -> Box -> [[Char]]
render width height box =
  let bounds = computeBounds width height box
      grid = replicate height (replicate width ' ')
  in foldr renderBox grid bounds

-- | Render a single box at its bounds
renderBox :: (Box, Bounds) -> [[Char]] -> [[Char]]
renderBox (Text bs, Bounds bx by bw _bh) grid =
  let content = BS8.unpack bs
      row = take bw (content ++ repeat ' ')
  in updateRow by bx row grid
renderBox (Fill c, Bounds bx by bw bh) grid =
  foldr (\y g -> updateRow y bx (replicate bw c) g) grid [by..by+bh-1]
renderBox (Space _ _, _) grid = grid
renderBox (Styled _style child, bounds) grid =
  -- For now, styled boxes render their children
  -- Full implementation would apply ANSI sequences
  renderBox (child, bounds) grid
renderBox _ grid = grid  -- Containers don't render directly

-- | Update a row in the grid
updateRow :: Int -> Int -> [Char] -> [[Char]] -> [[Char]]
updateRow y x content grid
  | y < 0 || y >= length grid = grid
  | otherwise = 
      case splitAt y grid of
        (before, row:after) ->
          let newRow = take x row ++ content ++ drop (x + length content) row
          in before ++ [newRow] ++ after
        (_, []) -> grid  -- Shouldn't happen given the guard, but makes pattern exhaustive

