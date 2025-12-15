{-# LANGUAGE StrictData #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Regions
-- Description : Concurrent region management with tree-based layout
-- License     : BSD-3-Clause
--
-- Inspired by [concurrent-output](https://hackage.haskell.org/package/concurrent-output-1.10.21)
-- but using a principled tree-based layout mechanism similar to modern UI frameworks
-- (flexbox, SwiftUI stacks).
--
-- == Layout Model
--
-- Layouts form a tree where leaves are updatable regions and internal nodes
-- define how children are arranged:
--
-- @
-- Layout = Leaf Region
--        | Horizontal [Layout]  -- children side by side
--        | Vertical [Layout]    -- children stacked vertically
--        | Fixed Size Layout    -- fixed width/height constraint
--        | Flex Weight Layout   -- proportional sizing
--        | Scroll Layout        -- scrollable overflow
-- @
--
-- == Example
--
-- @
-- myLayout :: Layout
-- myLayout = vertical
--   [ fixed 1 $ leaf headerRegion      -- 1-line header
--   , flex 1 $ horizontal              -- main area (flexible)
--       [ flex 2 $ leaf contentRegion  -- 2/3 width
--       , flex 1 $ leaf sidebarRegion  -- 1/3 width
--       ]
--   , fixed 1 $ leaf statusRegion      -- 1-line status bar
--   ]
-- @
--
-- == Concurrent Updates
--
-- Each leaf 'Region' can be updated from any thread via STM. The layout
-- system handles reconciliation and repainting automatically.

module Fizz.Regions
  ( -- * Layout Tree
    Layout(..)
  , Region
  , RegionId

    -- * Layout Combinators
  , leaf
  , horizontal
  , vertical
  , fixed
  , flex
  , scroll
  , empty

    -- * Size Constraints
  , Size(..)
  , Constraint(..)

    -- * Running Layouts
  , withLayout
  , withLayoutOpts
  , LayoutHandle
  , LayoutOptions(..)
  , defaultLayoutOptions

    -- * Region Operations (thread-safe)
  , setRegion
  , modifyRegion
  , getRegion
  , clearRegion

    -- * Creating Dynamic Regions
  , newRegion
  , newRegionWithContent

    -- * Layout Queries
  , layoutSize
  , regionBounds
  , Bounds(..)

    -- * Re-rendering
  , refresh
  , refreshAsync
  
    -- * Scroll Control
  , scrollTo
  , scrollBy
  , getScrollOffset
  ) where

import Control.Concurrent (forkIO, ThreadId, killThread)
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad (when, forM_, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.IORef
import System.IO (Handle, stdout, hFlush)
import System.Posix.Signals (installHandler, Handler(..), Signal)
import qualified System.Console.Terminal.Size as TS

import qualified Fizz.Sequence as Seq

-- | SIGWINCH signal for terminal resize (28 on most Unix systems)
sigWINCH :: Signal
sigWINCH = 28

-- | Unique identifier for a region
newtype RegionId = RegionId Int
  deriving (Show, Eq, Ord)

-- | A leaf region that can be updated concurrently
data Region = Region
  { regionIdent    :: !RegionId
  , regionContent  :: !(TVar ByteString)
  , regionScroll   :: !(TVar Int)  -- ^ Vertical scroll offset
  , regionDirty    :: !(TVar Bool) -- ^ Needs redraw
  }

-- | Size specification
data Size
  = Absolute !Int      -- ^ Fixed number of cells/lines
  | Relative !Double   -- ^ Fraction of parent (0.0 - 1.0)
  | Auto               -- ^ Size to content
  deriving (Show, Eq)

-- | Layout constraint
data Constraint = Constraint
  { constraintMin :: !(Maybe Int)
  , constraintMax :: !(Maybe Int)
  } deriving (Show, Eq)

-- | The layout tree
--
-- Describes how regions are arranged on screen. Internal nodes define
-- arrangement; leaves are the actual updatable regions.
data Layout
  = Leaf !Region
    -- ^ A single updatable region
  
  | Horizontal ![Layout]
    -- ^ Children arranged side by side (left to right)
  
  | Vertical ![Layout]
    -- ^ Children stacked vertically (top to bottom)
  
  | Fixed !Int !Layout
    -- ^ Fixed size (width for H children, height for V children)
  
  | Flex !Int !Layout
    -- ^ Flexible sizing with weight (higher = more space)
  
  | Scroll !Layout
    -- ^ Scrollable content area (content can exceed bounds)
  
  | Constrained !Constraint !Layout
    -- ^ Apply min/max constraints
  
  | Empty
    -- ^ Empty placeholder (takes no space)

-- | Computed bounds for a region after layout
data Bounds = Bounds
  { boundsX      :: !Int
  , boundsY      :: !Int
  , boundsWidth  :: !Int
  , boundsHeight :: !Int
  } deriving (Show, Eq)

-- | Layout options
data LayoutOptions = LayoutOptions
  { loOutput          :: !Handle
  , loAutoRefresh     :: !Bool    -- ^ Auto-refresh when regions change
  , loResizeHandler   :: !Bool    -- ^ Handle terminal resize
  , loHideCursor      :: !Bool    -- ^ Hide cursor during rendering
  , loDebug           :: !Bool    -- ^ Show debug borders
  } deriving (Show)

-- | Default layout options
defaultLayoutOptions :: LayoutOptions
defaultLayoutOptions = LayoutOptions
  { loOutput = stdout
  , loAutoRefresh = True
  , loResizeHandler = True
  , loHideCursor = True
  , loDebug = False
  }

-- | Handle for managing a running layout
data LayoutHandle = LayoutHandle
  { lhLayout      :: !(TVar Layout)
  , lhRegions     :: !(TVar (Map RegionId Region))
  , lhBounds      :: !(TVar (Map RegionId Bounds))
  , lhNextId      :: !(TVar Int)
  , lhOutput      :: !Handle
  , lhWidth       :: !(TVar Int)
  , lhHeight      :: !(TVar Int)
  , lhActive      :: !(TVar Bool)
  , lhOptions     :: !LayoutOptions
  , lhWatcher     :: !(IORef (Maybe ThreadId))
  }

-- * Layout Combinators

-- | Create a leaf node from a region
leaf :: Region -> Layout
leaf = Leaf

-- | Arrange children horizontally (side by side)
horizontal :: [Layout] -> Layout
horizontal = Horizontal

-- | Arrange children vertically (stacked)
vertical :: [Layout] -> Layout
vertical = Vertical

-- | Fixed size container
-- For horizontal parents: fixes width
-- For vertical parents: fixes height
fixed :: Int -> Layout -> Layout
fixed = Fixed

-- | Flexible size with weight
-- Space is distributed proportionally by weight
flex :: Int -> Layout -> Layout
flex = Flex

-- | Scrollable container
scroll :: Layout -> Layout
scroll = Scroll

-- | Empty placeholder
empty :: Layout
empty = Empty

-- * Running Layouts

-- | Run an action with a managed layout using default options
withLayout :: Layout -> (LayoutHandle -> IO a) -> IO a
withLayout = withLayoutOpts defaultLayoutOptions

-- | Run an action with a managed layout
withLayoutOpts :: LayoutOptions -> Layout -> (LayoutHandle -> IO a) -> IO a
withLayoutOpts opts initialLayout action = do
  -- Get initial terminal size
  msize <- TS.size
  let (w, h) = case msize of
        Just (TS.Window height width) -> (width, height)
        Nothing -> (80, 24)
  
  handle <- atomically $ do
    layoutVar <- newTVar initialLayout
    regionsVar <- newTVar Map.empty
    boundsVar <- newTVar Map.empty
    nextIdVar <- newTVar 0
    widthVar <- newTVar w
    heightVar <- newTVar h
    activeVar <- newTVar True
    pure LayoutHandle
      { lhLayout = layoutVar
      , lhRegions = regionsVar
      , lhBounds = boundsVar
      , lhNextId = nextIdVar
      , lhOutput = loOutput opts
      , lhWidth = widthVar
      , lhHeight = heightVar
      , lhActive = activeVar
      , lhOptions = opts
      , lhWatcher = undefined  -- Will be set below
      }
  
  watcherRef <- newIORef Nothing
  let handle' = handle { lhWatcher = watcherRef }
  
  -- Setup
  let setup = do
        when (loHideCursor opts) $
          BS.hPut (loOutput opts) Seq.hideCursor
        
        -- Install resize handler
        when (loResizeHandler opts) $ do
          void $ installHandler sigWINCH (Catch $ handleResize handle') Nothing
        
        -- Start auto-refresh watcher if enabled
        when (loAutoRefresh opts) $ do
          tid <- forkIO $ regionWatcher handle'
          writeIORef watcherRef (Just tid)
        
        -- Initial render
        refresh handle'
  
  -- Cleanup
  let cleanup = do
        atomically $ writeTVar (lhActive handle') False
        
        -- Kill watcher thread
        mwatcher <- readIORef watcherRef
        forM_ mwatcher killThread
        
        when (loHideCursor opts) $
          BS.hPut (loOutput opts) Seq.showCursor
        
        hFlush (loOutput opts)
  
  bracket setup (const cleanup) $ \_ -> action handle'

-- | Handle terminal resize
handleResize :: LayoutHandle -> IO ()
handleResize lh = do
  msize <- TS.size
  case msize of
    Just (TS.Window height width) -> do
      atomically $ do
        writeTVar (lhWidth lh) width
        writeTVar (lhHeight lh) height
      refresh lh
    Nothing -> pure ()

-- | Watch for region changes and trigger redraws
regionWatcher :: LayoutHandle -> IO ()
regionWatcher lh = go
  where
    go = do
      -- Wait for any region to become dirty
      dirty <- atomically $ do
        active <- readTVar (lhActive lh)
        if not active
          then pure False
          else do
            regions <- Map.elems <$> readTVar (lhRegions lh)
            anyDirty <- or <$> mapM (readTVar . regionDirty) regions
            if anyDirty
              then pure True
              else retry
      
      when dirty $ do
        refresh lh
        go

-- * Region Operations

-- | Create a new empty region
newRegion :: LayoutHandle -> IO Region
newRegion = flip newRegionWithContent BS.empty

-- | Create a new region with initial content
newRegionWithContent :: LayoutHandle -> ByteString -> IO Region
newRegionWithContent lh content = atomically $ do
  rid <- readTVar (lhNextId lh)
  writeTVar (lhNextId lh) (rid + 1)
  contentVar <- newTVar content
  scrollVar <- newTVar 0
  dirtyVar <- newTVar True
  let region = Region
        { regionIdent = RegionId rid
        , regionContent = contentVar
        , regionScroll = scrollVar
        , regionDirty = dirtyVar
        }
  modifyTVar' (lhRegions lh) (Map.insert (RegionId rid) region)
  pure region

-- | Set region content (thread-safe)
setRegion :: Region -> ByteString -> IO ()
setRegion region content = atomically $ do
  writeTVar (regionContent region) content
  writeTVar (regionDirty region) True

-- | Modify region content atomically
modifyRegion :: Region -> (ByteString -> ByteString) -> IO ()
modifyRegion region f = atomically $ do
  modifyTVar' (regionContent region) f
  writeTVar (regionDirty region) True

-- | Get region content
getRegion :: Region -> IO ByteString
getRegion region = atomically $ readTVar (regionContent region)

-- | Clear region content
clearRegion :: Region -> IO ()
clearRegion region = setRegion region BS.empty

-- * Scroll Control

-- | Set scroll offset for a region
scrollTo :: Region -> Int -> IO ()
scrollTo region offset = atomically $ do
  writeTVar (regionScroll region) (max 0 offset)
  writeTVar (regionDirty region) True

-- | Adjust scroll offset
scrollBy :: Region -> Int -> IO ()
scrollBy region delta = atomically $ do
  current <- readTVar (regionScroll region)
  writeTVar (regionScroll region) (max 0 (current + delta))
  writeTVar (regionDirty region) True

-- | Get current scroll offset
getScrollOffset :: Region -> IO Int
getScrollOffset region = atomically $ readTVar (regionScroll region)

-- * Layout Queries

-- | Get current layout dimensions
layoutSize :: LayoutHandle -> IO (Int, Int)
layoutSize lh = atomically $ do
  w <- readTVar (lhWidth lh)
  h <- readTVar (lhHeight lh)
  pure (w, h)

-- | Get computed bounds for a region (after layout)
regionBounds :: LayoutHandle -> Region -> IO (Maybe Bounds)
regionBounds lh region = atomically $ do
  bounds <- readTVar (lhBounds lh)
  pure $ Map.lookup (regionIdent region) bounds

-- * Rendering

-- | Force a refresh of the entire layout
refresh :: LayoutHandle -> IO ()
refresh lh = do
  (_w, _h, _layout, allBounds) <- atomically $ do
    w <- readTVar (lhWidth lh)
    h <- readTVar (lhHeight lh)
    layout <- readTVar (lhLayout lh)
    
    -- Compute layout
    let allBounds = computeLayout w h layout
        boundsMap = Map.fromList [(regionIdent r, b) | (r, b) <- allBounds]
    
    writeTVar (lhBounds lh) boundsMap
    
    -- Mark all regions as clean
    regions <- Map.elems <$> readTVar (lhRegions lh)
    forM_ regions $ \r -> writeTVar (regionDirty r) False
    
    pure (w, h, layout, allBounds)
  
  -- Clear screen
  BS.hPut (lhOutput lh) Seq.clearScreen
  BS.hPut (lhOutput lh) Seq.cursorHome
  
  -- Render each region at its computed position
  forM_ allBounds $ \(region, bounds) -> do
    renderRegion lh region bounds
  
  hFlush (lhOutput lh)

-- | Refresh asynchronously
refreshAsync :: LayoutHandle -> IO ()
refreshAsync lh = void $ forkIO $ refresh lh

-- | Render a single region at its bounds
renderRegion :: LayoutHandle -> Region -> Bounds -> IO ()
renderRegion lh region Bounds{..} = do
  content <- atomically $ readTVar (regionContent region)
  scrollOffset <- atomically $ readTVar (regionScroll region)
  
  let contentLines = BS8.lines content
      -- Apply scroll offset
      visibleLines = take boundsHeight $ drop scrollOffset contentLines
  
  -- Render each line
  forM_ (zip [0..] visibleLines) $ \(lineIdx, lineContent) -> do
    let y = boundsY + lineIdx
    when (y < boundsY + boundsHeight) $ do
      -- Move cursor to position
      BS.hPut (lhOutput lh) (Seq.cursorPosition (boundsY + lineIdx + 1) (boundsX + 1))
      -- Truncate line to fit width
      let truncated = BS.take boundsWidth lineContent
          padding = BS.replicate (boundsWidth - BS.length truncated) 0x20  -- space
      BS.hPut (lhOutput lh) truncated
      BS.hPut (lhOutput lh) padding

-- | Internal: compute layout bounds
computeLayout :: Int -> Int -> Layout -> [(Region, Bounds)]
computeLayout width height = go 0 0 width height
  where
    go x y w h layout = case layout of
      Empty -> []
      
      Leaf region -> 
        [(region, Bounds x y w h)]
      
      Horizontal children ->
        layoutHorizontal x y w h children
      
      Vertical children ->
        layoutVertical x y w h children
      
      Fixed size child ->
        go x y size h child
      
      Flex _weight child ->
        go x y w h child  -- Weight handled by parent
      
      Scroll child ->
        go x y w h child  -- Scroll is transparent for layout
      
      Constrained constraint child ->
        let w' = applyConstraint (constraintMin constraint) (constraintMax constraint) w
            h' = applyConstraint (constraintMin constraint) (constraintMax constraint) h
        in go x y w' h' child
    
    applyConstraint mmin mmax val =
      case (mmin, mmax) of
        (Just minV, Just maxV) -> max minV (min maxV val)
        (Just minV, Nothing) -> max minV val
        (Nothing, Just maxV) -> min maxV val
        (Nothing, Nothing) -> val
    
    -- Layout children horizontally
    layoutHorizontal _ _ _ _ [] = []
    layoutHorizontal x y w h children =
      let (fixedTotal, flexTotal) = analyzeChildren children
          remainingWidth = max 0 (w - fixedTotal)
          
          layoutChild _ [] = []
          layoutChild xPos (c:cs) =
            let cWidth = childWidthH c remainingWidth flexTotal
                childBounds = go xPos y cWidth h c
            in childBounds ++ layoutChild (xPos + cWidth) cs
      in layoutChild x children
    
    -- Layout children vertically
    layoutVertical _ _ _ _ [] = []
    layoutVertical x y w h children =
      let (fixedTotal, flexTotal) = analyzeChildren children
          remainingHeight = max 0 (h - fixedTotal)
          
          layoutChild _ [] = []
          layoutChild yPos (c:cs) =
            let cHeight = childHeightV c remainingHeight flexTotal
                childBounds = go x yPos w cHeight c
            in childBounds ++ layoutChild (yPos + cHeight) cs
      in layoutChild y children
    
    -- Analyze children for fixed/flex totals
    analyzeChildren children =
      let fixedSum = sum [n | Fixed n _ <- children]
          flexSum = sum [w | Flex w _ <- children] + 
                    length [() | c <- children, isImplicitFlex c]
      in (fixedSum, flexSum)
    
    isImplicitFlex (Fixed _ _) = False
    isImplicitFlex (Flex _ _) = False
    isImplicitFlex _ = True
    
    -- Get child width for horizontal layout
    childWidthH (Fixed n _) _ _ = n
    childWidthH (Flex w _) remaining total = 
      if total > 0 then (remaining * w) `div` total else 0
    childWidthH _ remaining total =
      if total > 0 then remaining `div` total else 0
    
    -- Get child height for vertical layout
    childHeightV (Fixed n _) _ _ = n
    childHeightV (Flex w _) remaining total = 
      if total > 0 then (remaining * w) `div` total else 0
    childHeightV _ remaining total =
      if total > 0 then remaining `div` total else 0
