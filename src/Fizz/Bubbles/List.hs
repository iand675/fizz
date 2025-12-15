{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Fizz.Bubbles.List
-- Description : Selectable list component with filtering
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/list/list.go
--
-- A feature-rich list component for browsing items with optional filtering,
-- pagination, help, status messages, and customizable rendering.

module Fizz.Bubbles.List
  ( -- * Types
    List
  , ListMsg(..)
  , FilterState(..)
  , Item(..)
  , Styles(..)
  , DefaultItemStyles(..)

    -- * Construction
    -- | @GoRef bubbles/list/list.go:New
  , newList
  , newListWithDelegate
  , defaultStyles
  , defaultItemStyles

    -- * Accessors
    -- | @GoRef bubbles/list/list.go:Items
  , items
    -- | @GoRef bubbles/list/list.go:Index
  , index
    -- | @GoRef bubbles/list/list.go:Cursor
  , cursor
    -- | @GoRef bubbles/list/list.go:SelectedItem
  , selectedItem
    -- | @GoRef bubbles/list/list.go:VisibleItems
  , visibleItems
    -- | @GoRef bubbles/list/list.go:GlobalIndex
  , globalIndex
  , visible
    -- | @GoRef bubbles/list/list.go:Width
  , width
    -- | @GoRef bubbles/list/list.go:Height
  , height

    -- * Filtering
    -- | @GoRef bubbles/list/list.go:FilterState
  , filterState
    -- | @GoRef bubbles/list/list.go:FilterValue
  , filterValue
    -- | @GoRef bubbles/list/list.go:SetFilterText
  , setFilterText
    -- | @GoRef bubbles/list/list.go:SetFilterState
  , setFilterState
    -- | @GoRef bubbles/list/list.go:ResetFilter
  , resetFilter
    -- | @GoRef bubbles/list/list.go:IsFiltered
  , isFiltered
    -- | @GoRef bubbles/list/list.go:SettingFilter
  , settingFilter
    -- | @GoRef bubbles/list/list.go:FilteringEnabled
  , filteringEnabled
    -- | @GoRef bubbles/list/list.go:SetFilteringEnabled
  , setFilteringEnabled
    -- | @GoRef bubbles/list/list.go:MatchesForItem
  , matchesForItem

    -- * Item Modification
    -- | @GoRef bubbles/list/list.go:SetItems
  , setItems
    -- | @GoRef bubbles/list/list.go:InsertItem
  , insertItem
    -- | @GoRef bubbles/list/list.go:RemoveItem
  , removeItem
    -- | @GoRef bubbles/list/list.go:SetItem
  , setItem
    -- | @GoRef bubbles/list/list.go:Select
  , select
  , setSelected
  , selected

    -- * Cursor Movement
    -- | @GoRef bubbles/list/list.go:CursorUp
  , cursorUp
    -- | @GoRef bubbles/list/list.go:CursorDown
  , cursorDown
    -- | @GoRef bubbles/list/list.go:NextPage
  , nextPage
    -- | @GoRef bubbles/list/list.go:PrevPage
  , prevPage
    -- | @GoRef bubbles/list/list.go:ResetSelected
  , resetSelected

    -- * Size Management
    -- | @GoRef bubbles/list/list.go:SetWidth
  , setWidth
    -- | @GoRef bubbles/list/list.go:SetHeight
  , setHeight
    -- | @GoRef bubbles/list/list.go:SetSize
  , setSize

    -- * Visibility Toggles
    -- | @GoRef bubbles/list/list.go:SetShowTitle
  , setShowTitle
  , showTitle
    -- | @GoRef bubbles/list/list.go:SetShowFilter
  , setShowFilter
  , showFilter
    -- | @GoRef bubbles/list/list.go:SetShowStatusBar
  , setShowStatusBar
  , showStatusBar
    -- | @GoRef bubbles/list/list.go:SetShowPagination
  , setShowPagination
  , showPagination
    -- | @GoRef bubbles/list/list.go:SetShowHelp
  , setShowHelp
  , showHelp

    -- * Status Bar
    -- | @GoRef bubbles/list/list.go:NewStatusMessage
  , newStatusMessage
    -- | @GoRef bubbles/list/list.go:StatusBarItemName
  , statusBarItemName
    -- | @GoRef bubbles/list/list.go:SetStatusBarItemName
  , setStatusBarItemName

    -- * Title
    -- | @GoRef bubbles/list/list.go:Title
  , title
    -- | @GoRef bubbles/list/list.go:SetTitle
  , setTitle

    -- * Spinner
    -- | @GoRef bubbles/list/list.go:StartSpinner
  , startSpinner
    -- | @GoRef bubbles/list/list.go:StopSpinner
  , stopSpinner
    -- | @GoRef bubbles/list/list.go:ToggleSpinner
  , toggleSpinner

    -- * Styles
  , setStyles
  , styles

    -- * Update
  , update

    -- * View
  , view
  , statusView
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (Vector)
import qualified Data.Vector as V

-- | Item interface - items must provide a filter value
--
-- @GoRef bubbles/list/list.go:Item
class Item a where
  -- | The value used when filtering
  filterValueOf :: a -> Text

-- | Default implementation for Text items
instance Item Text where
  filterValueOf = id

-- | Filter state
--
-- @GoRef bubbles/list/list.go:FilterState  
data FilterState
  = Unfiltered      -- ^ Not filtering
  | Filtering       -- ^ Currently entering filter
  | FilterApplied   -- ^ Filter has been applied
  deriving (Show, Eq)

-- | List styles
--
-- @GoRef bubbles/list/list.go:Styles
data Styles = Styles
  { styleTitleBar        :: Text -> Text
  , styleTitle           :: Text -> Text
  , styleSpinner         :: Text -> Text
  , styleFilterPrompt    :: Text -> Text
  , styleFilterCursor    :: Text -> Text
  , styleStatusBar       :: Text -> Text
  , styleStatusEmpty     :: Text -> Text
  , styleStatusBarInfo   :: Text -> Text
  , stylePagination      :: Text -> Text
  , styleHelp            :: Text -> Text
  , styleNoItems         :: Text -> Text
  }

-- | Default item styles
--
-- @GoRef bubbles/list/list.go:DefaultItemStyles
data DefaultItemStyles = DefaultItemStyles
  { disNormalTitle       :: Text -> Text
  , disNormalDesc        :: Text -> Text
  , disSelectedTitle     :: Text -> Text
  , disSelectedDesc      :: Text -> Text
  , disDimmedTitle       :: Text -> Text
  , disDimmedDesc        :: Text -> Text
  }

-- | Default styles
defaultStyles :: Styles
defaultStyles = Styles
  { styleTitleBar = id
  , styleTitle = id
  , styleSpinner = id
  , styleFilterPrompt = id
  , styleFilterCursor = id
  , styleStatusBar = id
  , styleStatusEmpty = id
  , styleStatusBarInfo = id
  , stylePagination = id
  , styleHelp = id
  , styleNoItems = id
  }

-- | Default item styles
defaultItemStyles :: DefaultItemStyles
defaultItemStyles = DefaultItemStyles
  { disNormalTitle = id
  , disNormalDesc = id
  , disSelectedTitle = \t -> "> " <> t
  , disSelectedDesc = \t -> "  " <> t
  , disDimmedTitle = id
  , disDimmedDesc = id
  }

-- | A selectable list with filtering
--
-- @GoRef bubbles/list/list.go:Model
data List a = List
  { listItems           :: !(Vector a)      -- ^ All items
  , listFilteredItems   :: !(Vector Int)    -- ^ Indices of filtered items
  , listSelected        :: !Int             -- ^ Currently selected index (in filtered list)
  , listOffset          :: !Int             -- ^ Scroll offset
  , listWidth           :: !Int             -- ^ Width
  , listHeight          :: !Int             -- ^ Visible height
  , listRender          :: a -> Text        -- ^ Item renderer
  , listFilterState     :: !FilterState     -- ^ Current filter state
  , listFilterText      :: !Text            -- ^ Current filter text
  , listFilteringEnabled :: !Bool           -- ^ Whether filtering is enabled
  , listTitle           :: !Text            -- ^ List title
  , listShowTitle       :: !Bool            -- ^ Show title
  , listShowFilter      :: !Bool            -- ^ Show filter
  , listShowStatusBar   :: !Bool            -- ^ Show status bar
  , listShowPagination  :: !Bool            -- ^ Show pagination
  , listShowHelp        :: !Bool            -- ^ Show help
  , listStatusMessage   :: !(Maybe Text)    -- ^ Current status message
  , listItemNameSingular :: !Text           -- ^ Singular item name (e.g., "item")
  , listItemNamePlural  :: !Text            -- ^ Plural item name (e.g., "items")
  , listSpinnerActive   :: !Bool            -- ^ Spinner running
  , listStyles          :: !Styles          -- ^ Styles
  }

instance Show a => Show (List a) where
  show l = "List { items = " <> show (listItems l) 
        <> ", selected = " <> show (listSelected l) 
        <> ", filterState = " <> show (listFilterState l) <> " }"

-- | List messages
--
-- @GoRef bubbles/list/list.go
data ListMsg
  = MoveUp
  | MoveDown
  | MoveToTop
  | MoveToBottom
  | PageUp
  | PageDown
  | SetFilter !Text
  | ApplyFilter
  | ClearFilter
  deriving (Show, Eq)

-- | Create a new list
--
-- @GoRef bubbles/list/list.go:New
newList :: (a -> Text) -> Vector a -> Int -> Int -> List a
newList render its w h = List
  { listItems = its
  , listFilteredItems = V.enumFromN 0 (V.length its)
  , listSelected = 0
  , listOffset = 0
  , listWidth = w
  , listHeight = h
  , listRender = render
  , listFilterState = Unfiltered
  , listFilterText = ""
  , listFilteringEnabled = True
  , listTitle = ""
  , listShowTitle = True
  , listShowFilter = True
  , listShowStatusBar = True
  , listShowPagination = True
  , listShowHelp = True
  , listStatusMessage = Nothing
  , listItemNameSingular = "item"
  , listItemNamePlural = "items"
  , listSpinnerActive = False
  , listStyles = defaultStyles
  }

-- | Create a new list with delegate
newListWithDelegate :: (a -> Text) -> Vector a -> Int -> Int -> List a
newListWithDelegate = newList

-- | Get all items
items :: List a -> Vector a
items = listItems

-- | Get selected index (in visible/filtered items)
--
-- @GoRef bubbles/list/list.go:Index
index :: List a -> Int
index = listSelected

-- | Alias for index
cursor :: List a -> Int
cursor = index

-- | Alias for backwards compatibility
selected :: List a -> Int
selected = listSelected

-- | Get the selected item
--
-- @GoRef bubbles/list/list.go:SelectedItem
selectedItem :: List a -> Maybe a
selectedItem l
  | V.null (listFilteredItems l) = Nothing
  | listSelected l < 0 = Nothing
  | listSelected l >= V.length (listFilteredItems l) = Nothing
  | otherwise = 
      let idx = listFilteredItems l V.! listSelected l
      in Just (listItems l V.! idx)

-- | Get visible/filtered items
--
-- @GoRef bubbles/list/list.go:VisibleItems
visibleItems :: List a -> Vector a
visibleItems l = V.map (\i -> listItems l V.! i) (listFilteredItems l)

-- | Get global index (index in unfiltered list)
--
-- @GoRef bubbles/list/list.go:GlobalIndex
globalIndex :: List a -> Int
globalIndex l
  | V.null (listFilteredItems l) = -1
  | listSelected l < 0 = -1
  | listSelected l >= V.length (listFilteredItems l) = -1
  | otherwise = listFilteredItems l V.! listSelected l

-- | Get visible range
visible :: List a -> (Int, Int)
visible l = (listOffset l, listOffset l + listHeight l)

-- | Get width
width :: List a -> Int
width = listWidth

-- | Get height
height :: List a -> Int
height = listHeight

-- | Get filter state
filterState :: List a -> FilterState
filterState = listFilterState

-- | Get filter value
filterValue :: List a -> Text
filterValue = listFilterText

-- | Set filter text
--
-- @GoRef bubbles/list/list.go:SetFilterText
setFilterText :: Text -> List a -> List a
setFilterText t l = l { listFilterText = t }

-- | Set filter state
--
-- @GoRef bubbles/list/list.go:SetFilterState
setFilterState :: FilterState -> List a -> List a
setFilterState fs l = applyFilter $ l { listFilterState = fs }

-- | Reset the filter
--
-- @GoRef bubbles/list/list.go:ResetFilter
resetFilter :: List a -> List a
resetFilter l = l
  { listFilterState = Unfiltered
  , listFilterText = ""
  , listFilteredItems = V.enumFromN 0 (V.length (listItems l))
  , listSelected = 0
  , listOffset = 0
  }

-- | Check if list is filtered
--
-- @GoRef bubbles/list/list.go:IsFiltered
isFiltered :: List a -> Bool
isFiltered l = listFilterState l == FilterApplied

-- | Check if currently setting filter
--
-- @GoRef bubbles/list/list.go:SettingFilter
settingFilter :: List a -> Bool
settingFilter l = listFilterState l == Filtering

-- | Check if filtering is enabled
filteringEnabled :: List a -> Bool
filteringEnabled = listFilteringEnabled

-- | Enable/disable filtering
--
-- @GoRef bubbles/list/list.go:SetFilteringEnabled
setFilteringEnabled :: Bool -> List a -> List a
setFilteringEnabled v l = l { listFilteringEnabled = v }

-- | Get match indices for an item (for highlighting)
--
-- @GoRef bubbles/list/list.go:MatchesForItem
matchesForItem :: List a -> Int -> [Int]
matchesForItem _ _ = []  -- Simplified - would need fuzzy matching implementation

-- | Apply the current filter
applyFilter :: List a -> List a
applyFilter l
  | listFilterState l == Unfiltered = l { listFilteredItems = V.enumFromN 0 (V.length (listItems l)) }
  | T.null (listFilterText l) = l { listFilteredItems = V.enumFromN 0 (V.length (listItems l)) }
  | otherwise = 
      let ft = T.toLower (listFilterText l)
          matchingIndices = V.ifilter (\i _ -> 
            T.isInfixOf ft (T.toLower (listRender l (listItems l V.! i)))) 
            (V.enumFromN 0 (V.length (listItems l)))
      in l 
        { listFilteredItems = matchingIndices
        , listSelected = min (listSelected l) (max 0 (V.length matchingIndices - 1))
        }

-- | Set items
--
-- @GoRef bubbles/list/list.go:SetItems
setItems :: Vector a -> List a -> List a
setItems its l = applyFilter $ l
  { listItems = its
  , listFilteredItems = V.enumFromN 0 (V.length its)
  , listSelected = min (listSelected l) (max 0 (V.length its - 1))
  }

-- | Insert an item at index
--
-- @GoRef bubbles/list/list.go:InsertItem
insertItem :: Int -> a -> List a -> List a
insertItem idx item l =
  let 
    clampedIdx = max 0 (min (V.length (listItems l)) idx)
    (before, after) = V.splitAt clampedIdx (listItems l)
    newItems = before V.++ V.singleton item V.++ after
  in setItems newItems l

-- | Remove item at index
--
-- @GoRef bubbles/list/list.go:RemoveItem
removeItem :: Int -> List a -> List a
removeItem idx l
  | idx < 0 || idx >= V.length (listItems l) = l
  | otherwise =
      let (before, after) = V.splitAt idx (listItems l)
          newItems = before V.++ V.drop 1 after
      in setItems newItems l

-- | Set item at index
--
-- @GoRef bubbles/list/list.go:SetItem
setItem :: Int -> a -> List a -> List a
setItem idx item l
  | idx < 0 || idx >= V.length (listItems l) = l
  | otherwise = l { listItems = listItems l V.// [(idx, item)] }

-- | Set selected index
--
-- @GoRef bubbles/list/list.go:Select
select :: Int -> List a -> List a
select i l = adjustOffset $ l
  { listSelected = max 0 (min (V.length (listFilteredItems l) - 1) i)
  }

-- | Alias for select
setSelected :: Int -> List a -> List a
setSelected = select

-- | Move cursor up
--
-- @GoRef bubbles/list/list.go:CursorUp
cursorUp :: List a -> List a
cursorUp l
  | listSelected l > 0 = adjustOffset $ l { listSelected = listSelected l - 1 }
  | otherwise = l

-- | Move cursor down
--
-- @GoRef bubbles/list/list.go:CursorDown
cursorDown :: List a -> List a
cursorDown l
  | listSelected l < V.length (listFilteredItems l) - 1 = 
      adjustOffset $ l { listSelected = listSelected l + 1 }
  | otherwise = l

-- | Go to next page
--
-- @GoRef bubbles/list/list.go:NextPage
nextPage :: List a -> List a
nextPage l = moveBy (listHeight l) l

-- | Go to previous page
--
-- @GoRef bubbles/list/list.go:PrevPage
prevPage :: List a -> List a
prevPage l = moveBy (-listHeight l) l

-- | Reset selection to first item
--
-- @GoRef bubbles/list/list.go:ResetSelected
resetSelected :: List a -> List a
resetSelected l = l { listSelected = 0, listOffset = 0 }

-- | Set width
--
-- @GoRef bubbles/list/list.go:SetWidth
setWidth :: Int -> List a -> List a
setWidth w l = l { listWidth = w }

-- | Set height
--
-- @GoRef bubbles/list/list.go:SetHeight
setHeight :: Int -> List a -> List a
setHeight h l = l { listHeight = h }

-- | Set both width and height
--
-- @GoRef bubbles/list/list.go:SetSize
setSize :: Int -> Int -> List a -> List a
setSize w h l = l { listWidth = w, listHeight = h }

-- | Set show title
setShowTitle :: Bool -> List a -> List a
setShowTitle v l = l { listShowTitle = v }

-- | Get show title
showTitle :: List a -> Bool
showTitle = listShowTitle

-- | Set show filter
setShowFilter :: Bool -> List a -> List a
setShowFilter v l = l { listShowFilter = v }

-- | Get show filter
showFilter :: List a -> Bool
showFilter = listShowFilter

-- | Set show status bar
setShowStatusBar :: Bool -> List a -> List a
setShowStatusBar v l = l { listShowStatusBar = v }

-- | Get show status bar
showStatusBar :: List a -> Bool
showStatusBar = listShowStatusBar

-- | Set show pagination
setShowPagination :: Bool -> List a -> List a
setShowPagination v l = l { listShowPagination = v }

-- | Get show pagination
showPagination :: List a -> Bool
showPagination = listShowPagination

-- | Set show help
setShowHelp :: Bool -> List a -> List a
setShowHelp v l = l { listShowHelp = v }

-- | Get show help
showHelp :: List a -> Bool
showHelp = listShowHelp

-- | Set a new status message
--
-- @GoRef bubbles/list/list.go:NewStatusMessage
newStatusMessage :: Text -> List a -> List a
newStatusMessage msg l = l { listStatusMessage = Just msg }

-- | Get status bar item name (singular, plural)
--
-- @GoRef bubbles/list/list.go:StatusBarItemName
statusBarItemName :: List a -> (Text, Text)
statusBarItemName l = (listItemNameSingular l, listItemNamePlural l)

-- | Set status bar item name
--
-- @GoRef bubbles/list/list.go:SetStatusBarItemName
setStatusBarItemName :: Text -> Text -> List a -> List a
setStatusBarItemName singular plural l = l 
  { listItemNameSingular = singular
  , listItemNamePlural = plural
  }

-- | Get title
title :: List a -> Text
title = listTitle

-- | Set title
--
-- @GoRef bubbles/list/list.go:SetTitle
setTitle :: Text -> List a -> List a
setTitle t l = l { listTitle = t }

-- | Start spinner
--
-- @GoRef bubbles/list/list.go:StartSpinner
startSpinner :: List a -> List a
startSpinner l = l { listSpinnerActive = True }

-- | Stop spinner
--
-- @GoRef bubbles/list/list.go:StopSpinner
stopSpinner :: List a -> List a
stopSpinner l = l { listSpinnerActive = False }

-- | Toggle spinner
--
-- @GoRef bubbles/list/list.go:ToggleSpinner
toggleSpinner :: List a -> List a
toggleSpinner l = l { listSpinnerActive = not (listSpinnerActive l) }

-- | Set styles
setStyles :: Styles -> List a -> List a
setStyles s l = l { listStyles = s }

-- | Get styles
styles :: List a -> Styles
styles = listStyles

-- | Update the list
update :: ListMsg -> List a -> List a
update msg l = case msg of
  MoveUp -> cursorUp l
  MoveDown -> cursorDown l
  MoveToTop -> l { listSelected = 0, listOffset = 0 }
  MoveToBottom -> 
    let idx = V.length (listFilteredItems l) - 1
    in adjustOffset $ l { listSelected = max 0 idx }
  PageUp -> prevPage l
  PageDown -> nextPage l
  SetFilter t -> setFilterText t l
  ApplyFilter -> setFilterState FilterApplied l
  ClearFilter -> resetFilter l

-- | Move selection by delta
moveBy :: Int -> List a -> List a
moveBy delta l =
  let
    newSel = max 0 (min (V.length (listFilteredItems l) - 1) (listSelected l + delta))
  in
    adjustOffset $ l { listSelected = newSel }

-- | Adjust scroll offset to keep selection visible
adjustOffset :: List a -> List a
adjustOffset l =
  let
    sel = listSelected l
    off = listOffset l
    h = listHeight l
    newOffset
      | sel < off = sel
      | sel >= off + h = sel - h + 1
      | otherwise = off
  in
    l { listOffset = max 0 newOffset }

-- | Render the status view
--
-- @GoRef bubbles/list/list.go:statusView
statusView :: List a -> Text
statusView l =
  let
    numItems = V.length (listFilteredItems l)
    totalItems = V.length (listItems l)
    itemName = if numItems == 1 
               then listItemNameSingular l 
               else listItemNamePlural l
    filterInfo = if isFiltered l 
                 then " (filtered from " <> T.pack (show totalItems) <> ")"
                 else ""
  in
    case listStatusMessage l of
      Just msg -> msg
      Nothing ->
        if numItems == 0
        then "No " <> listItemNamePlural l
        else T.pack (show numItems) <> " " <> itemName <> filterInfo

-- | Render the list
view :: List a -> ByteString
view l =
  let
    start = listOffset l
    itemsToShow = V.take (listHeight l) (V.drop start (listFilteredItems l))
    renderItem localIdx globalIdx =
      let
        isSelected = localIdx + start == listSelected l
        item = listItems l V.! globalIdx
        prefix = if isSelected then "> " else "  "
        content = listRender l item
      in
        prefix <> content
    rendered = V.imap renderItem itemsToShow
    
    -- Build output
    titleLine = if listShowTitle l && not (T.null (listTitle l))
                then [listTitle l]
                else []
    
    statusLine = if listShowStatusBar l
                 then [statusView l]
                 else []
    
    itemLines = V.toList rendered
    
    output = T.unlines (titleLine ++ itemLines ++ statusLine)
  in
    TE.encodeUtf8 output
