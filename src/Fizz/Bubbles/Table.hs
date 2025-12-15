{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Table
-- Description : Tabular data display and navigation
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/table/table.go
--
-- A component for displaying and navigating tabular data.
-- Supports vertical scrolling and many customization options.

module Fizz.Bubbles.Table
  ( -- * Types
    Table
  , TableMsg(..)
  , Column(..)
  , Row
  , TableStyle(..)

    -- * Construction
    -- | @GoRef bubbles/table/table.go:New
  , newTable
  , defaultStyle

    -- * Accessors
    -- | @GoRef bubbles/table/table.go:Model.Cursor
  , cursor
    -- | @GoRef bubbles/table/table.go:Model.SelectedRow
  , selectedRow
    -- | @GoRef bubbles/table/table.go:Model.Rows
  , rows
    -- | @GoRef bubbles/table/table.go:Model.Columns
  , columns

    -- * Modification
    -- | @GoRef bubbles/table/table.go:Model.SetRows
  , setRows
    -- | @GoRef bubbles/table/table.go:Model.SetColumns
  , setColumns
    -- | @GoRef bubbles/table/table.go:Model.SetWidth
  , setWidth
    -- | @GoRef bubbles/table/table.go:Model.SetHeight
  , setHeight
  , setStyle

    -- * Navigation
    -- | @GoRef bubbles/table/table.go:Model.MoveUp
  , moveUp
    -- | @GoRef bubbles/table/table.go:Model.MoveDown
  , moveDown
    -- | @GoRef bubbles/table/table.go:Model.GotoTop
  , gotoTop
    -- | @GoRef bubbles/table/table.go:Model.GotoBottom
  , gotoBottom

    -- * Update
    -- | @GoRef bubbles/table/table.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/table/table.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (Vector)
import qualified Data.Vector as V

import Fizz.Style (Style, emptyStyle)

-- | A table column definition
--
-- @GoRef bubbles/table/table.go:Column
data Column = Column
  { columnTitle :: !Text
  , columnWidth :: !Int
  } deriving (Show, Eq)

-- | A table row (list of cell values)
--
-- @GoRef bubbles/table/table.go:Row
type Row = Vector Text

-- | Table styling
--
-- @GoRef bubbles/table/table.go:Styles
data TableStyle = TableStyle
  { styleHeader   :: !Style
  , styleCell     :: !Style
  , styleSelected :: !Style
  } deriving (Show, Eq)

-- | Default table style
defaultStyle :: TableStyle
defaultStyle = TableStyle
  { styleHeader = emptyStyle
  , styleCell = emptyStyle
  , styleSelected = emptyStyle
  }

-- | Table state
--
-- @GoRef bubbles/table/table.go:Model
data Table = Table
  { tableColumns :: !(Vector Column)
  , tableRows    :: !(Vector Row)
  , tableCursor  :: !Int
  , tableOffset  :: !Int
  , tableWidth   :: !Int
  , tableHeight  :: !Int
  , tableStyle   :: !TableStyle
  , tableFocused :: !Bool
  } deriving (Show, Eq)

-- | Table messages
data TableMsg
  = MoveUp
  | MoveDown
  | GotoTop
  | GotoBottom
  | PageUp
  | PageDown
  deriving (Show, Eq)

-- | Create a new table
newTable :: Vector Column -> Vector Row -> Table
newTable cols rs = Table
  { tableColumns = cols
  , tableRows = rs
  , tableCursor = 0
  , tableOffset = 0
  , tableWidth = 80
  , tableHeight = 10
  , tableStyle = defaultStyle
  , tableFocused = False
  }

-- | Get cursor position
cursor :: Table -> Int
cursor = tableCursor

-- | Get selected row
selectedRow :: Table -> Maybe Row
selectedRow t
  | V.null (tableRows t) = Nothing
  | otherwise = Just (tableRows t V.! tableCursor t)

-- | Get all rows
rows :: Table -> Vector Row
rows = tableRows

-- | Get columns
columns :: Table -> Vector Column
columns = tableColumns

-- | Set rows
setRows :: Vector Row -> Table -> Table
setRows rs t = t 
  { tableRows = rs
  , tableCursor = min (tableCursor t) (max 0 (V.length rs - 1))
  }

-- | Set columns
setColumns :: Vector Column -> Table -> Table
setColumns cs t = t { tableColumns = cs }

-- | Set width
setWidth :: Int -> Table -> Table
setWidth w t = t { tableWidth = w }

-- | Set height
setHeight :: Int -> Table -> Table
setHeight h t = t { tableHeight = h }

-- | Set style
setStyle :: TableStyle -> Table -> Table
setStyle s t = t { tableStyle = s }

-- | Move cursor up
moveUp :: Table -> Table
moveUp t
  | tableCursor t > 0 = adjustOffset $ t { tableCursor = tableCursor t - 1 }
  | otherwise = t

-- | Move cursor down
moveDown :: Table -> Table
moveDown t
  | tableCursor t < V.length (tableRows t) - 1 =
      adjustOffset $ t { tableCursor = tableCursor t + 1 }
  | otherwise = t

-- | Go to top
gotoTop :: Table -> Table
gotoTop t = t { tableCursor = 0, tableOffset = 0 }

-- | Go to bottom
gotoBottom :: Table -> Table
gotoBottom t =
  let newCursor = max 0 (V.length (tableRows t) - 1)
  in adjustOffset $ t { tableCursor = newCursor }

-- | Adjust offset to keep cursor visible
adjustOffset :: Table -> Table
adjustOffset t =
  let cur = tableCursor t
      off = tableOffset t
      visibleRows = tableHeight t - 1  -- Account for header
      newOffset
        | cur < off = cur
        | cur >= off + visibleRows = cur - visibleRows + 1
        | otherwise = off
  in t { tableOffset = newOffset }

-- | Update table
update :: TableMsg -> Table -> Table
update msg t = case msg of
  MoveUp -> moveUp t
  MoveDown -> moveDown t
  GotoTop -> gotoTop t
  GotoBottom -> gotoBottom t
  PageUp -> iterate moveUp t !! (tableHeight t - 1)
  PageDown -> iterate moveDown t !! (tableHeight t - 1)

-- | Render the table
view :: Table -> ByteString
view t = TE.encodeUtf8 $ T.unlines $ headerLine : dataLines
  where
    headerLine = T.intercalate " │ " $ 
      V.toList $ V.map (padColumn t) (V.indexed (tableColumns t))
    
    visibleRows = V.take (tableHeight t - 1) $ 
      V.drop (tableOffset t) (tableRows t)
    
    dataLines = V.toList $ V.imap (renderRow t) visibleRows
    
    renderRow :: Table -> Int -> Row -> Text
    renderRow tbl idx row =
      let actualIdx = idx + tableOffset tbl
          prefix = if actualIdx == tableCursor tbl then "> " else "  "
          cells = V.zipWith (renderCell tbl) (tableColumns tbl) row
      in prefix <> T.intercalate " │ " (V.toList cells)
    
    renderCell :: Table -> Column -> Text -> Text
    renderCell _ col cell = T.take (columnWidth col) $ 
      cell <> T.replicate (columnWidth col) " "
    
    padColumn :: Table -> (Int, Column) -> Text
    padColumn _ (_, col) = T.take (columnWidth col) $
      columnTitle col <> T.replicate (columnWidth col) " "

