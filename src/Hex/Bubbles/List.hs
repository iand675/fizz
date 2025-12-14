{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Bubbles.List
-- Description : Selectable list component
-- License     : BSD-3-Clause
--
-- A list component with item selection. Port of bubbles/list.

module Hex.Bubbles.List
  ( -- * Types
    List
  , ListMsg(..)

    -- * Construction
  , newList

    -- * Accessors
  , items
  , selected
  , selectedItem
  , visible

    -- * Modification
  , setItems
  , setSelected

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
import Data.Vector (Vector)
import qualified Data.Vector as V

-- | A selectable list
data List a = List
  { listItems    :: !(Vector a)   -- ^ All items
  , listSelected :: !Int          -- ^ Currently selected index
  , listOffset   :: !Int          -- ^ Scroll offset
  , listHeight   :: !Int          -- ^ Visible height
  , listRender   :: a -> Text     -- ^ Item renderer
  }

instance Show a => Show (List a) where
  show l = "List { items = " <> show (listItems l) 
        <> ", selected = " <> show (listSelected l) <> " }"

-- | List messages
data ListMsg
  = MoveUp
  | MoveDown
  | MoveToTop
  | MoveToBottom
  | PageUp
  | PageDown
  deriving (Show, Eq)

-- | Create a new list
newList :: (a -> Text) -> Vector a -> Int -> List a
newList render its h = List
  { listItems = its
  , listSelected = 0
  , listOffset = 0
  , listHeight = h
  , listRender = render
  }

-- | Get all items
items :: List a -> Vector a
items = listItems

-- | Get selected index
selected :: List a -> Int
selected = listSelected

-- | Get the selected item
selectedItem :: List a -> Maybe a
selectedItem l
  | V.null (listItems l) = Nothing
  | otherwise = Just (listItems l V.! listSelected l)

-- | Get visible range
visible :: List a -> (Int, Int)
visible l = (listOffset l, listOffset l + listHeight l)

-- | Set items
setItems :: Vector a -> List a -> List a
setItems its l = l
  { listItems = its
  , listSelected = min (listSelected l) (max 0 (V.length its - 1))
  }

-- | Set selected index
setSelected :: Int -> List a -> List a
setSelected i l = l
  { listSelected = max 0 (min (V.length (listItems l) - 1) i)
  }

-- | Update the list
update :: ListMsg -> List a -> List a
update msg l = case msg of
  MoveUp -> moveUp l
  MoveDown -> moveDown l
  MoveToTop -> l { listSelected = 0, listOffset = 0 }
  MoveToBottom -> 
    let idx = V.length (listItems l) - 1
    in l { listSelected = max 0 idx }
  PageUp -> moveBy (-listHeight l) l
  PageDown -> moveBy (listHeight l) l

-- | Move selection up
moveUp :: List a -> List a
moveUp l
  | listSelected l > 0 = adjustOffset $ l { listSelected = listSelected l - 1 }
  | otherwise = l

-- | Move selection down
moveDown :: List a -> List a
moveDown l
  | listSelected l < V.length (listItems l) - 1 = 
      adjustOffset $ l { listSelected = listSelected l + 1 }
  | otherwise = l

-- | Move selection by delta
moveBy :: Int -> List a -> List a
moveBy delta l =
  let
    newSel = max 0 (min (V.length (listItems l) - 1) (listSelected l + delta))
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
    l { listOffset = newOffset }

-- | Render the list
view :: List a -> ByteString
view l =
  let
    start = listOffset l
    visibleItems = V.take (listHeight l) (V.drop start (listItems l))
    renderItem idx item =
      let
        isSelected = idx + start == listSelected l
        prefix = if isSelected then "> " else "  "
        content = listRender l item
      in
        prefix <> content
    rendered = V.imap renderItem visibleItems
    output = T.unlines (V.toList rendered)
  in
    TE.encodeUtf8 output

