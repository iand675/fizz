{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Paginator
-- Description : Pagination logic and UI
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/paginator/paginator.go
--
-- A component for handling pagination logic and optionally
-- drawing pagination UI. Supports dot-style and numeric modes.

module Fizz.Bubbles.Paginator
  ( -- * Types
    Paginator
  , PaginatorType(..)
  , PaginatorMsg(..)

    -- * Construction
    -- | @GoRef bubbles/paginator/paginator.go:New
  , newPaginator

    -- * Accessors
    -- | @GoRef bubbles/paginator/paginator.go:Model.Page
  , page
    -- | @GoRef bubbles/paginator/paginator.go:Model.TotalPages
  , totalPages
    -- | @GoRef bubbles/paginator/paginator.go:Model.PerPage
  , perPage
    -- | @GoRef bubbles/paginator/paginator.go:Model.OnLastPage
  , onLastPage
    -- | @GoRef bubbles/paginator/paginator.go:Model.OnFirstPage
  , onFirstPage

    -- * Modification
    -- | @GoRef bubbles/paginator/paginator.go:Model.SetTotalPages
  , setTotalPages
  , setPage
  , setPerPage
  , setType

    -- * Navigation
    -- | @GoRef bubbles/paginator/paginator.go:Model.NextPage
  , nextPage
    -- | @GoRef bubbles/paginator/paginator.go:Model.PrevPage
  , prevPage

    -- * Slicing
    -- | @GoRef bubbles/paginator/paginator.go:Model.GetSliceBounds
  , getSliceBounds

    -- * Update
    -- | @GoRef bubbles/paginator/paginator.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/paginator/paginator.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | Pagination display type
--
-- @GoRef bubbles/paginator/paginator.go:Type
data PaginatorType
  = Arabic  -- ^ Numeric: "1/5"
  | Dots    -- ^ Dot style: "● ○ ○ ○ ○"
  deriving (Show, Eq)

-- | Paginator state
--
-- @GoRef bubbles/paginator/paginator.go:Model
data Paginator = Paginator
  { paginatorType       :: !PaginatorType
  , paginatorPage       :: !Int    -- ^ Current page (0-indexed)
  , paginatorPerPage    :: !Int    -- ^ Items per page
  , paginatorTotalPages :: !Int
  , paginatorActiveDot  :: !Text   -- ^ Character for active page
  , paginatorInactiveDot :: !Text  -- ^ Character for inactive pages
  } deriving (Show, Eq)

-- | Paginator messages
data PaginatorMsg
  = NextPage
  | PrevPage
  | GotoPage !Int
  deriving (Show, Eq)

-- | Create a new paginator
newPaginator :: Paginator
newPaginator = Paginator
  { paginatorType = Arabic
  , paginatorPage = 0
  , paginatorPerPage = 10
  , paginatorTotalPages = 1
  , paginatorActiveDot = "●"
  , paginatorInactiveDot = "○"
  }

-- | Get current page
page :: Paginator -> Int
page = paginatorPage

-- | Get total pages
totalPages :: Paginator -> Int
totalPages = paginatorTotalPages

-- | Get items per page
perPage :: Paginator -> Int
perPage = paginatorPerPage

-- | Check if on last page
onLastPage :: Paginator -> Bool
onLastPage p = paginatorPage p >= paginatorTotalPages p - 1

-- | Check if on first page
onFirstPage :: Paginator -> Bool
onFirstPage p = paginatorPage p == 0

-- | Set total pages
setTotalPages :: Int -> Paginator -> Paginator
setTotalPages n p = p 
  { paginatorTotalPages = max 1 n
  , paginatorPage = min (paginatorPage p) (max 0 (n - 1))
  }

-- | Set current page
setPage :: Int -> Paginator -> Paginator
setPage n p = p { paginatorPage = clamp 0 (paginatorTotalPages p - 1) n }

-- | Set items per page
setPerPage :: Int -> Paginator -> Paginator
setPerPage n p = p { paginatorPerPage = max 1 n }

-- | Set paginator type
setType :: PaginatorType -> Paginator -> Paginator
setType t p = p { paginatorType = t }

-- | Go to next page
nextPage :: Paginator -> Paginator
nextPage p
  | onLastPage p = p
  | otherwise = p { paginatorPage = paginatorPage p + 1 }

-- | Go to previous page
prevPage :: Paginator -> Paginator
prevPage p
  | onFirstPage p = p
  | otherwise = p { paginatorPage = paginatorPage p - 1 }

-- | Get slice bounds for current page
-- Returns (start, end) indices for slicing a list
getSliceBounds :: Int -> Paginator -> (Int, Int)
getSliceBounds totalItems p =
  let start = paginatorPage p * paginatorPerPage p
      end = min totalItems (start + paginatorPerPage p)
  in (start, end)

-- | Update paginator
update :: PaginatorMsg -> Paginator -> Paginator
update msg p = case msg of
  NextPage -> nextPage p
  PrevPage -> prevPage p
  GotoPage n -> setPage n p

-- | Render the paginator
view :: Paginator -> ByteString
view p = case paginatorType p of
  Arabic -> TE.encodeUtf8 $ 
    T.pack (show (paginatorPage p + 1)) <> "/" <> T.pack (show (paginatorTotalPages p))
  Dots -> TE.encodeUtf8 $ T.intercalate " " $
    [ if i == paginatorPage p 
      then paginatorActiveDot p 
      else paginatorInactiveDot p
    | i <- [0 .. paginatorTotalPages p - 1]
    ]

-- | Clamp a value to a range
clamp :: Int -> Int -> Int -> Int
clamp lo hi = max lo . min hi

