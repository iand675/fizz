{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Cursor
-- Description : Cursor blinking and visibility management
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/cursor/cursor.go
--
-- A component for managing text cursor state including blinking
-- and visibility. Used by TextInput and TextArea.

module Fizz.Bubbles.Cursor
  ( -- * Types
    Cursor
  , CursorMode(..)
  , CursorMsg(..)

    -- * Construction
    -- | @GoRef bubbles/cursor/cursor.go:New
  , newCursor

    -- * Accessors
  , mode
  , blink
  , visible

    -- * Modification
    -- | @GoRef bubbles/cursor/cursor.go:SetMode
  , setMode
    -- | @GoRef bubbles/cursor/cursor.go:Focus
  , focus
    -- | @GoRef bubbles/cursor/cursor.go:Blur
  , blur

    -- * Update
    -- | @GoRef bubbles/cursor/cursor.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/cursor/cursor.go:View
  , view
  ) where

import Data.ByteString (ByteString)

-- | Cursor display mode
-- 
-- @GoRef bubbles/cursor/cursor.go:CursorMode
data CursorMode
  = CursorBlink   -- ^ Blinking cursor (default)
  | CursorStatic  -- ^ Always visible
  | CursorHide    -- ^ Always hidden
  deriving (Show, Eq)

-- | Cursor state
--
-- @GoRef bubbles/cursor/cursor.go:Model
data Cursor = Cursor
  { cursorMode    :: !CursorMode
  , cursorBlink   :: !Bool       -- ^ Current blink state (on/off)
  , cursorFocused :: !Bool
  } deriving (Show, Eq)

-- | Cursor messages
--
-- @GoRef bubbles/cursor/cursor.go:BlinkMsg
data CursorMsg
  = BlinkTick        -- ^ Toggle blink state
  | SetCursorMode !CursorMode
  deriving (Show, Eq)

-- | Create a new cursor
newCursor :: Cursor
newCursor = Cursor
  { cursorMode = CursorBlink
  , cursorBlink = True
  , cursorFocused = False
  }

-- | Get cursor mode
mode :: Cursor -> CursorMode
mode = cursorMode

-- | Get current blink state
blink :: Cursor -> Bool
blink = cursorBlink

-- | Check if cursor should be visible
visible :: Cursor -> Bool
visible c = case cursorMode c of
  CursorHide   -> False
  CursorStatic -> cursorFocused c
  CursorBlink  -> cursorFocused c && cursorBlink c

-- | Set cursor mode
setMode :: CursorMode -> Cursor -> Cursor
setMode m c = c { cursorMode = m }

-- | Focus the cursor
focus :: Cursor -> Cursor
focus c = c { cursorFocused = True, cursorBlink = True }

-- | Blur the cursor
blur :: Cursor -> Cursor
blur c = c { cursorFocused = False }

-- | Update cursor state
update :: CursorMsg -> Cursor -> Cursor
update msg c = case msg of
  BlinkTick -> c { cursorBlink = not (cursorBlink c) }
  SetCursorMode m -> setMode m c

-- | Render the cursor (returns cursor character if visible)
view :: Cursor -> ByteString
view c
  | visible c = "▋"  -- Block cursor character
  | otherwise = " "


