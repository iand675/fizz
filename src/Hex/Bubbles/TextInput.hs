{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Bubbles.TextInput
-- Description : Text input field component
-- License     : BSD-3-Clause
--
-- Single-line text input field. Port of bubbles/textinput.

module Hex.Bubbles.TextInput
  ( -- * Types
    TextInput
  , TextInputMsg(..)

    -- * Construction
  , newTextInput

    -- * Accessors
  , value
  , cursorPosition
  , focused
  , placeholder

    -- * Modification
  , setValue
  , setPlaceholder
  , focus
  , blur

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

import Hex.Input (Key(..), KeyEvent(..), KeyMod(..))
import Hex.Sequence (sgr)

-- | A text input field
data TextInput = TextInput
  { tiValue       :: !Text
  , tiCursor      :: !Int     -- ^ Cursor position (0-indexed, in characters)
  , tiFocused     :: !Bool
  , tiPlaceholder :: !Text
  , tiWidth       :: !(Maybe Int)
  , tiCharLimit   :: !(Maybe Int)
  , tiEchoMode    :: !EchoMode
  } deriving (Show, Eq)

-- | How to display input
data EchoMode
  = EchoNormal      -- ^ Display characters as typed
  | EchoPassword    -- ^ Display asterisks
  | EchoNone        -- ^ Display nothing
  deriving (Show, Eq)

-- | Text input messages
data TextInputMsg
  = TextInputKey !KeyEvent
  | SetValue !Text
  | Focus
  | Blur
  deriving (Show, Eq)

-- | Create a new text input
newTextInput :: TextInput
newTextInput = TextInput
  { tiValue       = T.empty
  , tiCursor      = 0
  , tiFocused     = False
  , tiPlaceholder = T.empty
  , tiWidth       = Nothing
  , tiCharLimit   = Nothing
  , tiEchoMode    = EchoNormal
  }

-- | Get the current value
value :: TextInput -> Text
value = tiValue

-- | Get cursor position
cursorPosition :: TextInput -> Int
cursorPosition = tiCursor

-- | Check if focused
focused :: TextInput -> Bool
focused = tiFocused

-- | Get placeholder text
placeholder :: TextInput -> Text
placeholder = tiPlaceholder

-- | Set the value
setValue :: Text -> TextInput -> TextInput
setValue v ti = ti 
  { tiValue = v
  , tiCursor = min (tiCursor ti) (T.length v)
  }

-- | Set placeholder text
setPlaceholder :: Text -> TextInput -> TextInput
setPlaceholder p ti = ti { tiPlaceholder = p }

-- | Focus the input
focus :: TextInput -> TextInput
focus ti = ti { tiFocused = True }

-- | Blur the input
blur :: TextInput -> TextInput
blur ti = ti { tiFocused = False }

-- | Update the text input
update :: TextInputMsg -> TextInput -> TextInput
update msg ti = case msg of
  TextInputKey ke -> handleKey ke ti
  SetValue v -> setValue v ti
  Focus -> focus ti
  Blur -> blur ti

-- | Handle a key event
handleKey :: KeyEvent -> TextInput -> TextInput
handleKey (KeyEvent key _mod) ti
  | not (tiFocused ti) = ti
  | otherwise = case key of
      KeyChar c -> insertChar c ti
      KeyBackspace -> deleteBackward ti
      KeyDelete -> deleteForward ti
      KeyLeft -> moveCursorLeft ti
      KeyRight -> moveCursorRight ti
      KeyHome -> moveCursorHome ti
      KeyEnd -> moveCursorEnd ti
      _ -> ti

-- | Insert a character at cursor
insertChar :: Char -> TextInput -> TextInput
insertChar c ti =
  let
    (before, after) = T.splitAt (tiCursor ti) (tiValue ti)
    newValue = before <> T.singleton c <> after
    withinLimit = case tiCharLimit ti of
      Nothing -> True
      Just limit -> T.length newValue <= limit
  in
    if withinLimit
      then ti { tiValue = newValue, tiCursor = tiCursor ti + 1 }
      else ti

-- | Delete character before cursor
deleteBackward :: TextInput -> TextInput
deleteBackward ti
  | tiCursor ti == 0 = ti
  | otherwise =
      let
        (before, after) = T.splitAt (tiCursor ti) (tiValue ti)
        newValue = T.dropEnd 1 before <> after
      in
        ti { tiValue = newValue, tiCursor = tiCursor ti - 1 }

-- | Delete character after cursor
deleteForward :: TextInput -> TextInput
deleteForward ti
  | tiCursor ti >= T.length (tiValue ti) = ti
  | otherwise =
      let
        (before, after) = T.splitAt (tiCursor ti) (tiValue ti)
        newValue = before <> T.drop 1 after
      in
        ti { tiValue = newValue }

-- | Move cursor left
moveCursorLeft :: TextInput -> TextInput
moveCursorLeft ti = ti { tiCursor = max 0 (tiCursor ti - 1) }

-- | Move cursor right
moveCursorRight :: TextInput -> TextInput
moveCursorRight ti = ti { tiCursor = min (T.length (tiValue ti)) (tiCursor ti + 1) }

-- | Move cursor to start
moveCursorHome :: TextInput -> TextInput
moveCursorHome ti = ti { tiCursor = 0 }

-- | Move cursor to end
moveCursorEnd :: TextInput -> TextInput
moveCursorEnd ti = ti { tiCursor = T.length (tiValue ti) }

-- | Render the text input
view :: TextInput -> ByteString
view ti =
  let
    displayValue = case tiEchoMode ti of
      EchoNormal -> tiValue ti
      EchoPassword -> T.replicate (T.length (tiValue ti)) "*"
      EchoNone -> T.empty
    
    content = if T.null displayValue && not (tiFocused ti)
              then TE.encodeUtf8 (tiPlaceholder ti)
              else TE.encodeUtf8 displayValue
    
    -- Simple rendering (TODO: add cursor visualization, styling)
  in
    content

