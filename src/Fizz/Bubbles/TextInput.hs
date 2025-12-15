{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Fizz.Bubbles.TextInput
-- Description : Text input field component
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/textinput/textinput.go
--
-- Single-line text input field with suggestions, validation,
-- and password masking. Port of bubbles/textinput.

module Fizz.Bubbles.TextInput
  ( -- * Types
    TextInput
  , TextInputMsg(..)
  , EchoMode(..)
  , ValidateFunc
  , Styles(..)

    -- * Construction
    -- | @GoRef bubbles/textinput/textinput.go:New
  , newTextInput
  , defaultStyles

    -- * Accessors
    -- | @GoRef bubbles/textinput/textinput.go:Model.Value
  , value
    -- | @GoRef bubbles/textinput/textinput.go:Model.Position
  , position
  , cursorPosition
    -- | @GoRef bubbles/textinput/textinput.go:Model.Focused
  , focused
    -- | @GoRef bubbles/textinput/textinput.go:Model.Placeholder
  , placeholder
    -- | @GoRef bubbles/textinput/textinput.go:Model.Width
  , width
    -- | @GoRef bubbles/textinput/textinput.go:Model.EchoMode
  , echoMode

    -- * Suggestions
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetSuggestions
  , setSuggestions
    -- | @GoRef bubbles/textinput/textinput.go:Model.CurrentSuggestion
  , currentSuggestion
    -- | @GoRef bubbles/textinput/textinput.go:Model.AvailableSuggestions
  , availableSuggestions
  , showSuggestions
  , setShowSuggestions
  , nextSuggestion
  , prevSuggestion

    -- * Modification
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetValue
  , setValue
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetPlaceholder
  , setPlaceholder
    -- | @GoRef bubbles/textinput/textinput.go:Model.Focus
  , focus
    -- | @GoRef bubbles/textinput/textinput.go:Model.Blur
  , blur
    -- | @GoRef bubbles/textinput/textinput.go:Model.Reset
  , reset
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetWidth
  , setWidth
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetEchoMode
  , setEchoMode
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetCharLimit
  , setCharLimit
    -- | @GoRef bubbles/textinput/textinput.go:Model.SetCursor
  , setCursor
  , cursorStart
  , cursorEnd

    -- * Validation
    -- | @GoRef bubbles/textinput/textinput.go:Model.Validate
  , validate
  , setValidate
  , err

    -- * Styles
  , setStyles
  , setPrompt
  , setPromptStyle

    -- * Update
    -- | @GoRef bubbles/textinput/textinput.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/textinput/textinput.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Fizz.Input (Key(..), KeyEvent(..))

-- | Validation function type
type ValidateFunc = Text -> Maybe Text

-- | How to display input
--
-- @GoRef bubbles/textinput/textinput.go:EchoMode
data EchoMode
  = EchoNormal      -- ^ Display characters as typed
  | EchoPassword    -- ^ Display asterisks
  | EchoNone        -- ^ Display nothing
  deriving (Show, Eq)

-- | Text input styles
--
-- @GoRef bubbles/textinput/textinput.go:Style
data Styles = Styles
  { stylePrompt       :: Text -> Text
  , styleCursor       :: Text -> Text
  , stylePlaceholder  :: Text -> Text
  , styleCompletion   :: Text -> Text
  , styleText         :: Text -> Text
  }

instance Show Styles where
  show _ = "Styles {...}"

instance Eq Styles where
  _ == _ = True

-- | Default styles
defaultStyles :: Styles
defaultStyles = Styles
  { stylePrompt = ("> " <>)
  , styleCursor = id
  , stylePlaceholder = id
  , styleCompletion = id
  , styleText = id
  }

-- | A text input field
--
-- @GoRef bubbles/textinput/textinput.go:Model
data TextInput = TextInput
  { tiValue           :: !Text
  , tiCursor          :: !Int           -- ^ Cursor position (0-indexed, in characters)
  , tiFocused         :: !Bool
  , tiPlaceholder     :: !Text
  , tiWidth           :: !Int
  , tiCharLimit       :: !(Maybe Int)
  , tiEchoMode        :: !EchoMode
  , tiPrompt          :: !Text
  , tiSuggestions     :: ![Text]        -- ^ Available suggestions
  , tiMatchedSuggestions :: ![Text]     -- ^ Suggestions matching current input
  , tiSuggestionIndex :: !Int           -- ^ Current suggestion index
  , tiShowSuggestions :: !Bool          -- ^ Whether to show suggestions
  , tiValidate        :: !(Maybe ValidateFunc)
  , tiError           :: !(Maybe Text)  -- ^ Current validation error
  , tiStyles          :: !Styles
  }

instance Show TextInput where
  show ti = "TextInput { value = " <> show (tiValue ti)
         <> ", cursor = " <> show (tiCursor ti)
         <> ", focused = " <> show (tiFocused ti) <> " }"

instance Eq TextInput where
  a == b = tiValue a == tiValue b
        && tiCursor a == tiCursor b
        && tiFocused a == tiFocused b
        && tiPlaceholder a == tiPlaceholder b
        && tiWidth a == tiWidth b
        && tiCharLimit a == tiCharLimit b
        && tiEchoMode a == tiEchoMode b
        && tiSuggestions a == tiSuggestions b
        && tiShowSuggestions a == tiShowSuggestions b

-- | Text input messages
data TextInputMsg
  = TextInputKey !KeyEvent
  | SetValue !Text
  | Focus
  | Blur
  deriving (Show, Eq)

-- | Create a new text input
--
-- @GoRef bubbles/textinput/textinput.go:New
newTextInput :: TextInput
newTextInput = TextInput
  { tiValue = T.empty
  , tiCursor = 0
  , tiFocused = False
  , tiPlaceholder = T.empty
  , tiWidth = 20
  , tiCharLimit = Nothing
  , tiEchoMode = EchoNormal
  , tiPrompt = "> "
  , tiSuggestions = []
  , tiMatchedSuggestions = []
  , tiSuggestionIndex = 0
  , tiShowSuggestions = False
  , tiValidate = Nothing
  , tiError = Nothing
  , tiStyles = defaultStyles
  }

-- | Get the current value
--
-- @GoRef bubbles/textinput/textinput.go:Model.Value
value :: TextInput -> Text
value = tiValue

-- | Get cursor position
--
-- @GoRef bubbles/textinput/textinput.go:Model.Position
position :: TextInput -> Int
position = tiCursor

-- | Alias for position
cursorPosition :: TextInput -> Int
cursorPosition = position

-- | Check if focused
--
-- @GoRef bubbles/textinput/textinput.go:Model.Focused
focused :: TextInput -> Bool
focused = tiFocused

-- | Get placeholder text
placeholder :: TextInput -> Text
placeholder = tiPlaceholder

-- | Get width
width :: TextInput -> Int
width = tiWidth

-- | Get echo mode
echoMode :: TextInput -> EchoMode
echoMode = tiEchoMode

-- | Set suggestions
--
-- @GoRef bubbles/textinput/textinput.go:Model.SetSuggestions
setSuggestions :: [Text] -> TextInput -> TextInput
setSuggestions suggs ti = updateSuggestions $ ti { tiSuggestions = suggs }

-- | Get current suggestion (if any)
--
-- @GoRef bubbles/textinput/textinput.go:Model.CurrentSuggestion
currentSuggestion :: TextInput -> Text
currentSuggestion ti
  | not (tiShowSuggestions ti) = ""
  | null (tiMatchedSuggestions ti) = ""
  | tiSuggestionIndex ti < 0 = ""
  | tiSuggestionIndex ti >= length (tiMatchedSuggestions ti) = ""
  | otherwise = tiMatchedSuggestions ti !! tiSuggestionIndex ti

-- | Get available suggestions
--
-- @GoRef bubbles/textinput/textinput.go:Model.AvailableSuggestions
availableSuggestions :: TextInput -> [Text]
availableSuggestions = tiMatchedSuggestions

-- | Check if showing suggestions
showSuggestions :: TextInput -> Bool
showSuggestions = tiShowSuggestions

-- | Set show suggestions
setShowSuggestions :: Bool -> TextInput -> TextInput
setShowSuggestions b ti = ti { tiShowSuggestions = b }

-- | Go to next suggestion
nextSuggestion :: TextInput -> TextInput
nextSuggestion ti
  | null (tiMatchedSuggestions ti) = ti
  | otherwise = ti
      { tiSuggestionIndex = (tiSuggestionIndex ti + 1) `mod` length (tiMatchedSuggestions ti)
      }

-- | Go to previous suggestion
prevSuggestion :: TextInput -> TextInput
prevSuggestion ti
  | null (tiMatchedSuggestions ti) = ti
  | otherwise = ti
      { tiSuggestionIndex = (tiSuggestionIndex ti - 1) `mod` length (tiMatchedSuggestions ti)
      }

-- | Update matched suggestions based on current value
updateSuggestions :: TextInput -> TextInput
updateSuggestions ti =
  let val = T.toLower (tiValue ti)
      matched = if T.null val
                then []
                else filter (\s -> T.isPrefixOf val (T.toLower s)) (tiSuggestions ti)
  in ti
    { tiMatchedSuggestions = matched
    , tiSuggestionIndex = 0
    }

-- | Set the value
--
-- @GoRef bubbles/textinput/textinput.go:Model.SetValue
setValue :: Text -> TextInput -> TextInput
setValue v ti = runValidation $ updateSuggestions $ ti 
  { tiValue = v
  , tiCursor = min (tiCursor ti) (T.length v)
  }

-- | Set placeholder text
--
-- @GoRef bubbles/textinput/textinput.go:Model.SetPlaceholder
setPlaceholder :: Text -> TextInput -> TextInput
setPlaceholder p ti = ti { tiPlaceholder = p }

-- | Focus the input
--
-- @GoRef bubbles/textinput/textinput.go:Model.Focus
focus :: TextInput -> TextInput
focus ti = ti { tiFocused = True }

-- | Blur the input
--
-- @GoRef bubbles/textinput/textinput.go:Model.Blur
blur :: TextInput -> TextInput
blur ti = ti { tiFocused = False }

-- | Reset the input to initial state
--
-- @GoRef bubbles/textinput/textinput.go:Model.Reset
reset :: TextInput -> TextInput
reset ti = ti
  { tiValue = ""
  , tiCursor = 0
  , tiError = Nothing
  , tiMatchedSuggestions = []
  , tiSuggestionIndex = 0
  }

-- | Set width
--
-- @GoRef bubbles/textinput/textinput.go:Model.SetWidth
setWidth :: Int -> TextInput -> TextInput
setWidth w ti = ti { tiWidth = max 1 w }

-- | Set echo mode
--
-- @GoRef bubbles/textinput/textinput.go:Model.SetEchoMode
setEchoMode :: EchoMode -> TextInput -> TextInput
setEchoMode m ti = ti { tiEchoMode = m }

-- | Set character limit
setCharLimit :: Maybe Int -> TextInput -> TextInput
setCharLimit lim ti = ti { tiCharLimit = lim }

-- | Set cursor position
--
-- @GoRef bubbles/textinput/textinput.go:Model.SetCursor
setCursor :: Int -> TextInput -> TextInput
setCursor pos ti = ti { tiCursor = max 0 (min pos (T.length (tiValue ti))) }

-- | Move cursor to start
cursorStart :: TextInput -> TextInput
cursorStart ti = ti { tiCursor = 0 }

-- | Move cursor to end
cursorEnd :: TextInput -> TextInput
cursorEnd ti = ti { tiCursor = T.length (tiValue ti) }

-- | Validate the current value (returns error message if invalid)
--
-- @GoRef bubbles/textinput/textinput.go:Model.Validate
validate :: TextInput -> Maybe Text
validate ti = case tiValidate ti of
  Nothing -> Nothing
  Just f -> f (tiValue ti)

-- | Set validation function
setValidate :: ValidateFunc -> TextInput -> TextInput
setValidate f ti = runValidation $ ti { tiValidate = Just f }

-- | Run validation and update error state
runValidation :: TextInput -> TextInput
runValidation ti = ti { tiError = validate ti }

-- | Get current error (if any)
err :: TextInput -> Maybe Text
err = tiError

-- | Set styles
setStyles :: Styles -> TextInput -> TextInput
setStyles s ti = ti { tiStyles = s }

-- | Set prompt
setPrompt :: Text -> TextInput -> TextInput
setPrompt p ti = ti { tiPrompt = p }

-- | Set prompt style function
setPromptStyle :: (Text -> Text) -> TextInput -> TextInput
setPromptStyle f ti = ti { tiStyles = (tiStyles ti) { stylePrompt = f } }

-- | Update the text input
--
-- @GoRef bubbles/textinput/textinput.go:Update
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
      KeyHome -> cursorStart ti
      KeyEnd -> cursorEnd ti
      KeyTab -> acceptSuggestion ti
      KeyUp -> prevSuggestion ti
      KeyDown -> nextSuggestion ti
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
      then runValidation $ updateSuggestions $ ti 
        { tiValue = newValue
        , tiCursor = tiCursor ti + 1
        }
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
        runValidation $ updateSuggestions $ ti 
          { tiValue = newValue
          , tiCursor = tiCursor ti - 1
          }

-- | Delete character after cursor
deleteForward :: TextInput -> TextInput
deleteForward ti
  | tiCursor ti >= T.length (tiValue ti) = ti
  | otherwise =
      let
        (before, after) = T.splitAt (tiCursor ti) (tiValue ti)
        newValue = before <> T.drop 1 after
      in
        runValidation $ updateSuggestions $ ti { tiValue = newValue }

-- | Move cursor left
moveCursorLeft :: TextInput -> TextInput
moveCursorLeft ti = ti { tiCursor = max 0 (tiCursor ti - 1) }

-- | Move cursor right
moveCursorRight :: TextInput -> TextInput
moveCursorRight ti = ti { tiCursor = min (T.length (tiValue ti)) (tiCursor ti + 1) }

-- | Accept current suggestion
acceptSuggestion :: TextInput -> TextInput
acceptSuggestion ti =
  let sugg = currentSuggestion ti
  in if T.null sugg
     then ti
     else setValue sugg ti

-- | Render the text input
--
-- @GoRef bubbles/textinput/textinput.go:View
view :: TextInput -> ByteString
view ti =
  let
    displayValue = case tiEchoMode ti of
      EchoNormal -> tiValue ti
      EchoPassword -> T.replicate (T.length (tiValue ti)) "*"
      EchoNone -> T.empty
    
    -- Truncate to width if needed
    truncated = if T.length displayValue > tiWidth ti
                then T.take (tiWidth ti - 1) displayValue <> "…"
                else displayValue
    
    -- Show placeholder or value
    content = if T.null displayValue && not (tiFocused ti)
              then T.take tiWidth' (tiPlaceholder ti) <> T.replicate (tiWidth' - T.length (tiPlaceholder ti)) " "
              else truncated <> T.replicate (tiWidth' - T.length truncated) " "
    
    tiWidth' = tiWidth ti
    
    -- Add suggestion preview if available
    withSuggestion = if tiFocused ti && tiShowSuggestions ti && not (T.null (currentSuggestion ti))
                     then content <> " [" <> currentSuggestion ti <> "]"
                     else content
    
    -- Add prompt
    withPrompt = tiPrompt ti <> withSuggestion
  in
    TE.encodeUtf8 withPrompt
