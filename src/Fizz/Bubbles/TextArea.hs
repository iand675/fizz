{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Fizz.Bubbles.TextArea
-- Description : Multi-line text input
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/textarea/textarea.go
--
-- A text area field for multi-line input. Supports unicode,
-- pasting, vertical scrolling, and many customization options.

module Fizz.Bubbles.TextArea
  ( -- * Types
    TextArea
  , TextAreaMsg(..)
  , LineInfo(..)
  , Styles(..)
  , StyleState(..)
  , CursorStyle(..)

    -- * Construction
    -- | @GoRef bubbles/textarea/textarea.go:New
  , newTextArea
  , defaultStyles
  , defaultDarkStyles
  , defaultLightStyles

    -- * Accessors
    -- | @GoRef bubbles/textarea/textarea.go:Model.Value
  , value
    -- | @GoRef bubbles/textarea/textarea.go:Model.Length
  , length
    -- | @GoRef bubbles/textarea/textarea.go:Model.Line
  , line
    -- | @GoRef bubbles/textarea/textarea.go:Model.CursorRow
  , cursorRow
    -- | @GoRef bubbles/textarea/textarea.go:Model.LineCount
  , lineCount
    -- | @GoRef bubbles/textarea/textarea.go:Model.Focused
  , focused
    -- | @GoRef bubbles/textarea/textarea.go:Model.LineInfo
  , lineInfo
    -- | @GoRef bubbles/textarea/textarea.go:Model.Width
  , width
    -- | @GoRef bubbles/textarea/textarea.go:Model.Height
  , height

    -- * Modification
    -- | @GoRef bubbles/textarea/textarea.go:Model.SetValue
  , setValue
    -- | @GoRef bubbles/textarea/textarea.go:Model.InsertString
  , insertString
    -- | @GoRef bubbles/textarea/textarea.go:Model.InsertRune
  , insertRune
    -- | @GoRef bubbles/textarea/textarea.go:Model.Focus
  , focus
    -- | @GoRef bubbles/textarea/textarea.go:Model.Blur
  , blur
    -- | @GoRef bubbles/textarea/textarea.go:Model.Reset
  , reset
    -- | @GoRef bubbles/textarea/textarea.go:Model.SetWidth
  , setWidth
    -- | @GoRef bubbles/textarea/textarea.go:Model.SetHeight
  , setHeight
  , setPlaceholder
    -- | @GoRef bubbles/textarea/textarea.go:Model.SetCursorColumn
  , setCursorColumn
    -- | @GoRef bubbles/textarea/textarea.go:Model.CursorStart
  , cursorStart
    -- | @GoRef bubbles/textarea/textarea.go:Model.CursorEnd
  , cursorEnd
    -- | @GoRef bubbles/textarea/textarea.go:Model.CursorUp
  , cursorUp
    -- | @GoRef bubbles/textarea/textarea.go:Model.CursorDown
  , cursorDown
    -- | @GoRef bubbles/textarea/textarea.go:Model.SetPromptFunc
  , setPromptFunc
  , setCharLimit
  , setMaxHeight
  , setMaxWidth
  , setShowLineNumbers
  , setEndOfBufferCharacter

    -- * Update
    -- | @GoRef bubbles/textarea/textarea.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/textarea/textarea.go:View
  , view
  ) where

import Prelude hiding (length)
import qualified Prelude
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (Vector)
import qualified Data.Vector as V

import Fizz.Input (Key(..), KeyEvent(..))

-- | Style state for focused/blurred styles
--
-- @GoRef bubbles/textarea/textarea.go:StyleState
data StyleState = StyleState
  { styleFocused :: !Styles
  , styleBlurred :: !Styles
  } deriving (Show, Eq)

-- | Cursor style
--
-- @GoRef bubbles/textarea/textarea.go:CursorStyle
data CursorStyle
  = CursorBlink
  | CursorSteady
  | CursorHide
  deriving (Show, Eq)

-- | Text area styles
--
-- @GoRef bubbles/textarea/textarea.go:Styles
data Styles = Styles
  { styleBase            :: Text -> Text
  , styleCursorLine      :: Text -> Text
  , styleCursorLineNumber :: Text -> Text
  , styleEndOfBuffer     :: Text -> Text
  , styleLineNumber      :: Text -> Text
  , stylePlaceholder     :: Text -> Text
  , stylePrompt          :: Text -> Text
  , styleText            :: Text -> Text
  }

instance Show Styles where
  show _ = "Styles {...}"

instance Eq Styles where
  _ == _ = True  -- Styles contain functions, can't compare

-- | Default styles
--
-- @GoRef bubbles/textarea/textarea.go:DefaultStyles
defaultStyles :: Bool -> Styles
defaultStyles isDark = if isDark then defaultDarkStyles else defaultLightStyles

-- | Default dark styles
--
-- @GoRef bubbles/textarea/textarea.go:DefaultDarkStyles
defaultDarkStyles :: Styles
defaultDarkStyles = Styles
  { styleBase = id
  , styleCursorLine = id
  , styleCursorLineNumber = id
  , styleEndOfBuffer = id
  , styleLineNumber = id
  , stylePlaceholder = id
  , stylePrompt = ("> " <>)
  , styleText = id
  }

-- | Default light styles
--
-- @GoRef bubbles/textarea/textarea.go:DefaultLightStyles
defaultLightStyles :: Styles
defaultLightStyles = defaultDarkStyles

-- | Line info - information about the cursor position
--
-- @GoRef bubbles/textarea/textarea.go:LineInfo
data LineInfo = LineInfo
  { liWidth          :: !Int    -- ^ Width of the line
  , liCharOffset     :: !Int    -- ^ Char index of cursor (unicode-aware)
  , liColumnOffset   :: !Int    -- ^ Column offset of cursor
  , liRowOffset      :: !Int    -- ^ Row offset of cursor (for soft-wrapped lines)
  , liCharWidth      :: !Int    -- ^ Character width at cursor position
  , liStartColumn    :: !Int    -- ^ Starting column of the line
  } deriving (Show, Eq)

-- | Text area state
--
-- @GoRef bubbles/textarea/textarea.go:Model
data TextArea = TextArea
  { taLines             :: !(Vector Text)  -- ^ Lines of text
  , taCursorRow         :: !Int            -- ^ Current line (0-indexed)
  , taCursorCol         :: !Int            -- ^ Column in current line
  , taWidth             :: !Int            -- ^ Display width
  , taHeight            :: !Int            -- ^ Display height (lines)
  , taMaxWidth          :: !Int            -- ^ Max width (0 = no limit)
  , taMaxHeight         :: !Int            -- ^ Max height (0 = no limit)
  , taOffset            :: !Int            -- ^ Scroll offset
  , taFocused           :: !Bool
  , taPlaceholder       :: !Text
  , taCharLimit         :: !(Maybe Int)
  , taPrompt            :: !Text
  , taPromptFunc        :: !(Maybe (Int -> Text))
  , taShowLineNumbers   :: !Bool
  , taEndOfBufferChar   :: !Char
  , taStyles            :: !StyleState
  , taLastCharWidth     :: !Int            -- ^ Width of last char (for cursor position)
  }

instance Show TextArea where
  show ta = "TextArea { lines = " <> show (taLines ta)
         <> ", cursor = (" <> show (taCursorRow ta) <> "," <> show (taCursorCol ta) <> ")"
         <> ", focused = " <> show (taFocused ta) <> " }"

instance Eq TextArea where
  a == b = taLines a == taLines b
        && taCursorRow a == taCursorRow b
        && taCursorCol a == taCursorCol b
        && taFocused a == taFocused b
        && taPlaceholder a == taPlaceholder b

-- | Text area messages
data TextAreaMsg
  = TextAreaKey !KeyEvent
  | SetValue !Text
  | InsertText !Text
  | Focus
  | Blur
  deriving (Show, Eq)

-- | Create a new text area
--
-- @GoRef bubbles/textarea/textarea.go:New
newTextArea :: TextArea
newTextArea = TextArea
  { taLines = V.singleton ""
  , taCursorRow = 0
  , taCursorCol = 0
  , taWidth = 40
  , taHeight = 6
  , taMaxWidth = 0
  , taMaxHeight = 0
  , taOffset = 0
  , taFocused = False
  , taPlaceholder = ""
  , taCharLimit = Nothing
  , taPrompt = "> "
  , taPromptFunc = Nothing
  , taShowLineNumbers = True
  , taEndOfBufferChar = '~'
  , taStyles = StyleState defaultDarkStyles defaultDarkStyles
  , taLastCharWidth = 0
  }

-- | Get the full value as text
--
-- @GoRef bubbles/textarea/textarea.go:Model.Value
value :: TextArea -> Text
value ta = T.intercalate "\n" (V.toList (taLines ta))

-- | Get total character count
--
-- @GoRef bubbles/textarea/textarea.go:Model.Length
length :: TextArea -> Int
length ta = T.length (value ta)

-- | Get a specific line
--
-- @GoRef bubbles/textarea/textarea.go:Model.Line
line :: Int -> TextArea -> Maybe Text
line n ta
  | n >= 0 && n < V.length (taLines ta) = Just (taLines ta V.! n)
  | otherwise = Nothing

-- | Get cursor row
--
-- @GoRef bubbles/textarea/textarea.go:Model.CursorRow
cursorRow :: TextArea -> Int
cursorRow = taCursorRow

-- | Get line count
--
-- @GoRef bubbles/textarea/textarea.go:Model.LineCount
lineCount :: TextArea -> Int
lineCount ta = max 1 (V.length (taLines ta))

-- | Check if focused
--
-- @GoRef bubbles/textarea/textarea.go:Model.Focused
focused :: TextArea -> Bool
focused = taFocused

-- | Get current line info
--
-- @GoRef bubbles/textarea/textarea.go:Model.LineInfo
lineInfo :: TextArea -> LineInfo
lineInfo ta = LineInfo
  { liWidth = maybe 0 T.length (line (taCursorRow ta) ta)
  , liCharOffset = taCursorCol ta
  , liColumnOffset = taCursorCol ta  -- Simplified - would need unicode width calculation
  , liRowOffset = 0  -- For soft-wrapped lines
  , liCharWidth = taLastCharWidth ta
  , liStartColumn = 0
  }

-- | Get width
width :: TextArea -> Int
width = taWidth

-- | Get height
height :: TextArea -> Int
height = taHeight

-- | Set the value
--
-- @GoRef bubbles/textarea/textarea.go:Model.SetValue
setValue :: Text -> TextArea -> TextArea
setValue txt ta = ta
  { taLines = let ls = T.lines txt in if null ls then V.singleton "" else V.fromList ls
  , taCursorRow = max 0 (Prelude.length (T.lines txt) - 1)
  , taCursorCol = T.length (last (if null (T.lines txt) then [""] else T.lines txt))
  , taOffset = 0
  }

-- | Insert text at cursor
--
-- @GoRef bubbles/textarea/textarea.go:Model.InsertString
insertString :: Text -> TextArea -> TextArea
insertString txt ta =
  let currentLine = taLines ta V.! taCursorRow ta
      (before, after) = T.splitAt (taCursorCol ta) currentLine
      newLines = T.lines (before <> txt <> after)
      numNewLines = Prelude.length newLines
  in ta
    { taLines = V.take (taCursorRow ta) (taLines ta) 
             V.++ V.fromList newLines 
             V.++ V.drop (taCursorRow ta + 1) (taLines ta)
    , taCursorRow = taCursorRow ta + numNewLines - 1
    , taCursorCol = if numNewLines > 1 
                    then T.length (last newLines)
                    else taCursorCol ta + T.length txt
    }

-- | Insert a single rune (character)
--
-- @GoRef bubbles/textarea/textarea.go:Model.InsertRune
insertRune :: Char -> TextArea -> TextArea
insertRune c ta = insertString (T.singleton c) ta

-- | Focus the text area
--
-- @GoRef bubbles/textarea/textarea.go:Model.Focus
focus :: TextArea -> TextArea
focus ta = ta { taFocused = True }

-- | Blur the text area
--
-- @GoRef bubbles/textarea/textarea.go:Model.Blur
blur :: TextArea -> TextArea
blur ta = ta { taFocused = False }

-- | Reset the text area to initial state
--
-- @GoRef bubbles/textarea/textarea.go:Model.Reset
reset :: TextArea -> TextArea
reset ta = ta
  { taLines = V.singleton ""
  , taCursorRow = 0
  , taCursorCol = 0
  , taOffset = 0
  }

-- | Set width
--
-- @GoRef bubbles/textarea/textarea.go:Model.SetWidth
setWidth :: Int -> TextArea -> TextArea
setWidth w ta = ta { taWidth = w }

-- | Set height
--
-- @GoRef bubbles/textarea/textarea.go:Model.SetHeight
setHeight :: Int -> TextArea -> TextArea
setHeight h ta = ta { taHeight = h }

-- | Set placeholder
setPlaceholder :: Text -> TextArea -> TextArea
setPlaceholder p ta = ta { taPlaceholder = p }

-- | Set cursor column
--
-- @GoRef bubbles/textarea/textarea.go:Model.SetCursorColumn
setCursorColumn :: Int -> TextArea -> TextArea
setCursorColumn col ta = ta
  { taCursorCol = max 0 (min col (maybe 0 T.length (line (taCursorRow ta) ta)))
  }

-- | Move cursor to start
--
-- @GoRef bubbles/textarea/textarea.go:Model.CursorStart
cursorStart :: TextArea -> TextArea
cursorStart ta = ta { taCursorCol = 0 }

-- | Move cursor to end
--
-- @GoRef bubbles/textarea/textarea.go:Model.CursorEnd
cursorEnd :: TextArea -> TextArea
cursorEnd ta = ta
  { taCursorCol = maybe 0 T.length (line (taCursorRow ta) ta)
  }

-- | Move cursor up
--
-- @GoRef bubbles/textarea/textarea.go:Model.CursorUp
cursorUp :: TextArea -> TextArea
cursorUp ta
  | taCursorRow ta > 0 = adjustOffset $ ta
      { taCursorRow = taCursorRow ta - 1
      , taCursorCol = min (taCursorCol ta) (T.length (taLines ta V.! (taCursorRow ta - 1)))
      }
  | otherwise = ta

-- | Move cursor down
--
-- @GoRef bubbles/textarea/textarea.go:Model.CursorDown
cursorDown :: TextArea -> TextArea
cursorDown ta
  | taCursorRow ta < V.length (taLines ta) - 1 = adjustOffset $ ta
      { taCursorRow = taCursorRow ta + 1
      , taCursorCol = min (taCursorCol ta) (T.length (taLines ta V.! (taCursorRow ta + 1)))
      }
  | otherwise = ta

-- | Set prompt function
--
-- @GoRef bubbles/textarea/textarea.go:Model.SetPromptFunc
setPromptFunc :: Int -> (Int -> Text) -> TextArea -> TextArea
setPromptFunc _width fn ta = ta { taPromptFunc = Just fn }

-- | Set character limit
setCharLimit :: Maybe Int -> TextArea -> TextArea
setCharLimit lim ta = ta { taCharLimit = lim }

-- | Set max height
setMaxHeight :: Int -> TextArea -> TextArea
setMaxHeight h ta = ta { taMaxHeight = h }

-- | Set max width
setMaxWidth :: Int -> TextArea -> TextArea
setMaxWidth w ta = ta { taMaxWidth = w }

-- | Set show line numbers
setShowLineNumbers :: Bool -> TextArea -> TextArea
setShowLineNumbers b ta = ta { taShowLineNumbers = b }

-- | Set end of buffer character
setEndOfBufferCharacter :: Char -> TextArea -> TextArea
setEndOfBufferCharacter c ta = ta { taEndOfBufferChar = c }

-- | Update the text area
update :: TextAreaMsg -> TextArea -> TextArea
update msg ta = case msg of
  TextAreaKey ke -> handleKey ke ta
  SetValue txt -> setValue txt ta
  InsertText txt -> insertString txt ta
  Focus -> focus ta
  Blur -> blur ta

-- | Handle key events
handleKey :: KeyEvent -> TextArea -> TextArea
handleKey (KeyEvent key _mod) ta
  | not (taFocused ta) = ta
  | otherwise = case key of
      KeyChar c -> insertChar c ta
      KeyEnter -> insertNewline ta
      KeyBackspace -> deleteBackward ta
      KeyDelete -> deleteForward ta
      KeyLeft -> moveCursorLeft ta
      KeyRight -> moveCursorRight ta
      KeyUp -> cursorUp ta
      KeyDown -> cursorDown ta
      KeyHome -> cursorStart ta
      KeyEnd -> cursorEnd ta
      _ -> ta

-- | Insert a character
insertChar :: Char -> TextArea -> TextArea
insertChar c ta = 
  case taCharLimit ta of
    Just lim | length ta >= lim -> ta
    _ -> insertRune c ta

-- | Insert a newline
insertNewline :: TextArea -> TextArea
insertNewline ta =
  let currentLine = taLines ta V.! taCursorRow ta
      (before, after) = T.splitAt (taCursorCol ta) currentLine
      newLines = V.take (taCursorRow ta) (taLines ta)
              V.++ V.fromList [before, after]
              V.++ V.drop (taCursorRow ta + 1) (taLines ta)
  in adjustOffset $ ta
    { taLines = newLines
    , taCursorRow = taCursorRow ta + 1
    , taCursorCol = 0
    }

-- | Delete character before cursor
deleteBackward :: TextArea -> TextArea
deleteBackward ta
  | taCursorCol ta > 0 =
      let currentLine = taLines ta V.! taCursorRow ta
          (before, after) = T.splitAt (taCursorCol ta) currentLine
          newLine = T.dropEnd 1 before <> after
      in ta
        { taLines = taLines ta V.// [(taCursorRow ta, newLine)]
        , taCursorCol = taCursorCol ta - 1
        }
  | taCursorRow ta > 0 =
      let prevLine = taLines ta V.! (taCursorRow ta - 1)
          currentLine = taLines ta V.! taCursorRow ta
          newLine = prevLine <> currentLine
          newLines = V.take (taCursorRow ta - 1) (taLines ta)
                  V.++ V.singleton newLine
                  V.++ V.drop (taCursorRow ta + 1) (taLines ta)
      in adjustOffset $ ta
        { taLines = newLines
        , taCursorRow = taCursorRow ta - 1
        , taCursorCol = T.length prevLine
        }
  | otherwise = ta

-- | Delete character after cursor
deleteForward :: TextArea -> TextArea
deleteForward ta =
  let currentLine = taLines ta V.! taCursorRow ta
  in if taCursorCol ta < T.length currentLine
     then
       let (before, after) = T.splitAt (taCursorCol ta) currentLine
           newLine = before <> T.drop 1 after
       in ta { taLines = taLines ta V.// [(taCursorRow ta, newLine)] }
     else if taCursorRow ta < V.length (taLines ta) - 1
     then
       let nextLine = taLines ta V.! (taCursorRow ta + 1)
           newLine = currentLine <> nextLine
           newLines = V.take (taCursorRow ta) (taLines ta)
                   V.++ V.singleton newLine
                   V.++ V.drop (taCursorRow ta + 2) (taLines ta)
       in ta { taLines = newLines }
     else ta

-- Cursor movement functions
moveCursorLeft :: TextArea -> TextArea
moveCursorLeft ta
  | taCursorCol ta > 0 = ta { taCursorCol = taCursorCol ta - 1 }
  | taCursorRow ta > 0 = ta
      { taCursorRow = taCursorRow ta - 1
      , taCursorCol = T.length (taLines ta V.! (taCursorRow ta - 1))
      }
  | otherwise = ta

moveCursorRight :: TextArea -> TextArea
moveCursorRight ta =
  let currentLine = taLines ta V.! taCursorRow ta
  in if taCursorCol ta < T.length currentLine
     then ta { taCursorCol = taCursorCol ta + 1 }
     else if taCursorRow ta < V.length (taLines ta) - 1
     then ta { taCursorRow = taCursorRow ta + 1, taCursorCol = 0 }
     else ta

-- | Adjust scroll offset to keep cursor visible
adjustOffset :: TextArea -> TextArea
adjustOffset ta =
  let row = taCursorRow ta
      off = taOffset ta
      h = taHeight ta
      newOffset
        | row < off = row
        | row >= off + h = row - h + 1
        | otherwise = off
  in ta { taOffset = max 0 newOffset }

-- | Render the text area
view :: TextArea -> ByteString
view ta =
  let visibleLines = V.take (taHeight ta) $ V.drop (taOffset ta) (taLines ta)
      isEmpty = V.null (taLines ta) || (V.length (taLines ta) == 1 && T.null (V.head (taLines ta)))
      prompt = maybe (const (taPrompt ta)) id (taPromptFunc ta)
      
      renderLine :: Int -> Text -> Text
      renderLine idx txt = 
        let lineNum = if taShowLineNumbers ta 
                      then T.pack (show (taOffset ta + idx + 1)) <> " "
                      else ""
        in prompt idx <> lineNum <> txt
      
      rendered = if isEmpty && not (T.null (taPlaceholder ta))
                 then V.singleton (prompt 0 <> taPlaceholder ta)
                 else V.imap renderLine visibleLines
      
      -- Pad with end of buffer chars
      numVisible = V.length rendered
      padding = if numVisible < taHeight ta
                then V.replicate (taHeight ta - numVisible) 
                     (prompt numVisible <> T.singleton (taEndOfBufferChar ta))
                else V.empty
      
      output = rendered V.++ padding
  in TE.encodeUtf8 $ T.unlines $ V.toList output
