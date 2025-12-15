{-# LANGUAGE OverloadedStrings #-}

-- | Form Demo
--
-- Demonstrates the Hex.Form module for building
-- interactive multi-field forms.
--
-- Run with: stack run example-form

module Main (main) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style
import Prelude hiding (reverse)

-- | Form field types
data FieldType = TextField | PasswordField | SelectField | ConfirmField
  deriving (Show, Eq)

-- | A form field
data Field = Field
  { fieldLabel :: !T.Text
  , fieldValue :: !T.Text
  , fieldType  :: !FieldType
  , fieldOptions :: ![T.Text]  -- For select fields
  , fieldCursor :: !Int
  } deriving (Show)

-- | Application state
data Model = Model
  { fields :: ![Field]
  , currentField :: !Int
  , submitted :: !Bool
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { fields =
      [ Field "Name" "" TextField [] 0
      , Field "Email" "" TextField [] 0
      , Field "Password" "" PasswordField [] 0
      , Field "Country" "United States" SelectField 
          ["United States", "Canada", "United Kingdom", "Germany", "France", "Japan"] 0
      , Field "Subscribe to newsletter?" "Yes" ConfirmField ["Yes", "No"] 0
      ]
  , currentField = 0
  , submitted = False
  , shouldQuit = False
  }

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model
  | submitted model = case key of
      KeyChar 'q' -> model { shouldQuit = True }
      KeyEscape   -> model { shouldQuit = True }
      KeyEnter    -> initModel
      _           -> model
  | otherwise = case key of
      KeyEscape -> model { shouldQuit = True }
      KeyUp -> model { currentField = max 0 (currentField model - 1) }
      KeyDown -> model { currentField = min (length (fields model) - 1) (currentField model + 1) }
      KeyTab -> model { currentField = (currentField model + 1) `mod` length (fields model) }
      KeyEnter -> 
        if currentField model == length (fields model) - 1
        then model { submitted = True }
        else model { currentField = currentField model + 1 }
      _ -> model { fields = updateCurrentField key model }

-- | Update the current field based on key input
updateCurrentField :: Key -> Model -> [Field]
updateCurrentField key model = 
  let idx = currentField model
      flds = fields model
      field = flds !! idx
      newField = updateField key field
  in take idx flds ++ [newField] ++ drop (idx + 1) flds

-- | Update a single field
updateField :: Key -> Field -> Field
updateField key field = case fieldType field of
  TextField -> updateTextField key field
  PasswordField -> updateTextField key field
  SelectField -> updateSelectField key field
  ConfirmField -> updateSelectField key field

-- | Update text field
updateTextField :: Key -> Field -> Field
updateTextField key field = case key of
  KeyChar c -> field { fieldValue = T.take (fieldCursor field) (fieldValue field) 
                                 <> T.singleton c 
                                 <> T.drop (fieldCursor field) (fieldValue field)
                     , fieldCursor = fieldCursor field + 1 }
  KeyBackspace -> 
    if fieldCursor field > 0
    then field { fieldValue = T.take (fieldCursor field - 1) (fieldValue field) 
                           <> T.drop (fieldCursor field) (fieldValue field)
               , fieldCursor = fieldCursor field - 1 }
    else field
  KeyLeft -> field { fieldCursor = max 0 (fieldCursor field - 1) }
  KeyRight -> field { fieldCursor = min (T.length (fieldValue field)) (fieldCursor field + 1) }
  KeyHome -> field { fieldCursor = 0 }
  KeyEnd -> field { fieldCursor = T.length (fieldValue field) }
  _ -> field

-- | Update select field
updateSelectField :: Key -> Field -> Field
updateSelectField key field = case key of
  KeyLeft -> cycleOption (-1) field
  KeyRight -> cycleOption 1 field
  KeyChar ' ' -> cycleOption 1 field
  _ -> field

-- | Cycle through options
cycleOption :: Int -> Field -> Field
cycleOption delta field =
  let opts = fieldOptions field
      currentIdx = maybe 0 id $ lookup (fieldValue field) (zip opts [0..])
      newIdx = (currentIdx + delta) `mod` length opts
  in field { fieldValue = opts !! newIdx }

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground blue

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground blue <> padding 1 2

successBoxStyle :: Style
successBoxStyle = border roundedBorder <> borderForeground green <> padding 1 2

successTitleStyle :: Style
successTitleStyle = bold <> foreground green

labelStyle :: Style
labelStyle = foreground white

selectedMarkerStyle :: Style
selectedMarkerStyle = bold <> foreground yellow

cursorStyle :: Style
cursorStyle = reverse

selectStyle :: Style
selectStyle = foreground cyan

confirmYesStyle :: Style
confirmYesStyle = foreground green

confirmNoStyle :: Style
confirmNoStyle = foreground red

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model
  | submitted model = viewSubmitted model
  | otherwise = viewForm model

viewForm :: Model -> BS.ByteString
viewForm model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    content = joinVertical posLeft $
      [ render titleStyle "REGISTRATION FORM"
      , ""
      ] ++ fieldViews ++
      [ ""
      , render dimStyle "↑↓/Tab: Navigate  ←→/Space: Options  Enter: Next  Esc: Quit"
      ]
    
    fieldViews = zipWith (renderFieldRow (currentField model)) [0..] (fields model)

renderFieldRow :: Int -> Int -> Field -> BS.ByteString
renderFieldRow activeIdx idx field =
  let marker = if activeIdx == idx then render selectedMarkerStyle "▸ " else "  "
      label = TE.encodeUtf8 (fieldLabel field) <> ": "
      value = renderFieldValue (activeIdx == idx) field
  in marker <> render labelStyle label <> value

renderFieldValue :: Bool -> Field -> BS.ByteString
renderFieldValue isActive field = case fieldType field of
  TextField -> 
    let val = fieldValue field
        cur = fieldCursor field
    in if isActive
       then let before = TE.encodeUtf8 $ T.take cur val
                cursorChar = if cur < T.length val then T.singleton (T.index val cur) else " "
                after = TE.encodeUtf8 $ T.drop (cur + 1) val
            in before <> render cursorStyle (TE.encodeUtf8 cursorChar) <> after
       else TE.encodeUtf8 val
  PasswordField ->
    let val = T.replicate (T.length (fieldValue field)) "*"
        cur = fieldCursor field
    in if isActive
       then let before = TE.encodeUtf8 $ T.take cur val
                cursorChar = if cur < T.length val then T.singleton (T.index val cur) else " "
                after = TE.encodeUtf8 $ T.drop (cur + 1) val
            in before <> render cursorStyle (TE.encodeUtf8 cursorChar) <> after
       else TE.encodeUtf8 val
  SelectField ->
    if isActive
    then render selectStyle ("◀ " <> TE.encodeUtf8 (fieldValue field) <> " ▶")
    else TE.encodeUtf8 (fieldValue field)
  ConfirmField ->
    let style = if fieldValue field == "Yes" then confirmYesStyle else confirmNoStyle
    in if isActive
       then render style ("◀ " <> TE.encodeUtf8 (fieldValue field) <> " ▶")
       else TE.encodeUtf8 (fieldValue field)

viewSubmitted :: Model -> BS.ByteString
viewSubmitted model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render successBoxStyle content
  ]
  where
    content = joinVertical posLeft $
      [ render successTitleStyle "REGISTRATION COMPLETE!"
      , ""
      ] ++ map renderSubmittedField (fields model) ++
      [ ""
      , render dimStyle "Enter: New form  q/Esc: Quit"
      ]
    
    renderSubmittedField :: Field -> BS.ByteString
    renderSubmittedField field = 
      TE.encodeUtf8 (fieldLabel field) <> ": " <>
      case fieldType field of
        PasswordField -> TE.encodeUtf8 $ T.replicate (T.length (fieldValue field)) "*"
        _ -> TE.encodeUtf8 (fieldValue field)

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

runInteractive :: IO ()
runInteractive = do
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  runLoop initModel
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== FORM DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (view model)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Wait for input
      c <- BS.hGetSome stdin 32
      let event = parseInput c
      case event of
        InputKey ke -> runLoop (handleKey ke model)
        _ -> runLoop model
