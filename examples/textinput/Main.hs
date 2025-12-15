{-# LANGUAGE OverloadedStrings #-}

-- | Text Input Demo
--
-- Demonstrates basic text input handling with placeholder text,
-- character limits, and password masking.
--
-- Run with: stack run example-textinput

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

-- | A text field
data TextField = TextField
  { tfValue :: !T.Text
  , tfCursor :: !Int
  , tfPlaceholder :: !T.Text
  , tfMasked :: !Bool
  } deriving (Show)

-- | Create a new text field
newTextField :: T.Text -> Bool -> TextField
newTextField placeholder masked = TextField
  { tfValue = ""
  , tfCursor = 0
  , tfPlaceholder = placeholder
  , tfMasked = masked
  }

-- | Application state
data Model = Model
  { usernameField :: !TextField
  , passwordField :: !TextField
  , emailField    :: !TextField
  , activeField   :: !Int
  , shouldQuit    :: !Bool
  , submitted     :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { usernameField = newTextField "Enter username" False
  , passwordField = newTextField "Enter password" True
  , emailField    = newTextField "email@example.com" False
  , activeField   = 0
  , shouldQuit    = False
  , submitted     = False
  }

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model
  | submitted model = case key of
      KeyChar 'q' -> model { shouldQuit = True }
      KeyEscape   -> model { shouldQuit = True }
      KeyEnter    -> initModel  -- Reset
      _           -> model
  | otherwise = case key of
      KeyChar 'q' | activeField model == 0 && T.null (tfValue (usernameField model)) -> 
        model { shouldQuit = True }
      KeyEscape -> model { shouldQuit = True }
      KeyTab -> model { activeField = (activeField model + 1) `mod` 3 }
      KeyDown -> model { activeField = (activeField model + 1) `mod` 3 }
      KeyUp -> model { activeField = (activeField model - 1) `mod` 3 }
      KeyEnter -> model { submitted = True }
      _ -> updateActiveField key model

-- | Update the active field
updateActiveField :: Key -> Model -> Model
updateActiveField key model = case activeField model of
  0 -> model { usernameField = updateTextField key (usernameField model) }
  1 -> model { passwordField = updateTextField key (passwordField model) }
  2 -> model { emailField = updateTextField key (emailField model) }
  _ -> model

-- | Update a text field
updateTextField :: Key -> TextField -> TextField
updateTextField key tf = case key of
  KeyChar c -> tf 
    { tfValue = T.take (tfCursor tf) (tfValue tf) <> T.singleton c <> T.drop (tfCursor tf) (tfValue tf)
    , tfCursor = tfCursor tf + 1 
    }
  KeyBackspace -> 
    if tfCursor tf > 0
    then tf 
      { tfValue = T.take (tfCursor tf - 1) (tfValue tf) <> T.drop (tfCursor tf) (tfValue tf)
      , tfCursor = tfCursor tf - 1 
      }
    else tf
  KeyDelete ->
    if tfCursor tf < T.length (tfValue tf)
    then tf { tfValue = T.take (tfCursor tf) (tfValue tf) <> T.drop (tfCursor tf + 1) (tfValue tf) }
    else tf
  KeyLeft -> tf { tfCursor = max 0 (tfCursor tf - 1) }
  KeyRight -> tf { tfCursor = min (T.length (tfValue tf)) (tfCursor tf + 1) }
  KeyHome -> tf { tfCursor = 0 }
  KeyEnd -> tf { tfCursor = T.length (tfValue tf) }
  _ -> tf

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

successBoxStyle :: Style
successBoxStyle = border roundedBorder <> borderForeground green <> padding 1 2

successTitleStyle :: Style
successTitleStyle = bold <> foreground green

labelStyle :: Style
labelStyle = foreground white

selectedMarkerStyle :: Style
selectedMarkerStyle = bold <> foreground yellow

placeholderStyle :: Style
placeholderStyle = faint

cursorStyle :: Style
cursorStyle = reverse

dimStyle :: Style
dimStyle = faint

-- | Render the view
viewModel :: Model -> BS.ByteString
viewModel model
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
    content = joinVertical posLeft
      [ render titleStyle "TEXT INPUT DEMO"
      , ""
      , fieldIndicator 0 <> render labelStyle " Username:"
      , "  " <> renderField (activeField model == 0) (usernameField model)
      , ""
      , fieldIndicator 1 <> render labelStyle " Password:"
      , "  " <> renderField (activeField model == 1) (passwordField model)
      , ""
      , fieldIndicator 2 <> render labelStyle " Email:"
      , "  " <> renderField (activeField model == 2) (emailField model)
      , ""
      , render dimStyle "Tab/↑↓: Switch fields  Enter: Submit  Esc: Quit"
      ]
    
    fieldIndicator :: Int -> BS.ByteString
    fieldIndicator n
      | activeField model == n = render selectedMarkerStyle "▸"
      | otherwise = " "
    
    renderField :: Bool -> TextField -> BS.ByteString
    renderField isActive tf =
      let val = if tfMasked tf then T.replicate (T.length (tfValue tf)) "*" else tfValue tf
          cur = tfCursor tf
      in if T.null (tfValue tf) && not isActive
         then render placeholderStyle (TE.encodeUtf8 (tfPlaceholder tf))
         else if isActive
              then let before = TE.encodeUtf8 $ T.take cur val
                       cursorChar = if cur < T.length val then T.singleton (T.index val cur) else " "
                       after = TE.encodeUtf8 $ T.drop (cur + 1) val
                   in before <> render cursorStyle (TE.encodeUtf8 cursorChar) <> after
              else TE.encodeUtf8 val

viewSubmitted :: Model -> BS.ByteString
viewSubmitted model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render successBoxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render successTitleStyle "FORM SUBMITTED!"
      , ""
      , "Username: " <> TE.encodeUtf8 (tfValue (usernameField model))
      , "Password: " <> TE.encodeUtf8 (T.replicate (T.length (tfValue (passwordField model))) "*")
      , "Email:    " <> TE.encodeUtf8 (tfValue (emailField model))
      , ""
      , render dimStyle "Enter: New form  q/Esc: Quit"
      ]

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

runInteractive :: IO ()
runInteractive = do
  -- Set up terminal
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  
  -- Enter alternate screen and hide cursor
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  
  -- Run the main loop
  runLoop initModel
  
  -- Cleanup
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  
  putStrLn "Goodbye!"

runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== TEXT INPUT DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "This demo shows text input fields with placeholders."
  putStrLn "In interactive mode, you can:"
  putStrLn "  - Type to enter text"
  putStrLn "  - Tab to switch between fields"
  putStrLn "  - Enter to submit the form"
  putStrLn ""
  BS.hPut stdout (viewModel initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (viewModel model)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Wait for input
      c <- BS.hGetSome stdin 32
      case parseInput c of
        InputKey ke -> runLoop (handleKey ke model)
        _ -> runLoop model
