{-# LANGUAGE OverloadedStrings #-}

-- | Help Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/help
--
-- Demonstrates a help bubble/overlay that can be toggled.
-- Shows key bindings when '?' is pressed.
--
-- Controls:
-- - ?: Toggle help
-- - j/k or Up/Down: Navigate
-- - Enter: Select
-- - q/Esc: Quit
--
-- Run with: stack run example-help

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Menu items
menuItems :: [String]
menuItems =
  [ "New File"
  , "Open File"
  , "Save"
  , "Save As..."
  , "Settings"
  , "Exit"
  ]

-- | Application state
data Model = Model
  { selected :: !Int
  , showHelp :: !Bool
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = MoveUp
  | MoveDown
  | Select
  | ToggleHelp
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { selected = 0
  , showHelp = False
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  MoveUp -> model { selected = max 0 (selected model - 1) }
  MoveDown -> model { selected = min (length menuItems - 1) (selected model + 1) }
  Select -> model  -- In a real app, this would do something
  ToggleHelp -> model { showHelp = not (showHelp model) }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyUp       -> MoveUp
  KeyDown     -> MoveDown
  KeyChar 'k' -> MoveUp
  KeyChar 'j' -> MoveDown
  KeyEnter    -> Select
  KeyChar '?' -> ToggleHelp
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground green

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground green <> padding 1 2

helpBoxStyle :: Style
helpBoxStyle = border roundedBorder <> borderForeground cyan <> padding 1 2

helpTitleStyle :: Style
helpTitleStyle = bold <> foreground white

keyStyle :: Style
keyStyle = foreground yellow

selectedStyle :: Style
selectedStyle = bold <> foreground yellow

normalStyle :: Style
normalStyle = emptyStyle

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle menuContent
  , if showHelp model then "\n" <> render helpBoxStyle helpContent else ""
  ]
  where
    menuContent = joinVertical posLeft
      [ render titleStyle "MAIN MENU"
      , ""
      , menuView
      , ""
      , render dimStyle "? for help"
      ]
    
    menuView = joinVertical posLeft $ zipWith renderItem [0..] menuItems
    
    renderItem :: Int -> String -> BS.ByteString
    renderItem idx item =
      let style = if idx == selected model then selectedStyle else normalStyle
          marker = if idx == selected model then "▶ " else "  "
      in render style (marker <> BS8.pack item)
    
    helpContent = joinVertical posLeft
      [ render helpTitleStyle "Key Bindings"
      , ""
      , render keyStyle "↑/k" <> "      Move up"
      , render keyStyle "↓/j" <> "      Move down"
      , render keyStyle "Enter" <> "    Select item"
      , render keyStyle "?" <> "        Toggle this help"
      , render keyStyle "q/Esc" <> "    Quit"
      ]

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

-- | Run in interactive mode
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

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== HELP DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel { showHelp = True })
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  BS.hPut stdout (view model)
  hFlush stdout
  
  if shouldQuit model
    then return ()
    else do
      hasInput <- hReady stdin
      if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> runLoop (update (handleKey ke) model)
            _ -> runLoop model
        else do
          threadDelay 16000
          runLoop model
