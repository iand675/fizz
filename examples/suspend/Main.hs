{-# LANGUAGE OverloadedStrings #-}

-- | Suspend Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/suspend
--
-- Demonstrates suspending and resuming a TUI application.
-- Press Ctrl+Z to suspend (or 's' to simulate), then 'fg' to resume.
--
-- Controls:
-- - s: Simulate suspend (restore terminal, pause)
-- - j/k or Up/Down: Navigate
-- - q/Esc: Quit
--
-- Run with: stack run example-suspend

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..), TerminalAttributes)
import System.Posix.IO (stdInput)
import System.Posix.Signals (signalProcess, sigTSTP)
import System.Posix.Process (getProcessID)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Menu items
menuItems :: [String]
menuItems =
  [ "Continue Working"
  , "Save Progress"
  , "Load Previous"
  , "Settings"
  , "About"
  , "Exit"
  ]

-- | Application state
data Model = Model
  { selected :: !Int
  , suspendCount :: !Int
  , shouldQuit :: !Bool
  , shouldSuspend :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = MoveUp
  | MoveDown
  | Suspend
  | Resumed
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { selected = 0
  , suspendCount = 0
  , shouldQuit = False
  , shouldSuspend = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  MoveUp -> model { selected = max 0 (selected model - 1) }
  MoveDown -> model { selected = min (length menuItems - 1) (selected model + 1) }
  Suspend -> model { shouldSuspend = True }
  Resumed -> model { shouldSuspend = False, suspendCount = suspendCount model + 1 }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyUp       -> MoveUp
  KeyDown     -> MoveDown
  KeyChar 'k' -> MoveUp
  KeyChar 'j' -> MoveDown
  KeyChar 's' -> Suspend
  KeyChar 'z' -> Suspend  -- Ctrl+Z simulation
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground yellow

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground yellow <> padding 1 2

selectedStyle :: Style
selectedStyle = bold <> foreground green

normalStyle :: Style
normalStyle = emptyStyle

statusStyle :: Style
statusStyle = faint

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "SUSPEND/RESUME DEMO"
      , ""
      , menuList
      , ""
      , render statusStyle ("Suspend count: " <> BS8.pack (show (suspendCount model)))
      , ""
      , render dimStyle "↑/k ↓/j: Navigate • s: Suspend • q: Quit"
      ]
    
    menuList = joinVertical posLeft $ zipWith renderItem [0..] menuItems
    
    renderItem :: Int -> String -> BS.ByteString
    renderItem idx item =
      let style = if idx == selected model then selectedStyle else normalStyle
          marker = if idx == selected model then render selectedStyle "▶ " else "  "
      in marker <> render style (BS8.pack item)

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
  
  runLoop initModel oldAttrs
  
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== SUSPEND DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn "\nThe suspend feature ('s' key) temporarily restores"
  putStrLn "the terminal to its normal state, allowing you to"
  putStrLn "interact with the shell. Press Enter to resume."
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> TerminalAttributes -> IO ()
runLoop model oldAttrs = do
  BS.hPut stdout (view model)
  hFlush stdout
  
  if shouldQuit model
    then return ()
    else if shouldSuspend model
      then do
        -- Suspend: restore terminal state
        BS.hPut stdout Seq.showCursor
        BS.hPut stdout Seq.disableAltScreen
        hFlush stdout
        setTerminalAttributes stdInput oldAttrs Immediately
        
        putStrLn "\nApplication suspended."
        putStrLn "Press Enter to resume..."
        _ <- getLine
        
        -- Resume: restore TUI state
        let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
        setTerminalAttributes stdInput newAttrs Immediately
        BS.hPut stdout Seq.enableAltScreen
        BS.hPut stdout Seq.hideCursor
        hFlush stdout
        
        runLoop (update Resumed model) oldAttrs
      else do
        hasInput <- hReady stdin
        if hasInput
          then do
            c <- BS.hGetSome stdin 32
            case parseInput c of
              InputKey ke -> runLoop (update (handleKey ke) model) oldAttrs
              _ -> runLoop model oldAttrs
          else do
            threadDelay 16000
            runLoop model oldAttrs
