{-# LANGUAGE OverloadedStrings #-}

-- | Timer Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/timer
--
-- Demonstrates a countdown timer using tick subscriptions.
--
-- Controls:
-- - Space: Start/Stop timer
-- - r: Reset timer
-- - q/Esc: Quit
--
-- Run with: stack run example-timer

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)
import Text.Printf (printf)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Timer duration in seconds
timerDuration :: Int
timerDuration = 10

-- | Application state
data Model = Model
  { timeRemaining :: !Int      -- Centiseconds remaining
  , running :: !Bool
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = Tick
  | Toggle
  | Reset
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { timeRemaining = timerDuration * 100  -- Convert to centiseconds
  , running = False
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  Tick
    | running model && timeRemaining model > 0 ->
        model { timeRemaining = timeRemaining model - 1 }
    | running model && timeRemaining model <= 0 ->
        model { running = False }
    | otherwise -> model
  Toggle -> model { running = not (running model) }
  Reset -> model { timeRemaining = timerDuration * 100, running = False }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyChar ' ' -> Toggle
  KeyChar 'r' -> Reset
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

timerStyle :: Model -> Style
timerStyle model
  | timeRemaining model <= 0   = bold <> foreground red
  | timeRemaining model <= 300 = bold <> foreground yellow
  | otherwise                  = bold <> foreground green

statusRunning :: Style
statusRunning = bold <> foreground green

statusPaused :: Style
statusPaused = faint

statusDone :: Style
statusDone = bold <> foreground red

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
    secs = timeRemaining model `div` 100
    centis = timeRemaining model `mod` 100
    timeStr = BS8.pack $ printf "%02d.%02d" secs centis
    
    actionText = if running model then "Stop" else "Start"
    
    statusText
      | timeRemaining model <= 0 = render statusDone "TIME'S UP!"
      | running model            = render statusRunning "Running"
      | otherwise                = render statusPaused "Paused"
    
    content = joinVertical posCenter
      [ render titleStyle "COUNTDOWN TIMER"
      , ""
      , render (timerStyle model) timeStr
      , ""
      , statusText
      , ""
      , render dimStyle $ "Space: " <> actionText <> "   r: Reset   q: Quit"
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
  putStrLn "=== TIMER DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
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
      model' <- if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> return (update (handleKey ke) model)
            _ -> return model
        else return model
      
      -- Tick every 10ms (centisecond precision)
      threadDelay 10000
      runLoop (update Tick model')
