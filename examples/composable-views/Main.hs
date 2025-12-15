{-# LANGUAGE OverloadedStrings #-}

-- | Composable Views Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/composable-views
--
-- Demonstrates composing multiple sub-models and views together.
-- Shows a timer, counter, and spinner working independently.
--
-- Controls:
-- - Tab: Switch focus between components
-- - Space: Interact with focused component
-- - r: Reset focused component
-- - q/Esc: Quit
--
-- Run with: stack run example-composable-views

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
import Fizz.Sequence (utf8)
import Fizz.Style

-- | Focus state
data Focus = FocusTimer | FocusCounter | FocusSpinner
  deriving (Eq, Show)

-- | Timer sub-model
data TimerModel = TimerModel
  { timerRunning :: !Bool
  , timerValue :: !Int  -- centiseconds
  } deriving (Show)

-- | Counter sub-model
data CounterModel = CounterModel
  { counterValue :: !Int
  } deriving (Show)

-- | Spinner sub-model
data SpinnerModel = SpinnerModel
  { spinnerRunning :: !Bool
  , spinnerFrame :: !Int
  } deriving (Show)

-- | Combined application state
data Model = Model
  { timer :: !TimerModel
  , counter :: !CounterModel
  , spinner :: !SpinnerModel
  , focus :: !Focus
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = SwitchFocus
  | Interact
  | Reset
  | Tick
  | Quit
  | NoOp
  deriving (Show)

-- | Initial models
initTimer :: TimerModel
initTimer = TimerModel False 0

initCounter :: CounterModel
initCounter = CounterModel 0

initSpinner :: SpinnerModel
initSpinner = SpinnerModel False 0

initModel :: Model
initModel = Model
  { timer = initTimer
  , counter = initCounter
  , spinner = initSpinner
  , focus = FocusTimer
  , shouldQuit = False
  }

-- | Spinner frames (as ByteStrings with proper UTF-8 encoding)
spinnerFrames :: [BS.ByteString]
spinnerFrames = map utf8 ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  SwitchFocus -> model { focus = nextFocus (focus model) }
  
  Interact -> case focus model of
    FocusTimer -> model { timer = (timer model) { timerRunning = not (timerRunning (timer model)) } }
    FocusCounter -> model { counter = (counter model) { counterValue = counterValue (counter model) + 1 } }
    FocusSpinner -> model { spinner = (spinner model) { spinnerRunning = not (spinnerRunning (spinner model)) } }
  
  Reset -> case focus model of
    FocusTimer -> model { timer = initTimer }
    FocusCounter -> model { counter = initCounter }
    FocusSpinner -> model { spinner = initSpinner }
  
  Tick -> model
    { timer = if timerRunning (timer model)
              then (timer model) { timerValue = timerValue (timer model) + 1 }
              else timer model
    , spinner = if spinnerRunning (spinner model)
                then (spinner model) { spinnerFrame = (spinnerFrame (spinner model) + 1) `mod` length spinnerFrames }
                else spinner model
    }
  
  Quit -> model { shouldQuit = True }
  NoOp -> model
  where
    nextFocus FocusTimer = FocusCounter
    nextFocus FocusCounter = FocusSpinner
    nextFocus FocusSpinner = FocusTimer

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyTab      -> SwitchFocus
  KeyChar ' ' -> Interact
  KeyChar 'r' -> Reset
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

componentBoxFocused :: Style
componentBoxFocused = border normalBorder <> borderForeground yellow

componentBoxNormal :: Style
componentBoxNormal = border normalBorder <> borderForeground white <> faint

focusMarkerStyle :: Style
focusMarkerStyle = bold <> foreground yellow

componentTitleStyle :: Style
componentTitleStyle = bold

timerValueStyle :: Style
timerValueStyle = bold <> foreground cyan

counterValueStyle :: Style
counterValueStyle = bold <> foreground green

spinnerValueStyle :: Style
spinnerValueStyle = bold <> foreground magenta

runningStyle :: Style
runningStyle = foreground green

stoppedStyle :: Style
stoppedStyle = faint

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
      [ render titleStyle "COMPOSABLE VIEWS DEMO"
      , ""
      , componentRow
      , ""
      , render dimStyle "Tab: Switch • Space: Interact • r: Reset • q: Quit"
      ]
    
    componentRow = joinHorizontal posTop
      [ timerComponent
      , "  "
      , counterComponent
      , "  "
      , spinnerComponent
      ]
    
    focusMarker f = if focus model == f then render focusMarkerStyle "▶ " else "  "
    
    timerComponent = 
      let style = if focus model == FocusTimer then componentBoxFocused else componentBoxNormal
          secs = timerValue (timer model) `div` 100
          centis = timerValue (timer model) `mod` 100
          timeDisplay = BS8.pack $ printf "%02d.%02d" secs centis
          statusText = if timerRunning (timer model) 
                       then render runningStyle "Running" 
                       else render stoppedStyle "Stopped"
      in render style $ joinVertical posLeft
           [ focusMarker FocusTimer <> render componentTitleStyle "Timer"
           , render timerValueStyle timeDisplay
           , statusText
           ]
    
    counterComponent =
      let style = if focus model == FocusCounter then componentBoxFocused else componentBoxNormal
          countDisplay = BS8.pack $ printf "%4d" (counterValue (counter model))
      in render style $ joinVertical posLeft
           [ focusMarker FocusCounter <> render componentTitleStyle "Counter"
           , render counterValueStyle countDisplay
           , render dimStyle "Press space"
           ]
    
    spinnerComponent =
      let style = if focus model == FocusSpinner then componentBoxFocused else componentBoxNormal
          spinnerChar = if spinnerRunning (spinner model)
                        then spinnerFrames !! spinnerFrame (spinner model)
                        else utf8 "○"
          statusText = if spinnerRunning (spinner model)
                       then render runningStyle "Spinning"
                       else render stoppedStyle "Idle"
      in render style $ joinVertical posLeft
           [ focusMarker FocusSpinner <> render componentTitleStyle "Spinner"
           , render spinnerValueStyle spinnerChar
           , statusText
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
  putStrLn "=== COMPOSABLE VIEWS DEMO (Non-interactive) ==="
  putStrLn ""
  let sampleModel = initModel
        { timer = TimerModel True 1234
        , counter = CounterModel 42
        , spinner = SpinnerModel True 3
        , focus = FocusCounter
        }
  BS.hPut stdout (view sampleModel)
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
      
      -- Tick for animations
      threadDelay 10000
      runLoop (update Tick model')
