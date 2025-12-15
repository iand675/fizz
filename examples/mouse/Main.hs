{-# LANGUAGE OverloadedStrings #-}

-- | Mouse Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/mouse
--
-- Demonstrates mouse input handling including clicks, scroll,
-- and movement tracking.
--
-- Controls:
-- - Mouse click: Record click position
-- - Mouse scroll: Record scroll events
-- - q/Esc: Quit
--
-- Run with: stack run example-mouse

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..), MouseEvent(..), MouseButton(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Event log entry
data EventEntry = EventEntry
  { eventType :: !String
  , eventX :: !Int
  , eventY :: !Int
  } deriving (Show)

-- | Application state
data Model = Model
  { events :: ![EventEntry]  -- Recent events (newest first)
  , lastX :: !Int
  , lastY :: !Int
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = MouseClick Int Int MouseButton
  | MouseScroll Int Int Bool  -- Bool = up
  | MouseMove Int Int
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { events = []
  , lastX = 0
  , lastY = 0
  , shouldQuit = False
  }

-- | Maximum events to keep
maxEvents :: Int
maxEvents = 8

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  MouseClick x y btn ->
    let entry = EventEntry (buttonName btn ++ " click") x y
    in model { events = take maxEvents (entry : events model), lastX = x, lastY = y }
  MouseScroll x y up ->
    let dir = if up then "Scroll up" else "Scroll down"
        entry = EventEntry dir x y
    in model { events = take maxEvents (entry : events model), lastX = x, lastY = y }
  MouseMove x y ->
    model { lastX = x, lastY = y }
  Quit -> model { shouldQuit = True }
  NoOp -> model
  where
    buttonName :: MouseButton -> String
    buttonName MouseLeft = "Left"
    buttonName MouseRight = "Right"
    buttonName MouseMiddle = "Middle"
    buttonName MouseWheelUp = "Wheel up"
    buttonName MouseWheelDown = "Wheel down"
    buttonName MouseNone = "None"

-- | Convert input events to messages
handleInput :: InputEvent -> Msg
handleInput (InputKey (KeyEvent key _)) = case key of
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp
handleInput (InputMouse me) = case mouseButton me of
  MouseWheelUp -> MouseScroll (mouseX me) (mouseY me) True
  MouseWheelDown -> MouseScroll (mouseX me) (mouseY me) False
  MouseNone -> NoOp  -- Ignore no-button events
  btn -> MouseClick (mouseX me) (mouseY me) btn
handleInput _ = NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

positionStyle :: Style
positionStyle = bold <> foreground yellow

eventTypeStyle :: Style
eventTypeStyle = foreground cyan

coordStyle :: Style
coordStyle = foreground yellow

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
    posStr = "(" ++ show (lastX model) ++ ", " ++ show (lastY model) ++ ")"
    
    content = joinVertical posLeft
      [ render titleStyle "MOUSE DEMO"
      , ""
      , "Mouse position: " <> render positionStyle (BS8.pack posStr)
      , ""
      , render bold "Recent Events:"
      , eventLog
      , ""
      , render dimStyle "Click, scroll, or move mouse • q: Quit"
      ]
    
    eventLog = if null (events model)
      then render dimStyle "(no events)"
      else joinVertical posLeft $ map renderEvent (events model)
    
    renderEvent :: EventEntry -> BS.ByteString
    renderEvent entry = 
      "  " <> render eventTypeStyle (BS8.pack $ take 15 (eventType entry ++ replicate 15 ' ')) <>
      " at " <> render coordStyle (BS8.pack $ "(" ++ show (eventX entry) ++ ", " ++ show (eventY entry) ++ ")")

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
  BS.hPut stdout Seq.enableMouseTracking
  hFlush stdout
  
  runLoop initModel
  
  BS.hPut stdout Seq.disableMouseTracking
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== MOUSE DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "This demo shows mouse event handling."
  putStrLn "Run in a terminal to interact with mouse."
  putStrLn ""
  -- Show sample view with some fake events
  let sampleModel = initModel 
        { events = 
            [ EventEntry "Left click" 10 5
            , EventEntry "Scroll up" 10 5
            , EventEntry "Right click" 20 10
            ]
        , lastX = 20
        , lastY = 10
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
      if hasInput
        then do
          c <- BS.hGetSome stdin 32
          let event = parseInput c
              model' = update (handleInput event) model
          runLoop model'
        else do
          threadDelay 16000
          runLoop model
