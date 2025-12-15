{-# LANGUAGE OverloadedStrings #-}

-- | Realtime Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/realtime
--
-- Demonstrates real-time updates using subscriptions.
-- Shows a live clock and system metrics.
--
-- Controls:
-- - q/Esc: Quit
--
-- Run with: stack run example-realtime

module Main (main) where

import Control.Concurrent (threadDelay)
import Data.Time.Clock (getCurrentTime, UTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)
import System.Random (randomRIO)
import Text.Printf (printf)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Application state
data Model = Model
  { currentTime :: !String
  , cpuUsage :: !Float
  , memUsage :: !Float
  , networkIn :: !Int
  , networkOut :: !Int
  , tickCount :: !Int
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = Tick UTCTime Float Float Int Int
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { currentTime = "--:--:--"
  , cpuUsage = 0.0
  , memUsage = 0.0
  , networkIn = 0
  , networkOut = 0
  , tickCount = 0
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  Tick time cpu mem netIn netOut -> model
    { currentTime = formatTime defaultTimeLocale "%H:%M:%S" time
    , cpuUsage = cpu
    , memUsage = mem
    , networkIn = netIn
    , networkOut = netOut
    , tickCount = tickCount model + 1
    }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground cyan

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground cyan <> padding 1 2

timeStyle :: Style
timeStyle = bold <> foreground yellow

tickStyle :: Style
tickStyle = faint

labelStyle :: Style
labelStyle = bold

cpuBarStyle :: Style
cpuBarStyle = foreground green

memBarStyle :: Style
memBarStyle = foreground magenta

barEmptyStyle :: Style
barEmptyStyle = faint

netInStyle :: Style
netInStyle = foreground green

netOutStyle :: Style
netOutStyle = foreground red

dimStyle :: Style
dimStyle = faint

-- | Render a metric bar
renderBar :: Style -> Float -> Int -> BS.ByteString
renderBar barStyle value barWidth =
  let filled = round (value * fromIntegral barWidth / 100)
      empty = barWidth - filled
  in render barStyle (BS8.pack $ replicate filled '█') <>
     render barEmptyStyle (BS8.pack $ replicate empty '░')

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
      [ render titleStyle "REALTIME MONITOR"
      , ""
      , render labelStyle "Current Time:  " <> render timeStyle (BS8.pack $ currentTime model)
      , render labelStyle "Tick Count:    " <> render tickStyle (BS8.pack $ show $ tickCount model)
      , ""
      , render labelStyle "CPU Usage:     " <> renderBar cpuBarStyle (cpuUsage model) 25 <> 
        "  " <> BS8.pack (printf "%5.1f%%" (cpuUsage model))
      , ""
      , render labelStyle "Memory:        " <> renderBar memBarStyle (memUsage model) 25 <>
        "  " <> BS8.pack (printf "%5.1f%%" (memUsage model))
      , ""
      , render labelStyle "Network:       ↓ " <> render netInStyle (BS8.pack $ printf "%6d KB/s" (networkIn model)) <>
        "    ↑ " <> render netOutStyle (BS8.pack $ printf "%6d KB/s" (networkOut model))
      , ""
      , render dimStyle "q: Quit"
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
  putStrLn "=== REALTIME MONITOR DEMO (Non-interactive) ==="
  putStrLn ""
  now <- getCurrentTime
  let sampleModel = initModel
        { currentTime = formatTime defaultTimeLocale "%H:%M:%S" now
        , cpuUsage = 42.5
        , memUsage = 67.3
        , networkIn = 1234
        , networkOut = 567
        , tickCount = 100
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
      
      -- Simulate real-time data
      now <- getCurrentTime
      cpu <- randomRIO (20, 80) :: IO Float
      mem <- (\x -> 50 + x) <$> (randomRIO (-10, 20) :: IO Float)
      netIn <- randomRIO (500, 2000) :: IO Int
      netOut <- randomRIO (100, 800) :: IO Int
      
      -- Update every 100ms
      threadDelay 100000
      runLoop (update (Tick now cpu mem netIn netOut) model')
